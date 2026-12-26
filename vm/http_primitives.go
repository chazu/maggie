package vm

import (
	"context"
	"errors"
	"fmt"
	"io"
	"net"
	"net/http"
	"net/url"
	"os"
	"slices"
	"strings"
	"sync"
	"sync/atomic"
	"time"
)

// ---------------------------------------------------------------------------
// HttpClient Registry
// ---------------------------------------------------------------------------

// HttpClientObject wraps Go's net/http.Client for use in Maggie.
type HttpClientObject struct {
	client *http.Client
	reach  []*Permissions // each of which must allow a host
	leash  *leash
}

func (c *HttpClientObject) reaches(address string) bool {
	return !slices.ContainsFunc(c.reach, func(p *Permissions) bool { return !p.allowsAddress(address) })
}

// mayRequest signals PermissionDenied unless the program may connect to the host
// of a URL, and may do so with this client.
func (c *HttpClientObject) mayRequest(vm *VM, u *url.URL) {
	vm.mayRequest(u)
	if address := addressOf(u); !c.reaches(address) {
		vm.refusePermission("this HttpClient may not connect to " + address)
	}
}

func (vm *VM) vmGetHttpClient(v Value) *HttpClientObject {
	if o := ExtensionObject(v, httpClientMarker); o != nil {
		return o.(*HttpClientObject)
	}
	return nil
}

func (vm *VM) vmRegisterHttpClient(c *HttpClientObject) Value {
	return makeExtensionValue(httpClientMarker, c)
}

// ---------------------------------------------------------------------------
// HttpServer Registry
// ---------------------------------------------------------------------------

// HttpServerObject wraps Go's net/http server for use in Maggie.
type HttpServerObject struct {
	mux      *http.ServeMux
	server   *http.Server
	port     int          // as asked for, or as given by the system once listening on 0
	listener net.Listener // nil unless listening
	running  atomic.Bool
	mu       sync.Mutex
}

func (s *HttpServerObject) listen(v *VM) error {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.listener != nil {
		return nil
	}
	v.mayConnect(s.server.Addr)
	l, err := net.Listen("tcp", s.server.Addr)
	if err != nil {
		return fmt.Errorf("HttpServer (port %d): %w", s.port, err)
	}
	s.listener = l
	s.port = l.Addr().(*net.TCPAddr).Port
	return nil
}

// reset makes the receiver fit to listen again after server was shut down, for
// which it needs a new http.Server.
func (s *HttpServerObject) reset(server *http.Server) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.server != server {
		return
	}
	s.server = newHTTPServer(s.port, s.mux)
	s.listener = nil
	s.running.Store(false)
}

func isHttpServerValue(v Value) bool {
	return isExtensionValue(v, httpServerMarker)
}

func (vm *VM) vmGetHttpServer(v Value) *HttpServerObject {
	if o := ExtensionObject(v, httpServerMarker); o != nil {
		return o.(*HttpServerObject)
	}
	return nil
}

func (vm *VM) vmRegisterHttpServer(s *HttpServerObject) Value {
	return makeExtensionValue(httpServerMarker, s)
}

// vmUnregisterHttpServer is now a no-op: the server object is reclaimed by Go's
// GC once no Value references it. Retained so existing call sites (the `stop`
// primitive) need not change.
func (vm *VM) vmUnregisterHttpServer(v Value) {}

// newHTTPServer builds the net/http server an HttpServer listens with.
func newHTTPServer(port int, mux *http.ServeMux) *http.Server {
	return &http.Server{
		Addr:         fmt.Sprintf(":%d", port),
		Handler:      mux,
		ReadTimeout:  30 * time.Second,
		WriteTimeout: 30 * time.Second,
	}
}

// ---------------------------------------------------------------------------
// HttpRequest Registry
// ---------------------------------------------------------------------------

type HttpRequestObject struct {
	request  *http.Request
	body     string
	bodyRead bool
}

func isHttpRequestValue(v Value) bool {
	return isExtensionValue(v, httpRequestMarker)
}

func (vm *VM) vmGetHttpRequest(v Value) *HttpRequestObject {
	if o := ExtensionObject(v, httpRequestMarker); o != nil {
		return o.(*HttpRequestObject)
	}
	return nil
}

func (vm *VM) vmRegisterHttpRequest(req *HttpRequestObject) Value {
	return makeExtensionValue(httpRequestMarker, req)
}

// vmUnregisterHttpRequest is now a no-op (Go GC reclaims the request object).
// Retained so the per-request `defer` call sites need not change.
func (vm *VM) vmUnregisterHttpRequest(v Value) {}

// ---------------------------------------------------------------------------
// HttpResponse Registry
// ---------------------------------------------------------------------------

type HttpResponseObject struct {
	status  int
	body    string
	headers map[string]string
}

func isHttpResponseValue(v Value) bool {
	return isExtensionValue(v, httpResponseMarker)
}

func (vm *VM) vmGetHttpResponse(v Value) *HttpResponseObject {
	if o := ExtensionObject(v, httpResponseMarker); o != nil {
		return o.(*HttpResponseObject)
	}
	return nil
}

func (vm *VM) vmRegisterHttpResponse(resp *HttpResponseObject) Value {
	return makeExtensionValue(httpResponseMarker, resp)
}

// httpResult is a fully Go-native snapshot of a handler's response, built by
// extractHTTPResult while the producing interpreter is still registered so
// header/body accessor sends resolve on the right interpreter. (Values are
// Go-GC-traced pointers; no collector can sweep them out from under the
// net/http write path.)
type httpResult struct {
	status  int
	headers map[string]string
	body    []byte
	hasBody bool
}

// extractHTTPResult marshals a handler's return Value into Go-native types
// so the response can be written from any goroutine without touching
// interpreter state.
func (vm *VM) extractHTTPResult(result Value) httpResult {
	if resp := vm.vmGetHttpResponse(result); resp != nil {
		var headers map[string]string
		if len(resp.headers) > 0 {
			headers = make(map[string]string, len(resp.headers))
			for k, hv := range resp.headers {
				headers[k] = hv
			}
		}
		// resp.body is already a Go string (copied at construction); []byte
		// re-copies it into a slice the write path owns outright.
		return httpResult{status: resp.status, headers: headers, body: []byte(resp.body), hasBody: true}
	}
	if IsStringValue(result) {
		return httpResult{status: http.StatusOK, body: []byte(vm.registry.GetStringContent(result)), hasBody: true}
	}
	vm.SignalPrimitiveError("HttpServer", "a handler must answer an HttpResponse or a String, not "+vm.valueToString(vm.Send(result, "printString", nil)))
	return httpResult{}
}

// ---------------------------------------------------------------------------
// SSEConnection Registry
// ---------------------------------------------------------------------------

// SSEConnectionObject represents a Server-Sent Events connection.
// Go holds the HTTP connection open; Maggie sends events via a channel.
type SSEConnectionObject struct {
	eventCh chan sseEvent
	done    <-chan struct{} // r.Context().Done()
	closed  atomic.Bool
	// sendMu orders sends against close: senders hold it shared while they
	// check closed and send, close holds it exclusively while it closes
	// eventCh, so no send can land on the closed channel.
	sendMu sync.RWMutex
}

// send delivers evt to the SSE event loop, answering false once the
// connection is closed by either side.
func (c *SSEConnectionObject) send(evt sseEvent) bool {
	c.sendMu.RLock()
	defer c.sendMu.RUnlock()
	if c.closed.Load() {
		return false
	}
	select {
	case c.eventCh <- evt:
		return true
	case <-c.done:
		c.closed.Store(true)
		return false
	}
}

// close ends the connection. What was sent before still goes out.
func (c *SSEConnectionObject) close() {
	c.sendMu.Lock()
	defer c.sendMu.Unlock()
	if !c.closed.Swap(true) {
		close(c.eventCh)
	}
}

type sseEvent struct {
	event string // SSE event type (optional)
	data  string // SSE data payload
}

func (vm *VM) vmGetSSEConnection(v Value) *SSEConnectionObject {
	if o := ExtensionObject(v, sseConnectionMarker); o != nil {
		return o.(*SSEConnectionObject)
	}
	return nil
}

func (vm *VM) vmRegisterSSEConnection(c *SSEConnectionObject) Value {
	return makeExtensionValue(sseConnectionMarker, c)
}

// ---------------------------------------------------------------------------
// HttpServer Primitives Registration
// ---------------------------------------------------------------------------

func (vm *VM) registerHttpPrimitives() {
	httpServerClass := vm.createClass("HttpServer", vm.ObjectClass)
	httpRequestClass := vm.createClass("HttpRequest", vm.ObjectClass)
	httpResponseClass := vm.createClass("HttpResponse", vm.ObjectClass)

	vm.globals["HttpServer"] = vm.classValue(httpServerClass)
	vm.globals["HttpRequest"] = vm.classValue(httpRequestClass)
	vm.globals["HttpResponse"] = vm.classValue(httpResponseClass)

	vm.symbolDispatch.Register(httpServerMarker, &SymbolTypeEntry{Class: httpServerClass})
	vm.symbolDispatch.Register(httpRequestMarker, &SymbolTypeEntry{Class: httpRequestClass})
	vm.symbolDispatch.Register(httpResponseMarker, &SymbolTypeEntry{Class: httpResponseClass})

	// Failure doctrine (docs/CONVENTIONS.md §1): bad arguments and a
	// receiver that is not a live HttpServer are programmer errors and
	// signal; the expected failure (start cannot listen) answers a Failure.
	httpServerClass.AddClassMethod1(vm.Selectors, "new:", func(v *VM, recv Value, portVal Value) Value {
		if !portVal.IsSmallInt() || portVal.SmallInt() < 0 || portVal.SmallInt() > 65535 {
			return v.SignalPrimitiveError("HttpServer new:", "port must be an Integer from 0 to 65535")
		}
		port := int(portVal.SmallInt())
		mux := http.NewServeMux()
		srv := &HttpServerObject{
			mux:    mux,
			server: newHTTPServer(port, mux),
			port:   port,
		}
		return v.vmRegisterHttpServer(srv)
	})

	httpServerClass.AddMethod2(vm.Selectors, "serveStatic:from:", func(v *VM, recv Value, urlPathVal, dirPathVal Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("serveStatic:from:")
		}
		urlPath := v.stringArg("serveStatic:from:", 1, urlPathVal)
		dirPath := v.stringArg("serveStatic:from:", 2, dirPathVal)
		if urlPath == "" || dirPath == "" {
			return v.SignalPrimitiveError("HttpServer serveStatic:from:", "URL path and directory must be non-empty Strings")
		}
		if !strings.HasSuffix(urlPath, "/") {
			urlPath = urlPath + "/"
		}
		fileServer := http.FileServer(servedFiles{v, v.mayRead(dirPath)})
		srv.mux.Handle(urlPath, http.StripPrefix(urlPath, fileServer))
		return recv
	})

	// sseRoute:handler: — register an SSE endpoint. The handler block receives
	// [:conn :req |] and runs on the HTTP handler goroutine to let Maggie store
	// the connection. The Go-side event loop then streams events to the client.
	httpServerClass.AddMethod2(vm.Selectors, "sseRoute:handler:", func(v *VM, recv Value, pathVal, handlerBlock Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("sseRoute:handler:")
		}
		path := v.stringArg("sseRoute:handler:", 1, pathVal)
		if path == "" {
			return v.SignalPrimitiveError("HttpServer sseRoute:handler:", "path must be a non-empty String")
		}
		bv := v.currentInterpreter().getBlockValue(handlerBlock)
		if bv == nil {
			return v.SignalPrimitiveError("HttpServer sseRoute:handler:", "handler must be a Block")
		}
		// The handler block is retained for the server's lifetime inside the
		// net/http closure below, which is itself a strong (Go-GC-traced)
		// reference to the block Value — no pinning needed.

		srv.mux.HandleFunc(path, func(w http.ResponseWriter, r *http.Request) {
			if r.Method != http.MethodGet {
				http.Error(w, "Method not allowed", http.StatusMethodNotAllowed)
				return
			}
			flusher, ok := w.(http.Flusher)
			if !ok {
				http.Error(w, "Streaming not supported", http.StatusInternalServerError)
				return
			}

			// Disable WriteTimeout for this connection only.
			rc := http.NewResponseController(w)
			rc.SetWriteDeadline(time.Time{})

			w.Header().Set("Content-Type", "text/event-stream")
			w.Header().Set("Cache-Control", "no-cache")
			w.Header().Set("Connection", "keep-alive")
			w.WriteHeader(http.StatusOK)
			flusher.Flush()

			conn := &SSEConnectionObject{
				eventCh: make(chan sseEvent, 16),
				done:    r.Context().Done(),
			}

			// The handler runs while its events are sent, as it may not end
			// before the client goes, or send more than fits in eventCh.
			go func() {
				defer func() {
					if rec := recover(); rec != nil {
						text, _ := FormatUnhandledPanic(v, rec)
						fmt.Fprintf(os.Stderr, "%s %s: %s\n", r.Method, r.URL.Path, text)
						conn.close()
					}
				}()
				interp := v.newRequestInterpreter()
				v.registerInterpreter(interp)
				defer v.unregisterInterpreter()
				connVal := v.vmRegisterSSEConnection(conn)
				reqObj := &HttpRequestObject{request: r}
				reqVal := v.vmRegisterHttpRequest(reqObj)
				interp.ExecuteBlockDetached(bv, []Value{connVal, reqVal})
			}()

			// SSE event loop — runs on the HTTP handler goroutine.
			for {
				select {
				case evt, ok := <-conn.eventCh:
					if !ok {
						return // channel closed via conn close
					}
					if evt.event != "" {
						fmt.Fprintf(w, "event: %s\n", strings.NewReplacer("\n", " ", "\r", " ").Replace(evt.event))
					}
					for _, line := range strings.Split(strings.ReplaceAll(evt.data, "\r", "\n"), "\n") {
						fmt.Fprintf(w, "data: %s\n", line)
					}
					fmt.Fprint(w, "\n")
					flusher.Flush()
				case <-r.Context().Done():
					conn.closed.Store(true)
					return
				}
			}
		})
		return recv
	})

	registerRoute := func(v *VM, recv, pathVal, methodVal, handlerBlock Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("route:method:handler:")
		}
		path := v.stringArg("route:method:handler:", 1, pathVal)
		if path == "" {
			return v.SignalPrimitiveError("HttpServer route:method:handler:", "path must be a non-empty String")
		}
		httpMethod := strings.ToUpper(v.stringArg("route:method:handler:", 2, methodVal))
		bv := v.currentInterpreter().getBlockValue(handlerBlock)
		if bv == nil {
			return v.SignalPrimitiveError("HttpServer route:method:handler:", "handler must be a Block")
		}
		// The handler block is retained for the server's lifetime inside the
		// net/http closure below, which is itself a strong (Go-GC-traced)
		// reference to the block Value — no pinning needed.
		srv.mux.HandleFunc(path, func(w http.ResponseWriter, r *http.Request) {
			if httpMethod != "" && r.Method != httpMethod {
				http.Error(w, "Method not allowed", http.StatusMethodNotAllowed)
				return
			}
			defer func() {
				if rec := recover(); rec != nil {
					text, _ := FormatUnhandledPanic(v, rec)
					fmt.Fprintf(os.Stderr, "%s %s: %s\n", r.Method, r.URL.Path, text)
					http.Error(w, "Internal server error", http.StatusInternalServerError)
				}
			}()

			// Run the Maggie handler on this request goroutine with its own
			// registered interpreter — requests execute concurrently, same
			// pattern as server RPC handlers (RunIsolated).
			var hr httpResult
			func() {
				interp := v.newRequestInterpreter()
				v.registerInterpreter(interp)
				defer v.unregisterInterpreter()
				reqObj := &HttpRequestObject{request: r}
				reqVal := v.vmRegisterHttpRequest(reqObj)
				defer v.vmUnregisterHttpRequest(reqVal)
				result := interp.ExecuteBlockDetached(bv, []Value{reqVal})
				hr = v.extractHTTPResult(result)
			}()

			for k, hv := range hr.headers {
				w.Header().Set(k, hv)
			}
			w.WriteHeader(hr.status)
			if hr.hasBody {
				w.Write(hr.body)
			}
		})
		return recv
	}
	httpServerClass.AddMethod3(vm.Selectors, "route:method:handler:", registerRoute)

	// listen takes the port, so that connections are accepted from now on, and
	// start answers them. Both are fine to send again.
	httpServerClass.AddMethod0(vm.Selectors, "listen", func(v *VM, recv Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("listen")
		}
		if err := srv.listen(v); err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(recv)
	})

	// start blocks serving until stop, or until the process is killed. Answers
	// Success wrapping the receiver on clean shutdown (or at once if already
	// running), or Failure carrying the listen/serve error (e.g. port in use).
	httpServerClass.AddMethod0(vm.Selectors, "start", func(v *VM, recv Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("start")
		}
		if err := srv.listen(v); err != nil {
			return v.newFailureResult(err.Error())
		}
		srv.mu.Lock()
		server, listener := srv.server, srv.listener
		if listener == nil || srv.running.Swap(true) {
			srv.mu.Unlock()
			return v.newSuccessResult(recv)
		}
		srv.mu.Unlock()

		served := make(chan error, 1)
		go func() { served <- server.Serve(listener) }()
		select {
		case err := <-served:
			if err != nil && err != http.ErrServerClosed {
				srv.reset(server)
				return v.newFailureResult(fmt.Sprintf("HttpServer start (port %d): %v", srv.port, err))
			}
		case <-v.killSignal():
			server.Close()
			<-served
			srv.reset(server)
			v.abortIfKilled()
		}
		return v.newSuccessResult(recv)
	})

	httpServerClass.AddMethod0(vm.Selectors, "stop", func(v *VM, recv Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("stop")
		}
		srv.mu.Lock()
		server, listener := srv.server, srv.listener
		srv.mu.Unlock()
		if listener == nil {
			return recv
		}
		ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
		defer cancel()
		if server.Shutdown(ctx) != nil {
			server.Close()
		}
		listener.Close() // Shutdown knows it only once start has been sent
		srv.reset(server)
		return recv
	})

	httpServerClass.AddMethod0(vm.Selectors, "port", func(v *VM, recv Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return v.signalNotHttpServer("port")
		}
		srv.mu.Lock()
		defer srv.mu.Unlock()
		return FromSmallInt(int64(srv.port))
	})

	httpServerClass.AddMethod0(vm.Selectors, "isRunning", func(v *VM, recv Value) Value {
		srv := v.vmGetHttpServer(recv)
		if srv == nil {
			return False
		}
		if srv.running.Load() {
			return True
		}
		return False
	})

	httpRequestClass.AddMethod0(vm.Selectors, "body", func(v *VM, recv Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		if !req.bodyRead {
			if req.request.Body != nil {
				data, err := io.ReadAll(req.request.Body)
				if err == nil {
					req.body = string(data)
				}
				req.request.Body.Close()
			}
			req.bodyRead = true
		}
		return v.registry.NewStringValue(req.body)
	})

	httpRequestClass.AddMethod0(vm.Selectors, "path", func(v *VM, recv Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		return v.registry.NewStringValue(req.request.URL.Path)
	})

	httpRequestClass.AddMethod0(vm.Selectors, "method", func(v *VM, recv Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		return v.registry.NewStringValue(req.request.Method)
	})

	// host returns the request authority. Go promotes the incoming Host header
	// to Request.Host and strips it from the Header map, so `header: 'Host'`
	// always returns "". This exposes the real value.
	httpRequestClass.AddMethod0(vm.Selectors, "host", func(v *VM, recv Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		return v.registry.NewStringValue(req.request.Host)
	})

	httpRequestClass.AddMethod1(vm.Selectors, "header:", func(v *VM, recv Value, nameVal Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		name := v.stringArg("header:", 1, nameVal)
		if len(req.request.Header.Values(name)) == 0 {
			return Nil
		}
		return v.registry.NewStringValue(req.request.Header.Get(name))
	})

	httpRequestClass.AddMethod1(vm.Selectors, "queryParam:", func(v *VM, recv Value, nameVal Value) Value {
		req := v.vmGetHttpRequest(recv)
		if req == nil {
			return v.registry.NewStringValue("")
		}
		name := v.stringArg("queryParam:", 1, nameVal)
		if query := req.request.URL.Query(); query.Has(name) {
			return v.registry.NewStringValue(query.Get(name))
		}
		return Nil
	})

	httpResponseClass.AddClassMethod2(vm.Selectors, "new:body:", func(v *VM, recv Value, statusVal, bodyVal Value) Value {
		status := int(v.intArg("new:body:", 1, statusVal))
		if status < 100 || status > 999 { // which net/http panics on
			return v.SignalPrimitiveError("new:body:", "the status must be from 100 to 999")
		}
		body := v.stringArg("new:body:", 2, bodyVal)
		resp := &HttpResponseObject{
			status:  status,
			body:    body,
			headers: make(map[string]string),
		}
		return v.vmRegisterHttpResponse(resp)
	})

	httpResponseClass.AddMethod2(vm.Selectors, "header:value:", func(v *VM, recv Value, nameVal, valueVal Value) Value {
		resp := v.vmGetHttpResponse(recv)
		if resp == nil {
			return recv
		}
		name := v.stringArg("header:value:", 1, nameVal)
		val := v.stringArg("header:value:", 2, valueVal)
		resp.headers[http.CanonicalHeaderKey(name)] = val
		return recv
	})

	httpResponseClass.AddMethod1(vm.Selectors, "contentType:", func(v *VM, recv Value, mimeVal Value) Value {
		resp := v.vmGetHttpResponse(recv)
		if resp == nil {
			return recv
		}
		mime := v.stringArg("contentType:", 1, mimeVal)
		resp.headers["Content-Type"] = mime
		return recv
	})

	// header: name — nil if there is none
	httpResponseClass.AddMethod1(vm.Selectors, "header:", func(v *VM, recv Value, nameVal Value) Value {
		if text, ok := v.vmGetHttpResponse(recv).headers[http.CanonicalHeaderKey(v.stringArg("header:", 1, nameVal))]; ok {
			return v.registry.NewStringValue(text)
		}
		return Nil
	})

	httpResponseClass.AddMethod0(vm.Selectors, "status", func(v *VM, recv Value) Value {
		resp := v.vmGetHttpResponse(recv)
		if resp == nil {
			return v.SignalPrimitiveError("HttpResponse status", "receiver is not a live HttpResponse")
		}
		return FromSmallInt(int64(resp.status))
	})

	httpResponseClass.AddMethod0(vm.Selectors, "body", func(v *VM, recv Value) Value {
		resp := v.vmGetHttpResponse(recv)
		if resp == nil {
			return v.registry.NewStringValue("")
		}
		return v.registry.NewStringValue(resp.body)
	})

	// -------------------------------------------------------------------
	// HttpClient Primitives
	// -------------------------------------------------------------------

	httpClientClass := vm.createClass("HttpClient", vm.ObjectClass)
	vm.globals["HttpClient"] = vm.classValue(httpClientClass)
	vm.symbolDispatch.Register(httpClientMarker, &SymbolTypeEntry{Class: httpClientClass})

	// HttpClient new — creates a new client with a 30s timeout
	httpClientClass.AddClassMethod0(vm.Selectors, "new", func(v *VM, recv Value) Value {
		c := &HttpClientObject{client: &http.Client{Timeout: 30 * time.Second}, leash: v.newLeash(nil)}
		return v.vmRegisterHttpClient(c)
	})

	// only: - a client for some hosts, named as for --allow-net
	httpClientClass.AddMethod1(vm.Selectors, "only:", func(v *VM, recv Value, hosts Value) Value {
		c := *v.vmGetHttpClient(recv)
		narrower := &Permissions{}
		for _, host := range v.stringsArg("only:", 1, hosts) {
			if host == "" {
				return v.SignalPrimitiveError("only:", "a host needs a name")
			}
			narrower.Allow("net", host)
		}
		client := *c.client
		return v.vmRegisterHttpClient(&HttpClientObject{client: &client, reach: append(slices.Clone(c.reach), narrower), leash: v.newLeash(c.leash)})
	})
	httpClientClass.AddMethod0(vm.Selectors, "revoke", func(v *VM, recv Value) Value {
		return v.revoke(v.vmGetHttpClient(recv).leash, recv)
	})

	// timeout: ms — for a whole request, the reading of the answer included
	httpClientClass.AddMethod1(vm.Selectors, "timeout:", func(v *VM, recv Value, ms Value) Value {
		if !ms.IsSmallInt() || ms.SmallInt() <= 0 {
			return v.SignalTypeError("timeout:", 1, "a positive Integer (milliseconds)", ms)
		}
		v.vmGetHttpClient(recv).client.Timeout = time.Duration(ms.SmallInt()) * time.Millisecond
		return recv
	})

	// request:url:body:headers: answers a Success with an HttpResponse whatever
	// its status, or a Failure when there was no answer to be had.
	httpClientClass.AddMethod4(vm.Selectors, "request:url:body:headers:", func(v *VM, recv Value, methodVal, urlVal, bodyVal, headersVal Value) Value {
		const selector = "request:url:body:headers:"
		headers := v.stringMapArg(selector, 4, headersVal)
		method, address := v.stringArg(selector, 1, methodVal), v.stringArg(selector, 2, urlVal)
		failure := func(err error) Value { return v.newFailureResult(method + " " + address + ": " + err.Error()) }

		req, err := http.NewRequest(method, address, strings.NewReader(v.stringArg(selector, 3, bodyVal)))
		if err != nil {
			return failure(err)
		}
		for name, value := range headers {
			req.Header.Set(name, value)
		}
		if ctx := v.killCtx(); ctx != nil {
			req = req.WithContext(ctx)
		}
		c := v.vmGetHttpClient(recv)
		v.mustHold(c.leash, recv)
		c.mayRequest(v, req.URL)
		client := *c.client
		var elsewhere *url.URL
		client.CheckRedirect = func(next *http.Request, via []*http.Request) error {
			if address := addressOf(next.URL); !v.permissions.Load().allowsAddress(address) || !c.reaches(address) {
				elsewhere = next.URL
				return errors.New("it redirects to where this program may not go")
			}
			if len(via) >= 10 {
				return errors.New("stopped after 10 redirects")
			}
			return nil
		}
		resp, err := client.Do(req)
		if err != nil {
			v.abortIfKilled()
			if elsewhere != nil {
				c.mayRequest(v, elsewhere)
			}
			return failure(err)
		}
		defer resp.Body.Close()
		body, err := io.ReadAll(resp.Body)
		if err != nil {
			v.abortIfKilled()
			return failure(err)
		}
		answer := &HttpResponseObject{status: resp.StatusCode, body: string(body), headers: map[string]string{}}
		for name, values := range resp.Header {
			answer.headers[name] = strings.Join(values, ", ")
		}
		return v.newSuccessResult(v.vmRegisterHttpResponse(answer))
	})

	// -------------------------------------------------------------------
	// SSEConnection Primitives
	// -------------------------------------------------------------------

	sseConnectionClass := vm.createClass("SSEConnection", vm.ObjectClass)
	vm.globals["SSEConnection"] = vm.classValue(sseConnectionClass)
	vm.symbolDispatch.Register(sseConnectionMarker, &SymbolTypeEntry{Class: sseConnectionClass})

	// send: data — send a data-only SSE event. Returns true/false.
	sseConnectionClass.AddMethod1(vm.Selectors, "send:", func(v *VM, recv Value, dataVal Value) Value {
		conn := v.vmGetSSEConnection(recv)
		if conn == nil {
			return False
		}
		return FromBool(conn.send(sseEvent{data: v.stringArg("send:", 1, dataVal)}))
	})

	// send:event: — send a named SSE event (e.g. for Datastar). Returns true/false.
	sseConnectionClass.AddMethod2(vm.Selectors, "send:event:", func(v *VM, recv Value, dataVal, eventVal Value) Value {
		conn := v.vmGetSSEConnection(recv)
		if conn == nil {
			return False
		}
		return FromBool(conn.send(sseEvent{event: v.stringArg("send:event:", 2, eventVal), data: v.stringArg("send:event:", 1, dataVal)}))
	})

	// close — close the SSE connection from the server side.
	sseConnectionClass.AddMethod0(vm.Selectors, "close", func(v *VM, recv Value) Value {
		conn := v.vmGetSSEConnection(recv)
		if conn == nil {
			return recv
		}
		conn.close()
		return recv
	})

	// isOpen — check if the client is still connected.
	sseConnectionClass.AddMethod0(vm.Selectors, "isOpen", func(v *VM, recv Value) Value {
		conn := v.vmGetSSEConnection(recv)
		if conn == nil || conn.closed.Load() {
			return False
		}
		return True
	})
}

// signalNotHttpServer signals the programmer error of sending an HttpServer
// primitive to something that is not a live HttpServer (e.g. `HttpServer new`
// without a port).
func (vm *VM) signalNotHttpServer(selector string) Value {
	return vm.SignalPrimitiveError("HttpServer "+selector, "receiver is not a live HttpServer (create one with HttpServer new: port)")
}
