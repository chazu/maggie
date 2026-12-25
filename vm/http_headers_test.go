package vm

import (
	"io"
	"net/http"
	"net/http/httptest"
	"testing"
)

// TestHttpClientHeaders verifies request:url:body:headers: forwards
// custom headers to the server.
func TestHttpClientHeaders(t *testing.T) {
	var gotAuth, gotX, gotCT string
	var gotBody []byte
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		gotAuth = r.Header.Get("Authorization")
		gotX = r.Header.Get("X-Custom")
		gotCT = r.Header.Get("Content-Type")
		gotBody, _ = io.ReadAll(r.Body)
		w.Write([]byte("ok"))
	}))
	defer srv.Close()

	vm := NewVM()
	client := sendClass(t, vm, "HttpClient", "new")

	headers := vm.registry.NewDictionaryValue()
	dict := vm.registry.GetDictionaryObject(headers)
	authKey := vm.registry.NewStringValue("Authorization")
	authVal := vm.registry.NewStringValue("Bearer secret")
	xKey := vm.registry.NewStringValue("X-Custom")
	xVal := vm.registry.NewStringValue("maggie")
	dict.SetKey(vm, authKey, authVal)
	dict.SetKey(vm, xKey, xVal)
	dict.SetKey(vm, vm.registry.NewStringValue("Content-Type"), vm.registry.NewStringValue("text/plain"))

	result := vm.Send(client, "request:url:body:headers:", []Value{
		vm.registry.NewStringValue("POST"),
		vm.registry.NewStringValue(srv.URL),
		vm.registry.NewStringValue("hello"),
		headers,
	})
	if vm.Send(result, "isSuccess", nil) != True {
		t.Fatalf("expected Success result, got %v", vm.Send(result, "printString", nil))
	}
	body := vm.Send(vm.Send(result, "value", nil), "body", nil)
	if vm.registry.GetStringContent(body) != "ok" {
		t.Fatalf("unexpected body: %q", vm.registry.GetStringContent(body))
	}
	if gotAuth != "Bearer secret" {
		t.Fatalf("auth header = %q", gotAuth)
	}
	if gotX != "maggie" {
		t.Fatalf("x-custom header = %q", gotX)
	}
	if gotCT != "text/plain" {
		t.Fatalf("content-type = %q", gotCT)
	}
	if string(gotBody) != "hello" {
		t.Fatalf("body = %q", gotBody)
	}
}
