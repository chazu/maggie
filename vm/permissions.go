package vm

import (
	"io/fs"
	"net"
	"net/http"
	"net/url"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
)

// Permissions say what a program may use outside itself. Each primitive that
// reaches out asks one of the methods below first, and TestPermissionsAreAsked
// makes sure of that.
//
// They are the program's, and the same for all of its code. A sandbox takes away
// more; see restriction.
type Permissions struct {
	grants map[string][]string // by kind; everything of that kind if it includes ""
}

// PermissionKinds are the kinds of permission there are.
var PermissionKinds = []string{"read", "write", "net", "run", "env"}

// Allow adds a permission: to read or write a file, or whatever is in a
// directory; to connect to a host, host:port or *.domain, or to listen at :port;
// to run a program, named as in the PATH or by its file; to read an environment
// variable. An empty name stands for all there are.
func (p *Permissions) Allow(kind, name string) {
	if p.grants == nil {
		p.grants = map[string][]string{}
	}
	p.grants[kind] = append(p.grants[kind], name)
}

// AllowsAll reports whether all of a kind is allowed.
func (p *Permissions) AllowsAll(kind string) bool {
	return p == nil || slices.Contains(p.grants[kind], "")
}

// SetPermissions limits what the program may use from now on. With nil, as at
// first, it may use everything.
func (vm *VM) SetPermissions(p *Permissions) { vm.permissions.Store(p) }

// deny signals PermissionDenied.
func (vm *VM) deny(kind, doing, name string) {
	vm.refusePermission("this program may not " + doing + " " + name + "; --allow-" + kind + "=" + name + " would allow it")
}

func (vm *VM) refusePermission(why string) {
	vm.signalException(vm.PermissionDeniedClass, vm.registry.NewStringValue(why))
}

// ---------------------------------------------------------------------------
// Files
// ---------------------------------------------------------------------------

// mayRead signals PermissionDenied unless the program may read what is at path.
// It answers the path to use, which leads through no symbolic link that could
// change where it goes.
func (vm *VM) mayRead(path string) string { return vm.mayAccess("read", "read", path, true) }

// mayWrite does so for creating a file or directory there, or changing it.
func (vm *VM) mayWrite(path string) string { return vm.mayAccess("write", "write", path, true) }

// mayReplace does so for deleting or renaming what is at path. If that is a
// symbolic link, it is about the link, not what it leads to.
func (vm *VM) mayReplace(path string) string { return vm.mayAccess("write", "write", path, false) }

func (vm *VM) mayAccess(kind, doing, path string, follow bool) string {
	p, log := vm.permissions.Load(), vm.audit.Load()
	if path == "" || log == nil && p.AllowsAll(kind) { // there is no such file
		return path
	}
	real, ok := realPath(path, follow)
	if ok && log != nil && kind == "write" && (real == log.path || !follow && strings.HasPrefix(log.path, real+"/")) {
		vm.record(kind, real, nil, false)
		vm.refusePermission("this program may not change its audit log")
	}
	ok = p.AllowsAll(kind) || ok && p.allowsPath(kind, real)
	name := path
	if real != "" {
		name = real
	}
	vm.record(kind, name, nil, ok)
	if !ok {
		vm.deny(kind, doing, path)
	}
	if p.AllowsAll(kind) {
		return path
	}
	return real
}

// visibleFiles answers the paths of files that the program may read.
func (vm *VM) visibleFiles(paths []string) []string {
	p := vm.permissions.Load()
	if p.AllowsAll("read") {
		return paths
	}
	return slices.DeleteFunc(paths, func(path string) bool {
		real, ok := realPath(path, true)
		return !ok || !p.allowsPath("read", real)
	})
}

// servedFiles are those in a directory that a web server may show.
type servedFiles struct {
	vm  *VM
	dir string
}

func (s servedFiles) Open(name string) (http.File, error) {
	path := filepath.Join(s.dir, filepath.FromSlash(filepath.Clean("/"+name)))
	if len(s.vm.visibleFiles([]string{path})) == 0 {
		return nil, fs.ErrPermission
	}
	return http.Dir(s.dir).Open(name)
}

func (p *Permissions) allowsPath(kind, path string) bool {
	return slices.ContainsFunc(p.grants[kind], func(granted string) bool {
		granted, ok := realPath(granted, true)
		if !ok {
			return false
		}
		rest, err := filepath.Rel(granted, path)
		if err != nil || rest == ".." || strings.HasPrefix(rest, "../") {
			return false
		}
		// A directory that may be written to does not include what says who may
		// do what, nor the dependencies: a program could give itself more
		// permissions, or change what runs next time. To allow that, name it.
		names := strings.Split(rest, "/")
		return kind == "read" || !strings.EqualFold(names[len(names)-1], "maggie.toml") &&
			!slices.ContainsFunc(names, func(name string) bool { return strings.EqualFold(name, ".maggie") })
	})
}

// realPath answers an absolute path without symbolic links, also for a file that
// does not exist. If follow is false, the last name may be that of a link.
func realPath(path string, follow bool) (string, bool) {
	if path == "" {
		return "", false
	}
	if !filepath.IsAbs(path) {
		dir, err := os.Getwd()
		if err != nil {
			return "", false
		}
		path = dir + "/" + path
	}
	real, todo := "/", strings.Split(path, "/")
	for links := 0; len(todo) > 0; {
		name := todo[0]
		todo = todo[1:]
		switch name {
		case "", ".":
			continue
		case "..":
			real = filepath.Dir(real)
			continue
		}
		next := filepath.Join(real, name)
		if last := strings.Trim(strings.Join(todo, ""), "/.") == ""; last && !follow {
			return next, len(todo) == 0 || todo[0] == ""
		}
		target, err := os.Readlink(next)
		if err != nil { // it is no link, or does not exist
			real = next
			continue
		}
		if links++; links > 255 {
			return "", false
		}
		if filepath.IsAbs(target) {
			real = "/"
		}
		todo = append(strings.Split(target, "/"), todo...)
	}
	return real, true
}

// ---------------------------------------------------------------------------
// The network
// ---------------------------------------------------------------------------

// mayConnect signals PermissionDenied unless the program may use the network
// address host:port. An empty host stands for listening on all of the machine's.
func (vm *VM) mayConnect(address string) {
	ok := vm.permissions.Load().allowsAddress(address)
	vm.record("net", address, nil, ok)
	if !ok {
		doing := "connect to"
		if strings.HasPrefix(address, ":") {
			doing = "listen at"
		}
		vm.deny("net", doing, address)
	}
}

// mayRequest does so for the host of a URL.
func (vm *VM) mayRequest(u *url.URL) { vm.mayConnect(addressOf(u)) }

func addressOf(u *url.URL) string {
	port := u.Port()
	if port == "" {
		port = "80"
		if u.Scheme == "https" {
			port = "443"
		}
	}
	return net.JoinHostPort(u.Hostname(), port)
}

func (p *Permissions) allowsAddress(address string) bool {
	if p.AllowsAll("net") {
		return true
	}
	host, port, err := net.SplitHostPort(address)
	if err != nil {
		return false
	}
	host = strings.ToLower(strings.TrimSuffix(host, "."))
	return slices.ContainsFunc(p.grants["net"], func(granted string) bool {
		granted = strings.ToLower(granted)
		grantedHost, grantedPort, err := net.SplitHostPort(granted)
		if err != nil {
			grantedHost, grantedPort = strings.Trim(granted, "[]"), port
		}
		if domain, ok := strings.CutPrefix(grantedHost, "*"); ok && strings.HasPrefix(domain, ".") {
			return grantedPort == port && strings.HasSuffix(host, domain)
		}
		return grantedPort == port && grantedHost == host
	})
}

// ---------------------------------------------------------------------------
// Programs and the environment
// ---------------------------------------------------------------------------

// mayRun signals PermissionDenied unless the program may run another, in a
// directory or, if that is empty, the current one.
func (vm *VM) mayRun(command string, args []string, dir string) {
	ok := vm.permissions.Load().AllowsProgram(command, dir)
	vm.record("run", command, args, ok)
	if !ok {
		vm.deny("run", "run", command)
	}
}

// AllowsProgram reports whether another program may be run.
func (p *Permissions) AllowsProgram(command, dir string) bool {
	if p.AllowsAll("run") {
		return true
	}
	if !strings.Contains(command, "/") {
		if slices.Contains(p.grants["run"], command) {
			return true
		}
		found, err := exec.LookPath(command)
		if err != nil {
			return false
		}
		command = found
	} else if !filepath.IsAbs(command) && dir != "" {
		command = dir + "/" + command
	}
	real, ok := realPath(command, true)
	return ok && slices.ContainsFunc(p.grants["run"], func(granted string) bool {
		if !strings.Contains(granted, "/") {
			return false
		}
		granted, ok := realPath(granted, true)
		return ok && granted == real
	})
}

// mayKnow signals PermissionDenied unless the program may read an environment
// variable.
func (vm *VM) mayKnow(name string) {
	p := vm.permissions.Load()
	ok := p.AllowsAll("env") || slices.Contains(p.grants["env"], name)
	vm.record("env", name, nil, ok)
	if !ok {
		vm.deny("env", "read the environment variable", name)
	}
}
