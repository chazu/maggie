package main

import (
	"slices"
	"strings"
	"testing"

	"github.com/chazu/maggie/vm"
)

// TestSandboxedClasses lists the classes that a sandboxed process cannot name.
// A new class is among them until somebody decides that it cannot reach files,
// the network or other processes, and adds it to sandboxGlobals.
func TestSandboxedClasses(t *testing.T) {
	const want = "ChildSpec CliError Command Debugger DocServer Ed25519 EnvBinding ExternalProcess File Flag " +
		"HttpClient HttpRequest HttpResponse HttpServer Identity Node Output RemoteChannel RemoteProcess " +
		"SSEConnection SocketConnection Supervisor System UnixSocketClient UnixSocketServer"
	vmInst := newTestVM(t)
	method, err := vmInst.Compile(`doIt | inside |
		inside := [(Object allClasses collect: [:c | c name]) asSet] forkSandboxed wait.
		^((Object allClasses collect: [:c | c name]) reject: [:n | inside includes: n]) inject: '' into: [:a :b | a, ' ', b]`, nil)
	if err != nil {
		t.Fatal(err)
	}
	got := strings.Fields(vmInst.Registry().GetStringContent(vmInst.Execute(method, vm.Nil, nil)))
	got = slices.DeleteFunc(got, func(name string) bool { return strings.HasPrefix(name, "Guide") })
	slices.Sort(got)
	if strings.Join(got, " ") != want {
		t.Errorf("hidden in a sandbox:\n%s\nbut expected:\n%s", strings.Join(got, " "), want)
	}
}
