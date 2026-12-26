package main

import (
	"os"
	"testing"

	"github.com/chazu/maggie/vm"
)

// TestMain turns this test binary into mag for the tests that start one, and
// for isolated sandboxes.
func TestMain(m *testing.M) {
	if os.Getenv("TEST_AS_MAG") != "" || os.Args[0] == vm.IsolatedWorkerName {
		main()
	}
	os.Exit(m.Run())
}
