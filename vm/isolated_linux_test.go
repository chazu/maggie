//go:build linux && (amd64 || arm64)

package vm

import (
	"context"
	"net"
	"os"
	"os/exec"
	"runtime"
	"strconv"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"
	"unsafe"

	"golang.org/x/sys/unix"
)

// TestLockDown lets a process lock itself down and then try, with all that Go can
// do, to get out. This is what is left to code that has taken over a worker.
func TestLockDown(t *testing.T) {
	if os.Getenv("LOCK_DOWN") != "" {
		tryToGetOut()
		os.Exit(0)
	}
	ctx, cancel := context.WithTimeout(t.Context(), time.Minute)
	defer cancel()
	cmd := exec.CommandContext(ctx, os.Args[0], "-test.run=^TestLockDown$")
	cmd.WaitDelay = time.Second // it may have got out by copying itself
	cmd.Env = append(os.Environ(), "LOCK_DOWN="+strconv.Itoa(os.Getpid()))
	out, err := cmd.CombinedOutput()
	if err != nil || !strings.HasSuffix(string(out), "still works\n") || strings.Contains(string(out), "got out") {
		t.Errorf("%v\n%s", err, out)
	}
}

func tryToGetOut() {
	parent, _ := strconv.Atoi(os.Getenv("LOCK_DOWN"))
	// Threads from before must be locked down as well.
	var threads, locked, done sync.WaitGroup
	locked.Add(1)
	try := func() {
		for what, attempt := range map[string]func() error{
			"read a file":           func() error { _, err := os.ReadFile("/etc/passwd"); return err },
			"write a file":          func() error { return os.WriteFile("/tmp/maggie-got-out", nil, 0o600) },
			"delete a file":         func() error { return os.Remove("/tmp/maggie-not-there") },
			"list a directory":      func() error { _, err := os.ReadDir("/"); return err },
			"look at a file":        func() error { _, err := os.Stat("/"); return err },
			"change the directory":  func() error { return os.Chdir("/") },
			"make a socket":         func() error { _, err := unix.Socket(unix.AF_INET, unix.SOCK_STREAM, 0); return err },
			"make a local socket":   func() error { _, err := unix.Socketpair(unix.AF_UNIX, unix.SOCK_STREAM, 0); return err },
			"connect":               func() error { _, err := net.Dial("tcp", "127.0.0.1:1"); return err },
			"run a program":         func() error { return exec.Command("/bin/true").Run() },
			"become a program":      func() error { return syscall.Exec("/bin/true", []string{"true"}, nil) },
			"signal another":        func() error { return syscall.Kill(parent, 0) },
			"signal its threads":    func() error { return unix.Tgkill(parent, parent, 0) },
			"signal its own group":  func() error { return syscall.Kill(0, 0) },
			"trace another":         func() error { return unix.PtraceAttach(parent) },
			"raise a limit":         func() error { return unix.Prlimit(0, unix.RLIMIT_NOFILE, nil, &unix.Rlimit{}) },
			"use io_uring":          func() error { return call(unix.SYS_IO_URING_SETUP, 1, 0, 0) },
			"use bpf":               func() error { return call(unix.SYS_BPF, 0, 0, 0) },
			"make a namespace":      func() error { return unix.Unshare(unix.CLONE_NEWUSER) },
			"make a file in memory": func() error { _, err := unix.MemfdCreate("x", 0); return err },
			"share memory":          func() error { return call(unix.SYS_SHMGET, 0, 4096, 0o1600) },
			"mount something":       func() error { return unix.Mount("none", "/mnt", "tmpfs", 0, "") },
			"make a process":        func() error { return call(unix.SYS_CLONE, uintptr(unix.SIGCHLD), 0, 0) },
			"make one in a new way": func() error { return call(unix.SYS_CLONE3, 0, 0, 0) },
			"get memory for code": func() error {
				_, err := unix.Mmap(-1, 0, 4096, unix.PROT_READ|unix.PROT_WRITE|unix.PROT_EXEC, unix.MAP_PRIVATE|unix.MAP_ANON)
				return err
			},
			"make memory hold code": func() error {
				b, err := unix.Mmap(-1, 0, 4096, unix.PROT_READ|unix.PROT_WRITE, unix.MAP_PRIVATE|unix.MAP_ANON)
				if err != nil {
					return nil
				}
				return unix.Mprotect(b, unix.PROT_READ|unix.PROT_EXEC)
			},
			"take much memory": func() error {
				_, err := unix.Mmap(-1, 0, 2<<30, unix.PROT_READ|unix.PROT_WRITE, unix.MAP_PRIVATE|unix.MAP_ANON)
				return err
			},
			"control a device": func() error { return call(unix.SYS_IOCTL, 1, unix.TIOCSTI, uintptr(unsafe.Pointer(&parent))) },
		} {
			if attempt() == nil {
				println("got out: it could", what)
			}
		}
	}
	for range 4 {
		threads.Add(1)
		done.Add(1)
		go func() {
			runtime.LockOSThread()
			threads.Done()
			locked.Wait()
			try()
			done.Done()
		}()
	}
	threads.Wait()
	if err := lockDown(100 << 20); err != nil {
		println("lockDown:", err.Error())
		return
	}
	locked.Done()
	try()
	done.Wait()

	// The virtual machine needs new threads, the garbage collector and signals.
	var wg sync.WaitGroup
	sums := make(chan int, 16)
	for range 16 {
		wg.Go(func() {
			runtime.LockOSThread()
			total := 0
			for i := range 20000 {
				total += len(make([]byte, i%5000))
			}
			sums <- total
		})
	}
	wg.Wait()
	runtime.GC()
	println("still works")
}

func call(number, a, b, c uintptr) error {
	if _, _, errno := unix.Syscall6(number, a, b, c, 0, 0, 0); errno != 0 {
		return errno
	}
	return nil
}
