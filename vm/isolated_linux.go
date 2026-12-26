//go:build linux && (amd64 || arm64)

package vm

import (
	"fmt"
	"os"
	"runtime"
	"syscall"
	"unsafe"

	"golang.org/x/sys/unix"
)

const canLockDown = true

func workerAttributes() *syscall.SysProcAttr {
	return &syscall.SysProcAttr{Setpgid: true, Pdeathsig: syscall.SIGKILL}
}

// lockDown takes away from this process, for good, all that it could do to the
// world: files, the network, other processes, more memory than it needs. From
// then on the kernel refuses each system call that is not on a short list of
// those that computing, and writing to an open pipe, take.
func lockDown(memory int64) error {
	size, data, err := memoryInUse()
	if err != nil {
		return err
	}
	// The garbage collector needs some more than the objects do, and each thread
	// has a stack. Much more is reserved than ever used.
	more := 4*uint64(memory) + 512<<20
	for resource, limit := range map[int]uint64{
		unix.RLIMIT_DATA: data + more, unix.RLIMIT_AS: size + more + 16<<30, unix.RLIMIT_CORE: 0, unix.RLIMIT_FSIZE: 0, unix.RLIMIT_NOFILE: 64,
	} {
		if err := unix.Setrlimit(resource, &unix.Rlimit{Cur: limit, Max: limit}); err != nil {
			return fmt.Errorf("setrlimit: %w", err)
		}
	}
	runtime.LockOSThread()
	defer runtime.UnlockOSThread()
	if err := unix.Prctl(unix.PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0); err != nil {
		return fmt.Errorf("no_new_privs: %w", err)
	}
	filter := systemCallFilter(uint32(os.Getpid()))
	program := unix.SockFprog{Len: uint16(len(filter)), Filter: &filter[0]}
	r, _, errno := unix.Syscall(unix.SYS_SECCOMP, unix.SECCOMP_SET_MODE_FILTER, unix.SECCOMP_FILTER_FLAG_TSYNC, uintptr(unsafe.Pointer(&program)))
	runtime.KeepAlive(filter)
	if errno != 0 {
		return fmt.Errorf("seccomp: %w", errno)
	}
	if r != 0 {
		return fmt.Errorf("seccomp: thread %d was not ready", r)
	}
	// Better no sandbox than one that only looks like it.
	if f, err := os.Open("/"); err == nil {
		f.Close()
		return fmt.Errorf("seccomp has no effect")
	}
	return nil
}

// memoryInUse answers how many bytes of addresses this process has, and how many
// of those are for data.
func memoryInUse() (size, data uint64, err error) {
	text, err := os.ReadFile("/proc/self/statm")
	if err != nil {
		return 0, 0, err
	}
	var skip uint64
	_, err = fmt.Sscan(string(text), &size, &skip, &skip, &skip, &skip, &data)
	page := uint64(os.Getpagesize())
	return size * page, data * page, err
}

// harmlessCalls are the system calls that Go's runtime makes, and C's to start
// threads. They work on this process, or on files that are open already.
var harmlessCalls = []uint32{
	unix.SYS_READ, unix.SYS_WRITE, unix.SYS_PREAD64, unix.SYS_CLOSE, unix.SYS_FSTAT, unix.SYS_FCNTL, unix.SYS_LSEEK,
	unix.SYS_FUTEX, unix.SYS_SCHED_YIELD, unix.SYS_SCHED_GETAFFINITY, unix.SYS_NANOSLEEP, unix.SYS_CLOCK_NANOSLEEP,
	unix.SYS_CLOCK_GETTIME, unix.SYS_CLOCK_GETRES, unix.SYS_GETTIMEOFDAY, unix.SYS_GETRANDOM, unix.SYS_GETPID, unix.SYS_GETTID,
	unix.SYS_MUNMAP, unix.SYS_MADVISE, unix.SYS_BRK,
	unix.SYS_RT_SIGACTION, unix.SYS_RT_SIGPROCMASK, unix.SYS_RT_SIGRETURN, unix.SYS_SIGALTSTACK, unix.SYS_RESTART_SYSCALL,
	unix.SYS_EPOLL_CREATE1, unix.SYS_EPOLL_CTL, unix.SYS_EPOLL_PWAIT, unix.SYS_EVENTFD2, unix.SYS_PIPE2, unix.SYS_PPOLL,
	unix.SYS_SET_ROBUST_LIST, unix.SYS_SET_TID_ADDRESS, unix.SYS_RSEQ, unix.SYS_EXIT, unix.SYS_EXIT_GROUP,
}

// systemCallFilter answers a program for the kernel that allows harmlessCalls,
// new threads but not processes, memory that holds no machine code, and signals
// to this process.
func systemCallFilter(pid uint32) []unix.SockFilter {
	const (
		load      = unix.BPF_LD | unix.BPF_W | unix.BPF_ABS
		ifEqual   = unix.BPF_JMP | unix.BPF_JEQ | unix.BPF_K
		ifAnyBit  = unix.BPF_JMP | unix.BPF_JSET | unix.BPF_K
		answer    = unix.BPF_RET | unix.BPF_K
		refuse    = unix.SECCOMP_RET_ERRNO | uint32(unix.EPERM)
		unknown   = unix.SECCOMP_RET_ERRNO | uint32(unix.ENOSYS)
		number    = 0 // where these are in struct seccomp_data
		machine   = 4
		arguments = 16
	)
	arch := uint32(unix.AUDIT_ARCH_X86_64)
	if runtime.GOARCH == "arm64" {
		arch = unix.AUDIT_ARCH_AARCH64
	}
	p := []unix.SockFilter{
		{Code: load, K: machine},
		{Code: ifEqual, K: arch, Jt: 1},
		{Code: answer, K: unix.SECCOMP_RET_KILL_PROCESS},
		{Code: load, K: number},
	}
	for _, call := range harmlessCalls {
		p = append(p, unix.SockFilter{Code: ifEqual, K: call, Jf: 1}, unix.SockFilter{Code: answer, K: unix.SECCOMP_RET_ALLOW})
	}
	// when adds a call that depends on the lower half of an argument
	when := func(call uint32, argument uint32, test uint16, k, ifTrue, ifFalse uint32) {
		p = append(p,
			unix.SockFilter{Code: ifEqual, K: call, Jf: 4},
			unix.SockFilter{Code: load, K: arguments + 8*argument}, // both machines are little-endian
			unix.SockFilter{Code: test, K: k, Jf: 1},
			unix.SockFilter{Code: answer, K: ifTrue},
			unix.SockFilter{Code: answer, K: ifFalse})
	}
	when(unix.SYS_CLONE, 0, ifAnyBit, unix.CLONE_THREAD, unix.SECCOMP_RET_ALLOW, refuse)
	when(unix.SYS_MMAP, 2, ifAnyBit, unix.PROT_EXEC, refuse, unix.SECCOMP_RET_ALLOW)
	when(unix.SYS_MPROTECT, 2, ifAnyBit, unix.PROT_EXEC, refuse, unix.SECCOMP_RET_ALLOW)
	when(unix.SYS_TGKILL, 0, ifEqual, pid, unix.SECCOMP_RET_ALLOW, refuse)
	return append(p,
		// A filter cannot see the flags of clone3. C's library then uses clone.
		unix.SockFilter{Code: ifEqual, K: unix.SYS_CLONE3, Jf: 1}, unix.SockFilter{Code: answer, K: unknown},
		unix.SockFilter{Code: answer, K: refuse})
}
