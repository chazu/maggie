package vm

import (
	"context"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"runtime"
	"runtime/debug"
	"strings"
	"time"
)

// An isolated sandbox is a process of the operating system, which gives up all
// access to the world before it looks at the code: see lockDown. What the code
// makes of the virtual machine then does not matter. All it has are three pipes,
// for its output, its answer and what it complains of, and this program trusts
// nothing that comes out of them.

// IsolatedWorkerName is what a program is called, in os.Args[0], that is to call
// ServeIsolated and do nothing else.
const IsolatedWorkerName = "maggie-isolated"

// maxIsolatedAnswer is the most bytes that an answer may have.
const maxIsolatedAnswer = 16 << 20

// isolatedStart is how long a worker may take to get ready.
var isolatedStart = 5 * time.Second

// IsolatedWorker starts this program again as one that calls ServeIsolated.
func IsolatedWorker(ctx context.Context) *exec.Cmd {
	program, err := os.Executable()
	if err != nil {
		program = os.Args[0]
	}
	cmd := exec.CommandContext(ctx, program)
	cmd.Args = []string{IsolatedWorkerName}
	return cmd
}

// SetIsolatedWorker says how to start a program that calls ServeIsolated: with
// IsolatedWorker, if this one does so when it has the right name.
func (vm *VM) SetIsolatedWorker(command func(context.Context) *exec.Cmd) {
	vm.checkNotFrozen("SetIsolatedWorker")
	vm.isolatedWorker = command
}

// ---------------------------------------------------------------------------
// The side that asks
// ---------------------------------------------------------------------------

// evaluateIsolated answers the Result of evaluating source in a worker.
func (vm *VM) evaluateIsolated(source string, limits sandboxLimits) Value {
	vm.refuseRestricted("an isolated sandbox")
	if vm.isolatedWorker == nil {
		return vm.newFailureResult("this program cannot start an isolated sandbox")
	}
	if !canLockDown {
		return vm.newFailureResult("there are no isolated sandboxes on " + runtime.GOOS + "/" + runtime.GOARCH + " yet")
	}
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	var w workerRun
	finished := make(chan struct{})
	go func() {
		defer close(finished)
		w.run(vm.isolatedWorker(ctx), source, limits)
	}()
	var late <-chan time.Time
	if limits.time > 0 {
		timer := time.NewTimer(limits.time + isolatedStart)
		defer timer.Stop()
		late = timer.C
	}
	isLate := false
	select {
	case <-finished:
	case <-late:
		isLate = true
	case <-vm.killSignal():
	}
	cancel()
	<-finished
	vm.abortIfKilled()
	vm.printTo(os.Stdout, harmless(w.output.String()))
	switch {
	case isLate:
		return vm.newFailureResult(fmt.Sprintf("LimitExceeded: the sandbox needed more than %d milliseconds", limits.time.Milliseconds()))
	case w.output.full:
		return vm.newFailureResult(fmt.Sprintf("LimitExceeded: the sandbox needed more than %d bytes of output", limits.output))
	case w.answer.full:
		return vm.newFailureResult(fmt.Sprintf("the answer has more than %d bytes", maxIsolatedAnswer))
	case w.answer.Len() == 0 && strings.Contains(w.errors.String(), "out of memory"),
		w.answer.Len() == 0 && strings.Contains(w.errors.String(), "cannot allocate memory"):
		return vm.newFailureResult(fmt.Sprintf("LimitExceeded: the sandbox needed more than %d bytes of memory", limits.memory))
	case w.answer.Len() == 0:
		return vm.newFailureResult(fmt.Sprintf("the isolated sandbox died: %v", w.err))
	}
	answer := w.answer.String()
	if answer[0] == 0 {
		return vm.newFailureResult(harmless(answer[1:]))
	}
	d := &decoder{vm: vm, b: []byte(answer[1:]), data: true}
	var v Value
	if err := d.run(func() { v = d.valueIn(nil) }); err != nil {
		return vm.newFailureResult("the isolated sandbox answered something unreadable")
	}
	return vm.newSuccessResult(v)
}

// limitedBuffer keeps what is written to it, up to a limit. It stops whoever
// writes more.
type limitedBuffer struct {
	strings.Builder
	limit int64
	full  bool
}

func (b *limitedBuffer) Write(data []byte) (int, error) {
	if b.full = b.full || int64(b.Len()+len(data)) > b.limit; b.full {
		return 0, errors.New("too much")
	}
	return b.Builder.Write(data)
}

type workerRun struct {
	output, answer, errors limitedBuffer
	err                    error
}

func (w *workerRun) run(cmd *exec.Cmd, source string, limits sandboxLimits) {
	// The worker ends when this thread does, so that none outlives the program.
	runtime.LockOSThread()
	defer runtime.UnlockOSThread()

	w.output.limit, w.answer.limit, w.errors.limit = limits.output, maxIsolatedAnswer, 1<<16
	var request []byte
	for _, n := range []int64{limits.memory, limits.processes, limits.output, limits.time.Milliseconds()} {
		request = binary.AppendVarint(request, n)
	}
	cmd.Stdin = strings.NewReader(string(request) + source)
	cmd.Stdout, cmd.Stderr = &w.output, &w.errors
	cmd.Env, cmd.Dir = []string{}, "/"
	cmd.SysProcAttr = workerAttributes()
	cmd.WaitDelay = time.Second
	near, far, err := os.Pipe()
	if err != nil {
		w.err = err
		return
	}
	defer near.Close()
	cmd.ExtraFiles = []*os.File{far}
	err = cmd.Start()
	far.Close()
	if err != nil {
		w.err = err
		return
	}
	if _, err := io.Copy(&w.answer, near); err != nil {
		_ = cmd.Process.Kill()
	}
	w.err = cmd.Wait()
}

// ---------------------------------------------------------------------------
// The side that answers
// ---------------------------------------------------------------------------

// ServeIsolated evaluates the code that the program which started this one has
// sent, and answers it. The VM must have its image and compiler.
func (vm *VM) ServeIsolated() {
	answer := os.NewFile(3, "answer")
	fail := func(text string) { _, _ = answer.Write(append([]byte{0}, text...)) }
	request, err := io.ReadAll(os.Stdin)
	if err != nil || answer == nil {
		return
	}
	var limits [4]int64
	for i := range limits {
		n, size := binary.Varint(request)
		if size <= 0 {
			fail("it got an incomplete request")
			return
		}
		limits[i], request = n, request[size:]
	}
	_, _ = time.Now().Zone() // reads the time zone, which is not possible later
	debug.SetMemoryLimit(limits[0] + 64<<20)
	if err := lockDown(limits[0]); err != nil {
		fail("this computer cannot isolate a sandbox: " + err.Error())
		return
	}

	class := vm.Classes.Lookup("Sandbox")
	sandbox := vm.Send(vm.classValue(class), "new", nil)
	for i, selector := range []string{"memory:", "processes:", "output:", "time:"} {
		if limits[i] > 0 {
			vm.Send(sandbox, selector, []Value{FromSmallInt(limits[i])})
		}
	}
	result := vm.registry.GetResultFromValue(vm.Send(sandbox, "evaluate:", []Value{vm.registry.NewStringValue(string(request))}))
	if result.resultType != ResultSuccess {
		fail(vm.getStringLike(result.value))
		return
	}
	e := &encoder{vm: vm, b: []byte{1}, numbers: newNumbers(), data: true}
	if err := e.run(func() { e.value(result.value) }); err != nil {
		fail(err.Error())
		return
	}
	_, _ = answer.Write(e.b)
}

// dataClasses are those whose instances leave an isolated sandbox. They consist
// of nothing but other values.
var dataClasses = nameSet(`Array Association Bag ByteArray Dictionary Fraction IdentityDictionary Interval
	OrderedCollection Point Set`)

func isDataClass(c *Class) bool { return c != nil && c.Library && dataClasses[c.FullName()] }
