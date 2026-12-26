package vm

import (
	"encoding/json"
	"errors"
	"os"
	"sync"
	"time"
)

// An audit log has a line for each use that a program makes of something outside
// itself, or that it was refused. It is written before the use, and there is no
// use without it.
type auditLog struct {
	mu   sync.Mutex
	file *os.File
	path string // without links; the program may not write there
	seen map[auditEntry]bool
}

// auditEntry is a line of the log, as JSON.
type auditEntry struct {
	Time    string `json:"time,omitempty"`
	Use     string `json:"use"`  // read, write, net, run or env, as in permissions, or global
	Name    string `json:"name"` // of the file, host, program or variable
	Args    string `json:"args,omitempty"`
	Allowed bool   `json:"allowed"`
	Sandbox bool   `json:"sandbox,omitempty"` // whether restricted code did it
	By      string `json:"by,omitempty"`      // the place in the program
}

// maxSeenRefusals is how many refusals to name a global are told apart.
const maxSeenRefusals = 10000

// SetAudit has the VM append to an audit log from now on.
func (vm *VM) SetAudit(path string) error {
	file, err := os.OpenFile(path, os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0o600)
	if err != nil {
		return err
	}
	real, ok := realPath(path, true)
	if !ok {
		return errors.New(path + " has no place")
	}
	vm.audit.Store(&auditLog{file: file, path: real, seen: map[auditEntry]bool{}})
	return nil
}

// record writes to the audit log, if there is one.
func (vm *VM) record(use, name string, args []string, allowed bool) {
	log := vm.audit.Load()
	if log == nil {
		return
	}
	i := vm.currentInterpreter()
	e := auditEntry{Use: use, Name: name, Allowed: allowed, Sandbox: i.rights() != nil}
	if place := i.placeInProgram(); place != nil {
		e.By = place.String()
	}
	if len(args) > 0 {
		text, _ := json.Marshal(args)
		e.Args = string(text)
	}
	if !log.write(e) && allowed {
		vm.refusePermission("this program may do nothing outside itself: the audit log cannot be written")
	}
}

func (log *auditLog) write(e auditEntry) bool {
	log.mu.Lock()
	defer log.mu.Unlock()
	if e.Use == "global" { // a sandbox can try as often as it likes
		if log.seen[e] || len(log.seen) >= maxSeenRefusals {
			return true
		}
		log.seen[e] = true
	}
	e.Time = time.Now().UTC().Format(time.RFC3339Nano)
	line, err := json.Marshal(e)
	if err == nil {
		_, err = log.file.Write(append(line, '\n'))
	}
	return err == nil
}

// placeInProgram answers the innermost place that is not in the library.
func (i *Interpreter) placeInProgram() *TraceFrame {
	j, _ := i.innermostOutsideLibrary()
	if j < 0 {
		return nil
	}
	place := i.traceFrame(j)
	return &place
}
