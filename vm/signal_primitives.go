package vm

import (
	"os"
	"os/signal"
	"strings"
	"syscall"
)

var signalsByName = map[string]syscall.Signal{
	"SIGTERM": syscall.SIGTERM,
	"SIGINT":  syscall.SIGINT,
	"SIGHUP":  syscall.SIGHUP,
	"SIGQUIT": syscall.SIGQUIT,
	"SIGUSR1": syscall.SIGUSR1,
	"SIGUSR2": syscall.SIGUSR2,
	"SIGPIPE": syscall.SIGPIPE,
}

func (vm *VM) registerSignalPrimitives() {
	c := vm.createClass("Signal", vm.ObjectClass)
	vm.globals["Signal"] = vm.classValue(c)

	c.AddClassMethod2(vm.Selectors, "trap:toChannel:", func(v *VM, recv Value, nameVal, chVal Value) Value {
		name := strings.ToUpper(v.stringArg("trap:toChannel:", 1, nameVal))
		if !strings.HasPrefix(name, "SIG") {
			name = "SIG" + name
		}
		ch := v.channelArg("trap:toChannel:", 2, chVal)
		sig, ok := signalsByName[name]
		if !ok {
			return v.SignalPrimitiveError("trap:toChannel:", "there is no signal "+name)
		}

		incoming := make(chan os.Signal, 1)
		signal.Notify(incoming, sig)
		go func() {
			// When the channel is closed, the signal does again what it did.
			defer signal.Stop(incoming)
			for range incoming {
				if !ch.safeSend(v.Symbols.SymbolValue(name)) {
					return
				}
			}
		}()
		return recv
	})
}
