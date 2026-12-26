//go:build !(linux && (amd64 || arm64))

package vm

import (
	"errors"
	"syscall"
)

const canLockDown = false

func workerAttributes() *syscall.SysProcAttr { return nil }

func lockDown(int64) error { return errors.New("not on this operating system") }
