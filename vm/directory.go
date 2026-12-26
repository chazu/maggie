package vm

import (
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync/atomic"
)

// Things that a program can hand to code which may use nothing else: a Directory
// stands for the files in one place, an HttpClient for some hosts, and a gate for
// what a block does. What they stand for is in Go, out of the reach of messages.

// leash is how whoever made such a thing takes it back.
type leash struct {
	cut   atomic.Bool
	outer *leash       // of what this was made from
	maker *restriction // on the code that made it
}

func (vm *VM) newLeash(outer *leash) *leash {
	return &leash{outer: outer, maker: vm.currentRights()}
}

func (l *leash) revoked() bool { return l != nil && (l.cut.Load() || l.outer.revoked()) }

// mustHold signals PermissionDenied if the thing was taken back.
func (vm *VM) mustHold(l *leash, v Value) {
	if l.revoked() {
		vm.refusePermission("this " + vm.valueTypeName(v) + " was revoked")
	}
}

// revoke takes a thing back. Code that has less rights than the one that made it
// got it from there, and cannot do so.
func (vm *VM) revoke(l *leash, v Value) Value {
	if !l.maker.includes(vm.currentRights()) {
		vm.refuseRestricted("revoke")
	}
	l.cut.Store(true)
	return v
}

// ---------------------------------------------------------------------------
// Directory
// ---------------------------------------------------------------------------

// DirectoryObject gives access to the files in a directory, and to no others.
type DirectoryObject struct {
	vm       *VM
	root     *os.Root // which no path and no link leads out of
	path     string   // of the directory, for questions about permissions
	readOnly bool
	leash    *leash
	value    Value
}

func (vm *VM) newDirectory(d *DirectoryObject) Value {
	d.vm = vm
	d.value = makeExtensionValue(directoryMarker, d)
	return d.value
}

// directory answers what recv stands for.
func (vm *VM) directory(selector string, recv Value) *DirectoryObject {
	if e := recv.extensionObjectOf(); e != nil {
		if d, ok := e.obj.(*DirectoryObject); ok {
			return d
		}
	}
	vm.hollow(selector, recv)
	return nil
}

func (vm *VM) openDirectory(path string) Value {
	real := vm.mayRead(path)
	root, err := os.OpenRoot(real)
	if err != nil {
		return vm.newFailureResult("Cannot open directory: " + err.Error())
	}
	if real, err = filepath.Abs(real); err != nil {
		return vm.newFailureResult("Cannot open directory: " + err.Error())
	}
	return vm.newSuccessResult(vm.newDirectory(&DirectoryObject{root: root, path: real, leash: vm.newLeash(nil)}))
}

// The program must have permission for each file as well.

func (d *DirectoryObject) mayRead(name string) string {
	d.vm.mustHold(d.leash, d.value)
	d.vm.mayRead(filepath.Join(d.path, name))
	return name
}

func (d *DirectoryObject) mayChange() {
	d.vm.mustHold(d.leash, d.value)
	if d.readOnly {
		d.vm.refusePermission("this Directory is only for reading")
	}
}

func (d *DirectoryObject) mayWrite(name string) string {
	d.mayChange()
	d.vm.mayWrite(filepath.Join(d.path, name))
	return name
}

func (d *DirectoryObject) mayReplace(name string) string {
	d.mayChange()
	d.vm.mayReplace(filepath.Join(d.path, name))
	return name
}

func (d *DirectoryObject) readFile(name string) ([]byte, error) {
	return d.root.ReadFile(d.mayRead(name))
}

func (d *DirectoryObject) writeFile(name, contents string, mode os.FileMode, force bool) error {
	mode &= os.ModePerm
	err := d.root.WriteFile(d.mayWrite(name), []byte(contents), mode)
	if err == nil && force {
		err = d.root.Chmod(name, mode)
	}
	return err
}

func (d *DirectoryObject) open(name string) (*os.File, error) { return d.root.Open(d.mayRead(name)) }

func (d *DirectoryObject) openToAppend(name string) (*os.File, error) {
	return d.root.OpenFile(d.mayWrite(name), appending, 0o644)
}

func (d *DirectoryObject) stat(name string) (os.FileInfo, error) {
	return d.root.Stat(d.mayRead(name))
}

func (d *DirectoryObject) readDir(name string) ([]os.DirEntry, error) {
	f, err := d.open(name)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	entries, err := f.ReadDir(-1)
	slices.SortFunc(entries, func(a, b os.DirEntry) int { return strings.Compare(a.Name(), b.Name()) })
	return entries, err
}

func (d *DirectoryObject) mkdirAll(name string) error {
	return d.root.MkdirAll(d.mayWrite(name), 0o755)
}
func (d *DirectoryObject) remove(name string) error    { return d.root.Remove(d.mayReplace(name)) }
func (d *DirectoryObject) removeAll(name string) error { return d.root.RemoveAll(d.mayReplace(name)) }
func (d *DirectoryObject) rename(name, newName string) error {
	return d.root.Rename(d.mayReplace(name), d.mayReplace(newName))
}

func (d *DirectoryObject) glob(pattern string) ([]string, error) {
	d.mayRead(fixedPart(pattern))
	matches, err := fs.Glob(d.root.FS(), pattern)
	return slices.DeleteFunc(matches, func(name string) bool {
		return len(d.vm.visibleFiles([]string{filepath.Join(d.path, name)})) == 0
	}), err
}

func (vm *VM) registerDirectoryPrimitives(fileClass, directoryClass *Class) {
	fileClass.AddClassMethod1(vm.Selectors, "directory:", func(v *VM, recv, path Value) Value {
		return v.openDirectory(v.stringArg("directory:", 1, path))
	})
	directoryClass.AddMethod1(vm.Selectors, "directory:", func(v *VM, recv, path Value) Value {
		d := v.directory("directory:", recv)
		name := d.mayRead(v.stringArg("directory:", 1, path))
		root, err := d.root.OpenRoot(name)
		if err != nil {
			return v.newFailureResult("Cannot open directory: " + err.Error())
		}
		return v.newSuccessResult(v.newDirectory(&DirectoryObject{
			root: root, path: filepath.Join(d.path, name), readOnly: d.readOnly, leash: v.newLeash(d.leash)}))
	})
	directoryClass.AddMethod0(vm.Selectors, "readOnly", func(v *VM, recv Value) Value {
		d := v.directory("readOnly", recv)
		return v.newDirectory(&DirectoryObject{root: d.root, path: d.path, readOnly: true, leash: v.newLeash(d.leash)})
	})
	directoryClass.AddMethod0(vm.Selectors, "revoke", func(v *VM, recv Value) Value {
		return v.revoke(v.directory("revoke", recv).leash, recv)
	})
}
