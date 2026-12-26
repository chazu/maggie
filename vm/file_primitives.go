package vm

import (
	"bytes"
	"io"
	"os"
	"path/filepath"
	"strings"
)

// ---------------------------------------------------------------------------
// File I/O Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerFilePrimitives() {
	// Create File class
	fileClass := vm.createClass("File", vm.ObjectClass)
	vm.globals["File"] = vm.classValue(fileClass)
	directoryClass := vm.createClass("Directory", vm.ObjectClass)
	vm.globals["Directory"] = vm.classValue(directoryClass)
	vm.symbolDispatch.Register(directoryMarker, &SymbolTypeEntry{Class: directoryClass})

	// What a Directory understands, File class does as well, so that one can take
	// the place of the other.
	def1 := func(selector string, f func(v *VM, f fileTree, a Value) Value) {
		fileClass.AddClassMethod1(vm.Selectors, selector, func(v *VM, recv, a Value) Value { return f(v, allFiles{v}, a) })
		directoryClass.AddMethod1(vm.Selectors, selector, func(v *VM, recv, a Value) Value { return f(v, v.directory(selector, recv), a) })
	}
	def2 := func(selector string, f func(v *VM, f fileTree, a, b Value) Value) {
		fileClass.AddClassMethod2(vm.Selectors, selector, func(v *VM, recv, a, b Value) Value { return f(v, allFiles{v}, a, b) })
		directoryClass.AddMethod2(vm.Selectors, selector, func(v *VM, recv, a, b Value) Value { return f(v, v.directory(selector, recv), a, b) })
	}
	def3 := func(selector string, f func(v *VM, f fileTree, a, b, c Value) Value) {
		fileClass.AddClassMethod3(vm.Selectors, selector, func(v *VM, recv, a, b, c Value) Value { return f(v, allFiles{v}, a, b, c) })
		directoryClass.AddMethod3(vm.Selectors, selector, func(v *VM, recv, a, b, c Value) Value { return f(v, v.directory(selector, recv), a, b, c) })
	}

	// ---------------------------------------------------------------------------
	// Reading files
	// ---------------------------------------------------------------------------

	// readFileContents: path - Read entire file contents as a string
	// Returns Success wrapping the contents, or Failure if the file can't be
	// read — the same tagged Result shape as writeFileContents:contents:
	// (previously success returned the bare string, so isSuccess DNU'd only
	// on the happy path).
	def1("readFileContents:", func(v *VM, f fileTree, pathVal Value) Value {
		content, err := f.readFile(v.stringArg("readFileContents:", 1, pathVal))
		if err != nil {
			return v.newFailureResult("Cannot read file: " + err.Error())
		}

		return v.newSuccessResult(v.registry.NewStringValue(string(content)))
	})

	// ---------------------------------------------------------------------------
	// Writing files
	// ---------------------------------------------------------------------------

	// writeFileContents:contents: - Write string contents to a file
	// Returns Success with the path, or Failure if write fails
	def2("writeFileContents:contents:", func(v *VM, f fileTree, pathVal, contentsVal Value) Value {
		path := v.stringArg("writeFileContents:contents:", 1, pathVal)

		contents := v.stringArg("writeFileContents:contents:", 2, contentsVal)

		err := f.writeFile(path, contents, 0o644, false)
		if err != nil {
			return v.newFailureResult("Cannot write file: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// writeFileContents:contents:mode: - Write string contents with explicit mode
	// Returns Success with the path, or Failure if write fails
	def3("writeFileContents:contents:mode:", func(v *VM, f fileTree, pathVal, contentsVal, modeVal Value) Value {
		path := v.stringArg("writeFileContents:contents:mode:", 1, pathVal)
		mode := os.FileMode(uint32(v.intArg("writeFileContents:contents:mode:", 3, modeVal)) & 0o7777)
		contents := v.stringArg("writeFileContents:contents:mode:", 2, contentsVal)

		if err := f.writeFile(path, contents, mode, true); err != nil {
			return v.newFailureResult("Cannot write file: " + err.Error())
		}
		return v.newSuccessResult(pathVal)
	})

	// appendToFile:contents: - Append string contents to a file
	// Creates the file if it doesn't exist
	def2("appendToFile:contents:", func(v *VM, f fileTree, pathVal, contentsVal Value) Value {
		path := v.stringArg("appendToFile:contents:", 1, pathVal)

		contents := v.stringArg("appendToFile:contents:", 2, contentsVal)

		file, err := f.openToAppend(path)
		if err != nil {
			return v.newFailureResult("Cannot open file: " + err.Error())
		}
		defer file.Close()

		_, err = file.WriteString(contents)
		if err != nil {
			return v.newFailureResult("Cannot append to file: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// ---------------------------------------------------------------------------
	// File existence and info
	// ---------------------------------------------------------------------------

	// exists: path - Check if a file or directory exists
	// Returns true or false
	def1("exists:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("exists:", 1, pathVal)

		_, err := f.stat(path)
		if err == nil {
			return True
		}
		return False
	})

	// isDirectory: path - Check if path is a directory
	def1("isDirectory:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("isDirectory:", 1, pathVal)

		info, err := f.stat(path)
		if err != nil {
			return False
		}
		if info.IsDir() {
			return True
		}
		return False
	})

	// isFile: path - Check if path is a regular file
	def1("isFile:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("isFile:", 1, pathVal)

		info, err := f.stat(path)
		if err != nil {
			return False
		}
		if info.Mode().IsRegular() {
			return True
		}
		return False
	})

	// ---------------------------------------------------------------------------
	// Directory operations
	// ---------------------------------------------------------------------------

	// listDirectory: path - List files and directories in a directory
	// Returns Success wrapping an Array of filenames, or Failure if the
	// directory can't be read.
	def1("listDirectory:", func(v *VM, f fileTree, pathVal Value) Value {
		entries, err := f.readDir(v.stringArg("listDirectory:", 1, pathVal))
		if err != nil {
			return v.newFailureResult("Cannot read directory: " + err.Error())
		}

		values := make([]Value, len(entries))
		for i, entry := range entries {
			values[i] = v.registry.NewStringValue(entry.Name())
		}
		return v.newSuccessResult(v.NewArrayWithElements(values))
	})

	// createDirectory: path - Create a directory (and parents if needed)
	def1("createDirectory:", func(v *VM, f fileTree, pathVal Value) Value {
		err := f.mkdirAll(v.stringArg("createDirectory:", 1, pathVal))
		if err != nil {
			return v.newFailureResult("Cannot create directory: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// ---------------------------------------------------------------------------
	// File manipulation
	// ---------------------------------------------------------------------------

	// delete: path - Delete a file or empty directory
	def1("delete:", func(v *VM, f fileTree, pathVal Value) Value {
		err := f.remove(v.stringArg("delete:", 1, pathVal))
		if err != nil {
			return v.newFailureResult("Cannot delete: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// rename:to: - Rename/move a file or directory
	def2("rename:to:", func(v *VM, f fileTree, oldPathVal, newPathVal Value) Value {
		oldPath := v.stringArg("rename:to:", 1, oldPathVal)
		newPath := v.stringArg("rename:to:", 2, newPathVal)

		err := f.rename(oldPath, newPath)
		if err != nil {
			return v.newFailureResult("Cannot rename: " + err.Error())
		}

		return v.newSuccessResult(newPathVal)
	})

	// copy:to: - Copy a file
	def2("copy:to:", func(v *VM, f fileTree, srcVal, dstVal Value) Value {
		src := v.stringArg("copy:to:", 1, srcVal)
		dst := v.stringArg("copy:to:", 2, dstVal)

		content, err := f.readFile(src)
		if err != nil {
			return v.newFailureResult("Cannot read source: " + err.Error())
		}

		err = f.writeFile(dst, string(content), 0o644, false)
		if err != nil {
			return v.newFailureResult("Cannot write destination: " + err.Error())
		}

		return v.newSuccessResult(dstVal)
	})

	// ---------------------------------------------------------------------------
	// Path manipulation
	// ---------------------------------------------------------------------------

	// basename: path - Get the last element of a path
	def1("basename:", func(v *VM, _ fileTree, pathVal Value) Value {
		path := v.stringArg("basename:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Base(path))
	})

	// dirname: path - Get the directory portion of a path
	def1("dirname:", func(v *VM, _ fileTree, pathVal Value) Value {
		path := v.stringArg("dirname:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Dir(path))
	})

	// extension: path - Get the file extension (including dot)
	def1("extension:", func(v *VM, _ fileTree, pathVal Value) Value {
		path := v.stringArg("extension:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Ext(path))
	})

	// join:with: - Join path components
	def2("join:with:", func(v *VM, _ fileTree, path1Val, path2Val Value) Value {
		path1 := v.stringArg("join:with:", 1, path1Val)
		path2 := v.stringArg("join:with:", 2, path2Val)
		return v.registry.NewStringValue(filepath.Join(path1, path2))
	})

	// absolutePath: path - Convert to absolute path
	fileClass.AddClassMethod1(vm.Selectors, "absolutePath:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.stringArg("absolutePath:", 1, pathVal)
		abs, err := filepath.Abs(path)
		if err != nil {
			return v.SignalPrimitiveError("absolutePath:", err.Error())
		}
		return v.registry.NewStringValue(abs)
	})

	// workingDirectory - Get current working directory (Success with the
	// path string, or Failure)
	fileClass.AddClassMethod0(vm.Selectors, "workingDirectory", func(v *VM, recv Value) Value {
		wd, err := os.Getwd()
		if err != nil {
			return v.newFailureResult("Cannot get working directory: " + err.Error())
		}
		return v.newSuccessResult(v.registry.NewStringValue(wd))
	})

	// homeDirectory - Get user's home directory (Success with the path
	// string, or Failure)
	fileClass.AddClassMethod0(vm.Selectors, "homeDirectory", func(v *VM, recv Value) Value {
		v.mayKnow("HOME")
		home, err := os.UserHomeDir()
		if err != nil {
			return v.newFailureResult("Cannot get home directory: " + err.Error())
		}
		return v.newSuccessResult(v.registry.NewStringValue(home))
	})

	// ---------------------------------------------------------------------------
	// File metadata
	// ---------------------------------------------------------------------------

	// size: path - Get file size in bytes (Success with the Integer, or Failure)
	def1("size:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("size:", 1, pathVal)
		info, err := f.stat(path)
		if err != nil {
			return v.newFailureResult("Cannot stat file: " + err.Error())
		}
		return v.newSuccessResult(FromSmallInt(info.Size()))
	})

	// readFrom:offset: path offset - Tail a file from a byte offset.
	// Reads from the given byte offset to EOF, then trims to the last complete
	// line (up to and including the final '\n'), and returns Success wrapping a
	// 2-element Array (or Failure if the file cannot be opened/read):
	//   { completeContent<String>, newByteOffset<Integer> }
	// newByteOffset is offset + the exact number of BYTES consumed, so the caller
	// can pass it straight back next time — byte-correct regardless of UTF-8, and
	// any partial trailing line is left for the next read (no split-line parsing).
	// Lets a caller tail a growing .jsonl by reading only newly-appended lines
	// instead of re-reading the whole file. A negative offset signals;
	// a past-EOF offset yields empty content and an unchanged offset.
	def2("readFrom:offset:", func(v *VM, f fileTree, pathVal, offsetVal Value) Value {
		path := v.stringArg("readFrom:offset:", 1, pathVal)
		offset := v.intArg("readFrom:offset:", 2, offsetVal)
		if offset < 0 {
			return v.SignalPrimitiveError("readFrom:offset:", "the offset must not be negative")
		}
		file, err := f.open(path)
		if err != nil {
			return v.newFailureResult("Cannot open file: " + err.Error())
		}
		defer file.Close()
		if _, err := file.Seek(offset, io.SeekStart); err != nil {
			return v.newFailureResult("Cannot seek file: " + err.Error())
		}
		buf, err := io.ReadAll(file)
		if err != nil {
			return v.newFailureResult("Cannot read file: " + err.Error())
		}
		// Consume only up to the last complete line; leave any partial for later.
		end := bytes.LastIndexByte(buf, '\n') + 1 // 0 if no newline present
		content := buf[:end]
		newOffset := offset + int64(end)
		return v.newSuccessResult(v.NewArrayWithElements([]Value{
			v.registry.NewStringValue(string(content)),
			FromSmallInt(newOffset),
		}))
	})

	// modificationTime: path - Get file modification time as Unix milliseconds
	// (Success with the Integer, or Failure)
	def1("modificationTime:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("modificationTime:", 1, pathVal)
		info, err := f.stat(path)
		if err != nil {
			return v.newFailureResult("Cannot stat file: " + err.Error())
		}
		return v.newSuccessResult(FromSmallInt(info.ModTime().UnixMilli()))
	})

	// ---------------------------------------------------------------------------
	// Recursive deletion
	// ---------------------------------------------------------------------------

	// deleteAll: path - Recursively delete a file or directory
	def1("deleteAll:", func(v *VM, f fileTree, pathVal Value) Value {
		path := v.stringArg("deleteAll:", 1, pathVal)
		if path == "" { // which os.RemoveAll takes for a success
			return v.newFailureResult("Cannot delete: the path is empty")
		}
		err := f.removeAll(path)
		if err != nil {
			return v.newFailureResult("Cannot delete: " + err.Error())
		}
		return v.newSuccessResult(pathVal)
	})

	// ---------------------------------------------------------------------------
	// Glob
	// ---------------------------------------------------------------------------

	// glob:in: pattern dir - Find files matching a glob pattern in a directory
	// Returns Success wrapping an Array of matching paths, or Failure on error
	def2("glob:in:", func(v *VM, f fileTree, patternVal, dirVal Value) Value {
		pattern := v.stringArg("glob:in:", 1, patternVal)
		dir := v.stringArg("glob:in:", 2, dirVal)
		matches, err := f.glob(filepath.Join(dir, pattern))
		if err != nil {
			return v.newFailureResult("Invalid glob pattern: " + err.Error())
		}
		values := make([]Value, len(matches))
		for i, m := range matches {
			values[i] = v.registry.NewStringValue(m)
		}
		return v.newSuccessResult(v.NewArrayWithElements(values))
	})

	// ---------------------------------------------------------------------------
	// Temporary files
	// ---------------------------------------------------------------------------

	// tempFile - Create a temporary file in the default temp directory
	// Returns Success with the path, or Failure on error
	fileClass.AddClassMethod0(vm.Selectors, "tempFile", func(v *VM, recv Value) Value {
		v.mayWrite(os.TempDir())
		f, err := os.CreateTemp("", "maggie-*")
		if err != nil {
			return v.newFailureResult("Cannot create temp file: " + err.Error())
		}
		name := f.Name()
		f.Close()
		return v.newSuccessResult(v.registry.NewStringValue(name))
	})

	// tempFileWithPrefix: prefix - Create a temporary file with a given prefix
	// Returns Success with the path, or Failure on error
	fileClass.AddClassMethod1(vm.Selectors, "tempFileWithPrefix:", func(v *VM, recv Value, prefixVal Value) Value {
		prefix := v.stringArg("tempFileWithPrefix:", 1, prefixVal)
		v.mayWrite(os.TempDir())
		f, err := os.CreateTemp("", prefix+"-*")
		if err != nil {
			return v.newFailureResult("Cannot create temp file: " + err.Error())
		}
		name := f.Name()
		f.Close()
		return v.newSuccessResult(v.registry.NewStringValue(name))
	})

	vm.registerDirectoryPrimitives(fileClass, directoryClass)
}

// fileTree is what the messages about files work on: all files, or those in one
// directory. It asks for permission.
type fileTree interface {
	readFile(name string) ([]byte, error)
	writeFile(name, contents string, mode os.FileMode, force bool) error // of an existing file too, if force
	open(name string) (*os.File, error)
	openToAppend(name string) (*os.File, error)
	stat(name string) (os.FileInfo, error)
	readDir(name string) ([]os.DirEntry, error)
	mkdirAll(name string) error
	remove(name string) error
	removeAll(name string) error
	rename(name, newName string) error
	glob(pattern string) ([]string, error)
}

const appending = os.O_APPEND | os.O_CREATE | os.O_WRONLY

// allFiles are those that the program may use.
type allFiles struct{ vm *VM }

func (f allFiles) readFile(name string) ([]byte, error) { return os.ReadFile(f.vm.mayRead(name)) }

func (f allFiles) writeFile(name, contents string, mode os.FileMode, force bool) error {
	name = f.vm.mayWrite(name)
	err := os.WriteFile(name, []byte(contents), mode)
	if err == nil && force {
		err = os.Chmod(name, mode)
	}
	return err
}

func (f allFiles) open(name string) (*os.File, error) { return os.Open(f.vm.mayRead(name)) }
func (f allFiles) openToAppend(name string) (*os.File, error) {
	return os.OpenFile(f.vm.mayWrite(name), appending, 0o644)
}
func (f allFiles) stat(name string) (os.FileInfo, error)      { return os.Stat(f.vm.mayRead(name)) }
func (f allFiles) readDir(name string) ([]os.DirEntry, error) { return os.ReadDir(f.vm.mayRead(name)) }
func (f allFiles) mkdirAll(name string) error                 { return os.MkdirAll(f.vm.mayWrite(name), 0o755) }
func (f allFiles) remove(name string) error                   { return os.Remove(f.vm.mayReplace(name)) }
func (f allFiles) removeAll(name string) error                { return os.RemoveAll(f.vm.mayReplace(name)) }
func (f allFiles) rename(name, newName string) error {
	return os.Rename(f.vm.mayReplace(name), f.vm.mayReplace(newName))
}

func (f allFiles) glob(pattern string) ([]string, error) {
	f.vm.mayRead(fixedPart(pattern))
	matches, err := filepath.Glob(pattern)
	return f.vm.visibleFiles(matches), err
}

// fixedPart answers the directory that everything a glob pattern can match is in.
func fixedPart(pattern string) string {
	for strings.ContainsAny(pattern, `*?[\`) {
		pattern = filepath.Dir(pattern)
	}
	return pattern
}

// valueToString converts a Value to a Go string.
// Works with String values and Symbol values.
func (vm *VM) valueToString(v Value) string {
	if IsStringValue(v) {
		return vm.registry.GetStringContent(v)
	}
	if v.IsSymbol() {
		return vm.Symbols.Name(v.SymbolID())
	}
	return ""
}

// newSuccessResult creates a Success result wrapping a value.
func (vm *VM) newSuccessResult(val Value) Value {
	r := createResult(ResultSuccess, val)
	return vm.registry.RegisterResultValue(r)
}
