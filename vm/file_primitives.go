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

	// ---------------------------------------------------------------------------
	// Reading files
	// ---------------------------------------------------------------------------

	// readFileContents: path - Read entire file contents as a string
	// Returns Success wrapping the contents, or Failure if the file can't be
	// read — the same tagged Result shape as writeFileContents:contents:
	// (previously success returned the bare string, so isSuccess DNU'd only
	// on the happy path).
	fileClass.AddClassMethod1(vm.Selectors, "readFileContents:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("readFileContents:", 1, pathVal))

		content, err := os.ReadFile(path)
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
	fileClass.AddClassMethod2(vm.Selectors, "writeFileContents:contents:", func(v *VM, recv Value, pathVal, contentsVal Value) Value {
		path := v.stringArg("writeFileContents:contents:", 1, pathVal)

		contents := v.stringArg("writeFileContents:contents:", 2, contentsVal)

		err := os.WriteFile(v.mayWrite(path), []byte(contents), 0644)
		if err != nil {
			return v.newFailureResult("Cannot write file: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// writeFileContents:contents:mode: - Write string contents with explicit mode
	// Returns Success with the path, or Failure if write fails
	fileClass.AddClassMethod3(vm.Selectors, "writeFileContents:contents:mode:", func(v *VM, recv Value, pathVal, contentsVal, modeVal Value) Value {
		path := v.stringArg("writeFileContents:contents:mode:", 1, pathVal)
		mode := os.FileMode(uint32(v.intArg("writeFileContents:contents:mode:", 3, modeVal)) & 0o7777)
		contents := v.stringArg("writeFileContents:contents:mode:", 2, contentsVal)

		path = v.mayWrite(path)
		if err := os.WriteFile(path, []byte(contents), mode); err != nil {
			return v.newFailureResult("Cannot write file: " + err.Error())
		}
		// os.WriteFile does not chmod an existing file — enforce requested mode.
		if err := os.Chmod(path, mode); err != nil {
			return v.newFailureResult("Cannot chmod file: " + err.Error())
		}
		return v.newSuccessResult(pathVal)
	})

	// appendToFile:contents: - Append string contents to a file
	// Creates the file if it doesn't exist
	fileClass.AddClassMethod2(vm.Selectors, "appendToFile:contents:", func(v *VM, recv Value, pathVal, contentsVal Value) Value {
		path := v.stringArg("appendToFile:contents:", 1, pathVal)

		contents := v.stringArg("appendToFile:contents:", 2, contentsVal)

		f, err := os.OpenFile(v.mayWrite(path), os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0644)
		if err != nil {
			return v.newFailureResult("Cannot open file: " + err.Error())
		}
		defer f.Close()

		_, err = f.WriteString(contents)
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
	fileClass.AddClassMethod1(vm.Selectors, "exists:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("exists:", 1, pathVal))

		_, err := os.Stat(path)
		if err == nil {
			return True
		}
		return False
	})

	// isDirectory: path - Check if path is a directory
	fileClass.AddClassMethod1(vm.Selectors, "isDirectory:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("isDirectory:", 1, pathVal))

		info, err := os.Stat(path)
		if err != nil {
			return False
		}
		if info.IsDir() {
			return True
		}
		return False
	})

	// isFile: path - Check if path is a regular file
	fileClass.AddClassMethod1(vm.Selectors, "isFile:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("isFile:", 1, pathVal))

		info, err := os.Stat(path)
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
	fileClass.AddClassMethod1(vm.Selectors, "listDirectory:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("listDirectory:", 1, pathVal))

		entries, err := os.ReadDir(path)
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
	fileClass.AddClassMethod1(vm.Selectors, "createDirectory:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayWrite(v.stringArg("createDirectory:", 1, pathVal))

		err := os.MkdirAll(path, 0755)
		if err != nil {
			return v.newFailureResult("Cannot create directory: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// ---------------------------------------------------------------------------
	// File manipulation
	// ---------------------------------------------------------------------------

	// delete: path - Delete a file or empty directory
	fileClass.AddClassMethod1(vm.Selectors, "delete:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayReplace(v.stringArg("delete:", 1, pathVal))

		err := os.Remove(path)
		if err != nil {
			return v.newFailureResult("Cannot delete: " + err.Error())
		}

		return v.newSuccessResult(pathVal)
	})

	// rename:to: - Rename/move a file or directory
	fileClass.AddClassMethod2(vm.Selectors, "rename:to:", func(v *VM, recv Value, oldPathVal, newPathVal Value) Value {
		oldPath := v.stringArg("rename:to:", 1, oldPathVal)
		newPath := v.stringArg("rename:to:", 2, newPathVal)

		err := os.Rename(v.mayReplace(oldPath), v.mayReplace(newPath))
		if err != nil {
			return v.newFailureResult("Cannot rename: " + err.Error())
		}

		return v.newSuccessResult(newPathVal)
	})

	// copy:to: - Copy a file
	fileClass.AddClassMethod2(vm.Selectors, "copy:to:", func(v *VM, recv Value, srcVal, dstVal Value) Value {
		src := v.stringArg("copy:to:", 1, srcVal)
		dst := v.stringArg("copy:to:", 2, dstVal)

		src, dst = v.mayRead(src), v.mayWrite(dst)
		content, err := os.ReadFile(src)
		if err != nil {
			return v.newFailureResult("Cannot read source: " + err.Error())
		}

		err = os.WriteFile(dst, content, 0644)
		if err != nil {
			return v.newFailureResult("Cannot write destination: " + err.Error())
		}

		return v.newSuccessResult(dstVal)
	})

	// ---------------------------------------------------------------------------
	// Path manipulation
	// ---------------------------------------------------------------------------

	// basename: path - Get the last element of a path
	fileClass.AddClassMethod1(vm.Selectors, "basename:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.stringArg("basename:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Base(path))
	})

	// dirname: path - Get the directory portion of a path
	fileClass.AddClassMethod1(vm.Selectors, "dirname:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.stringArg("dirname:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Dir(path))
	})

	// extension: path - Get the file extension (including dot)
	fileClass.AddClassMethod1(vm.Selectors, "extension:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.stringArg("extension:", 1, pathVal)
		return v.registry.NewStringValue(filepath.Ext(path))
	})

	// join:with: - Join path components
	fileClass.AddClassMethod2(vm.Selectors, "join:with:", func(v *VM, recv Value, path1Val, path2Val Value) Value {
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
	fileClass.AddClassMethod1(vm.Selectors, "size:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("size:", 1, pathVal))
		info, err := os.Stat(path)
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
	fileClass.AddClassMethod2(vm.Selectors, "readFrom:offset:", func(v *VM, recv Value, pathVal, offsetVal Value) Value {
		path := v.mayRead(v.stringArg("readFrom:offset:", 1, pathVal))
		offset := v.intArg("readFrom:offset:", 2, offsetVal)
		if offset < 0 {
			return v.SignalPrimitiveError("readFrom:offset:", "the offset must not be negative")
		}
		f, err := os.Open(path)
		if err != nil {
			return v.newFailureResult("Cannot open file: " + err.Error())
		}
		defer f.Close()
		if _, err := f.Seek(offset, io.SeekStart); err != nil {
			return v.newFailureResult("Cannot seek file: " + err.Error())
		}
		buf, err := io.ReadAll(f)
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
	fileClass.AddClassMethod1(vm.Selectors, "modificationTime:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.mayRead(v.stringArg("modificationTime:", 1, pathVal))
		info, err := os.Stat(path)
		if err != nil {
			return v.newFailureResult("Cannot stat file: " + err.Error())
		}
		return v.newSuccessResult(FromSmallInt(info.ModTime().UnixMilli()))
	})

	// ---------------------------------------------------------------------------
	// Recursive deletion
	// ---------------------------------------------------------------------------

	// deleteAll: path - Recursively delete a file or directory
	fileClass.AddClassMethod1(vm.Selectors, "deleteAll:", func(v *VM, recv Value, pathVal Value) Value {
		path := v.stringArg("deleteAll:", 1, pathVal)
		if path == "" { // which os.RemoveAll takes for a success
			return v.newFailureResult("Cannot delete: the path is empty")
		}
		err := os.RemoveAll(v.mayReplace(path))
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
	fileClass.AddClassMethod2(vm.Selectors, "glob:in:", func(v *VM, recv Value, patternVal, dirVal Value) Value {
		pattern := v.stringArg("glob:in:", 1, patternVal)
		dir := v.stringArg("glob:in:", 2, dirVal)
		full := filepath.Join(dir, pattern)
		v.mayRead(fixedPart(full))
		matches, err := filepath.Glob(full)
		if err != nil {
			return v.newFailureResult("Invalid glob pattern: " + err.Error())
		}
		matches = v.visibleFiles(matches)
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
