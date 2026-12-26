package main

import (
	"encoding/binary"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"runtime"

	"github.com/chazu/maggie/vm"
)

// An executable that `mag build` makes is a copy of mag with a program after its end:
// an image, an attachment as JSON, the sizes of both and attachedMark.
type attachment struct {
	Entry       string              `json:"entry"`
	Namespace   string              `json:"namespace"`
	Permissions map[string][]string `json:"permissions"`
	Full        bool                `json:"full"` // it is mag as well: `mag build --full`
}

const (
	attachedMark = "\nmaggie-program\n"
	attachedTail = 16 + int64(len(attachedMark))
)

// openSelf opens the file that this process runs.
func openSelf() (*os.File, error) {
	if runtime.GOOS == "linux" {
		return os.Open("/proc/self/exe") // even if it has been replaced since
	}
	path, err := os.Executable()
	if err != nil {
		return nil, err
	}
	return os.Open(path)
}

// attached answers the program in f, if there is one, its image, and the size of what
// comes before them.
func attached(f *os.File) (program *attachment, image []byte, size int64, err error) {
	info, err := f.Stat()
	if err != nil {
		return nil, nil, 0, err
	}
	size = info.Size()
	tail := make([]byte, attachedTail)
	if size < attachedTail {
		return nil, nil, size, nil
	}
	if _, err := f.ReadAt(tail, size-attachedTail); err != nil {
		return nil, nil, 0, err
	}
	if string(tail[16:]) != attachedMark {
		return nil, nil, size, nil
	}
	imageSize, textSize := int64(binary.LittleEndian.Uint64(tail)), int64(binary.LittleEndian.Uint64(tail[8:]))
	start := size - attachedTail - textSize - imageSize
	if imageSize < 0 || textSize < 0 || start < 0 || imageSize > size || textSize > size {
		return nil, nil, 0, fmt.Errorf("the program in this executable is damaged")
	}
	data := make([]byte, imageSize+textSize)
	if _, err := f.ReadAt(data, start); err != nil {
		return nil, nil, 0, err
	}
	if err := json.Unmarshal(data[imageSize:], &program); err != nil || program == nil {
		return nil, nil, 0, fmt.Errorf("the program in this executable is damaged")
	}
	return program, data[:imageSize], start, nil
}

// attachProgram writes a copy of this executable with a program in it.
func attachProgram(output string, program attachment, image []byte) (err error) {
	self, err := openSelf()
	if err != nil {
		return err
	}
	defer self.Close()
	_, _, size, err := attached(self)
	if err != nil {
		return err
	}
	text, err := json.Marshal(program)
	if err != nil {
		return err
	}
	// The old executable may be running, so it is replaced and not written to.
	f, err := os.CreateTemp(filepath.Dir(output), ".mag-build-*")
	if err != nil {
		return err
	}
	defer func() {
		if err != nil {
			f.Close()
			os.Remove(f.Name())
		}
	}()
	if _, err = io.Copy(f, io.NewSectionReader(self, 0, size)); err != nil {
		return err
	}
	tail := binary.LittleEndian.AppendUint64(append(image[:len(image):len(image)], text...), uint64(len(image)))
	tail = binary.LittleEndian.AppendUint64(tail, uint64(len(text)))
	if _, err = f.Write(append(tail, attachedMark...)); err != nil {
		return err
	}
	if err = f.Chmod(0o755); err != nil {
		return err
	}
	if err = f.Close(); err != nil {
		return err
	}
	return os.Rename(f.Name(), output)
}

// takeAttached makes the program in this executable, if any, what it runs.
func takeAttached() (*attachment, error) {
	self, err := openSelf()
	if err != nil {
		return nil, nil // mag that nobody may read
	}
	defer self.Close()
	program, image, _, err := attached(self)
	if program != nil {
		embeddedImage = image
		projectNamespace = program.Namespace
		if program.Full {
			projectEntryPoint, projectPermissions = program.Entry, program.Permissions
		}
	}
	return program, err
}

// runAttached runs a program that is not mag as well. All arguments are for it.
func runAttached(program *attachment) int {
	vm.SetProgramArgs(os.Args[1:])
	vmInst, err := loadVM("", false)
	if err == nil {
		err = wireVM(vmInst, false)
	}
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}
	defer vmInst.Shutdown()
	may := &vm.Permissions{}
	for kind, names := range program.Permissions {
		for _, name := range names {
			may.Allow(kind, name)
		}
	}
	vmInst.SetPermissions(may)
	if program.Entry == "" {
		fmt.Fprintln(os.Stderr, "Error: this program has no entry point: maggie.toml needs entry in [source]")
		return 1
	}
	result, err := runMain(vmInst, program.Entry, false)
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}
	if result.IsSmallInt() {
		return entryExitCode(result.SmallInt())
	}
	return 0
}
