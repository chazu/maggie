package manifest

import (
	"fmt"
	"path/filepath"
	"slices"
	"strings"
)

// Grant is what a project may use of one kind of thing: names, or "" for all.
type Grant []string

// UnmarshalTOML reads `true`, `false` or an array of names.
func (g *Grant) UnmarshalTOML(value any) error {
	switch value := value.(type) {
	case bool:
		if value {
			*g = Grant{""}
		}
		return nil
	case []any:
		for _, name := range value {
			name, ok := name.(string)
			if !ok || name == "" {
				break
			}
			*g = append(*g, name)
		}
		if len(*g) == len(value) {
			return nil
		}
	}
	return fmt.Errorf("a permission is true, false or an array of names, not %v", value)
}

// permissionKinds are the keys of [permissions].
var permissionKinds = []string{"read", "write", "net", "run", "env"}

func (m *Manifest) validatePermissions() error {
	for kind := range m.Permissions {
		if !slices.Contains(permissionKinds, kind) {
			return fmt.Errorf("[permissions] has no %q, only %s", kind, strings.Join(permissionKinds, ", "))
		}
	}
	return nil
}

// AbsoluteName answers a name in [permissions] with a path from the project's
// folder made absolute.
func (m *Manifest) AbsoluteName(kind, name string) string {
	isPath := kind == "read" || kind == "write" || kind == "run" && strings.Contains(name, "/")
	if name == "" || !isPath || filepath.IsAbs(name) {
		return name
	}
	return filepath.Join(m.Dir, name)
}
