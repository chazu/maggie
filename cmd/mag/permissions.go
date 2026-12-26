package main

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/chazu/maggie/manifest"
	"github.com/chazu/maggie/vm"
)

// Programs may use nothing outside themselves, unless --allow- flags or the
// [permissions] of the project's maggie.toml say so. The flags replace what is in
// maggie.toml, so whoever runs a program has the last word.

// flagPermissions are those of the flags, or nil if there were none.
var flagPermissions *vm.Permissions

// auditFile is where to record what the program does outside itself, if anywhere.
var auditFile string

// permissionFlags are those flags as they were given.
var permissionFlags []string

// projectPermissions are those of a binary made by `mag build --full`.
var projectPermissions map[string][]string

// takePermissionFlags reads the flags about permissions, wherever they are, and
// answers the other arguments.
func takePermissionFlags(args []string) ([]string, error) {
	var rest []string
	for _, arg := range args {
		flag, names, some := strings.Cut(arg, "=")
		if flag == "--audit" {
			if names == "" {
				return nil, errors.New("--audit needs the name of a file: --audit=FILE")
			}
			path, err := filepath.Abs(names)
			if err != nil {
				return nil, err
			}
			auditFile = path
			permissionFlags = append(permissionFlags, "--audit="+path)
			continue
		}
		kind, ok := strings.CutPrefix("-"+strings.TrimLeft(flag, "-"), "-allow-")
		if arg != "-A" && !ok || !strings.HasPrefix(arg, "-") {
			rest = append(rest, arg)
			continue
		}
		permissionFlags = append(permissionFlags, arg)
		if flagPermissions == nil {
			flagPermissions = &vm.Permissions{}
		}
		if arg == "-A" || kind == "all" && !some {
			for _, kind := range vm.PermissionKinds {
				flagPermissions.Allow(kind, "")
			}
			continue
		}
		if !slices.Contains(vm.PermissionKinds, kind) {
			return nil, fmt.Errorf("there is no flag %s, only --allow-all and --allow-%s", flag, strings.Join(vm.PermissionKinds, ", --allow-"))
		}
		if !some {
			flagPermissions.Allow(kind, "")
			continue
		}
		dir, err := os.Getwd()
		if err != nil {
			return nil, err
		}
		here := &manifest.Manifest{Dir: dir}
		for name := range strings.SplitSeq(names, ",") {
			if name == "" {
				return nil, fmt.Errorf("%s: a name is missing", arg)
			}
			flagPermissions.Allow(kind, here.AbsoluteName(kind, name))
		}
	}
	return rest, nil
}

// permissionsFor answers what a program may do that belongs to a project, or to
// none if that is nil.
func permissionsFor(m *manifest.Manifest) *vm.Permissions {
	if flagPermissions != nil {
		return flagPermissions
	}
	p := &vm.Permissions{}
	if m == nil {
		dir, _ := filepath.Abs(".")
		m = &manifest.Manifest{Dir: dir, Permissions: map[string]manifest.Grant{}}
		for kind, names := range projectPermissions {
			m.Permissions[kind] = names
		}
	}
	for kind, names := range m.Permissions {
		for _, name := range names {
			p.Allow(kind, m.AbsoluteName(kind, name))
		}
	}
	return p
}

// runProjectScript runs one of the [scripts] of a project, which are commands of
// a shell. Without a permission to run that, no project gets to do so.
func runProjectScript(name, script string, m *manifest.Manifest, verbose bool) error {
	if script == "" {
		return nil
	}
	if !permissionsFor(m).AllowsProgram("sh", "") {
		return fmt.Errorf("the project may not run its %s script, %q; --allow-run=sh would allow it, as would run = [\"sh\"] under [permissions] in maggie.toml", name, script)
	}
	return manifest.RunScript(name, script, m.Dir, verbose)
}

const permissionsUsage = `
Permissions:
  A program can use nothing outside itself, unless you allow it, with these flags
  or under [permissions] in maggie.toml. If you use any, only the flags count.
  --allow-read[=paths]    # Read files, and what is in directories
  --allow-write[=paths]   # Make, change and delete them
  --allow-net[=addresses] # Connect to hosts (api.example.com, *.example.com,
                          # localhost:80), and listen at ports (:8080)
  --allow-run[=programs]  # Run other programs, which can do whatever you can
  --allow-env[=names]     # Read environment variables
  -A, --allow-all         # All of that
  --audit=FILE            # Append a line of JSON to a file for each use of such
                          # things, and for each that was refused
`
