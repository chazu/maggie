package main

import (
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"github.com/chazu/maggie/manifest"
	"github.com/chazu/maggie/vm"
)

// projectStateDir returns the .maggie directory for per-project state, such as
// the node's key: the one beside the nearest maggie.toml at or above the
// working directory, which also says whom to trust, or ./.maggie outside a
// project.
func projectStateDir() string {
	if dir, err := os.Getwd(); err == nil {
		for {
			if _, err := os.Stat(filepath.Join(dir, "maggie.toml")); err == nil {
				return filepath.Join(dir, ".maggie")
			}
			parent := filepath.Dir(dir)
			if parent == dir {
				break
			}
			dir = parent
		}
	}
	return ".maggie"
}

// nodeConfig reads this node's key and the [[trust]] entries of maggie.toml.
func nodeConfig() (*vm.NodeConfig, error) {
	config := &vm.NodeConfig{Trust: map[vm.NodeID]vm.NodePermissions{}}
	m, err := manifest.FindAndLoad(".")
	if err != nil {
		return nil, err
	}
	if m != nil {
		for _, node := range m.Trust {
			id, err := vm.ParseNodeID(node.ID)
			if err != nil {
				return nil, fmt.Errorf("maggie.toml, [[trust]] %s: %w", node.Name, err)
			}
			var may vm.NodePermissions
			for _, what := range node.May {
				switch what {
				case "message":
					may.Message = true
				case "spawn":
					may.Spawn = true
				default:
					return nil, fmt.Errorf("maggie.toml, [[trust]] %s: a node may \"message\" and \"spawn\", not %q", node.Name, what)
				}
			}
			config.Trust[id] = may
		}
	}
	config.Key, err = vm.LoadOrCreateNodeKey(projectStateDir())
	return config, err
}

// handleNodeCommand prints this node's id, or lets other nodes connect until it
// is interrupted.
func handleNodeCommand(vmInst *vm.VM, args []string) int {
	config, err := nodeConfig()
	switch {
	case err != nil:
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	case len(args) == 0:
		fmt.Println(config.ID())
		return 0
	case len(args) > 1:
		fmt.Fprintf(os.Stderr, "Usage: %s node [address]\n", progName())
		return 2
	}
	interrupted := make(chan os.Signal, 1)
	signal.Notify(interrupted, os.Interrupt, syscall.SIGTERM)
	address, err := vmInst.ListenForNodes(args[0])
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}
	fmt.Printf("Node %s listens at %s\n", config.ID(), address)
	<-interrupted
	return 0
}
