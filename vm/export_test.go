package vm

import "sync"

// NewTestNode answers a node without a connection, and a function that answers
// the frames that were sent to it, each as its kind and its contents.
func (vm *VM) NewTestNode() (n *Node, sent func() [][]byte) {
	n = &Node{vm: vm, address: "test", allowed: NodePermissions{Message: true, Spawn: true},
		wake: make(chan struct{}, 1), lost: make(chan struct{}),
		calls: map[uint64]*nodeCall{}, serving: map[uint64]func(){}, told: map[string]bool{}, reader: vm.createProcess()}
	n.room = sync.NewCond(&n.queueMu)
	n.references.init()
	n.space = newCodeSpace(n)
	return n, func() (frames [][]byte) {
		n.queueMu.Lock()
		defer n.queueMu.Unlock()
		for b := n.queue; len(b) > 0; {
			size := 4 + int(b[0])<<24 + int(b[1])<<16 + int(b[2])<<8 + int(b[3])
			frames = append(frames, append([]byte{}, b[4:size]...))
			b = b[size:]
		}
		n.queue = nil
		return frames
	}
}

// ReceiveTestFrame does what the frame asks for.
func (n *Node) ReceiveTestFrame(frame []byte) { n.receive(frame[0], frame[1:]) }

// EndTestNode ends what the frames started, and waits for that.
func (n *Node) EndTestNode() {
	n.space.mu.Lock()
	var running []*ProcessObject
	for p := range n.space.processes {
		running = append(running, p)
	}
	n.space.mu.Unlock()
	n.space.close()
	for _, p := range running {
		<-p.exited
	}
}

func (n *Node) TestValue() Value { return n.toValue() }
