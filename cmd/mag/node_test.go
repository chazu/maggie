package main

import (
	"bufio"
	"fmt"
	"io"
	"math/rand/v2"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"syscall"
	"testing"
	"time"

	"github.com/chazu/maggie/vm"
)

// The tests of docs/distribution.md, between processes of their own. Each
// process is this test binary, which TestMain turns into mag.
func TestMain(m *testing.M) {
	if os.Getenv("TEST_AS_MAG") != "" || os.Args[0] == vm.IsolatedWorkerName {
		main()
	}
	os.Exit(m.Run())
}

// testNode is a project folder with a key.
type testNode struct {
	t   *testing.T
	dir string
	id  vm.NodeID
}

func newTestNode(t *testing.T) *testNode {
	dir := t.TempDir()
	key, err := vm.LoadOrCreateNodeKey(filepath.Join(dir, ".maggie"))
	if err != nil {
		t.Fatal(err)
	}
	n := &testNode{t, dir, (&vm.NodeConfig{Key: key}).ID()}
	n.write("maggie.toml", "[project]\nname = \"test\"\n")
	return n
}

func (n *testNode) write(name, text string) {
	n.t.Helper()
	if err := os.WriteFile(filepath.Join(n.dir, name), []byte(text), 0o600); err != nil {
		n.t.Fatal(err)
	}
}

func (n *testNode) trust(other *testNode, may string) {
	data, _ := os.ReadFile(filepath.Join(n.dir, "maggie.toml"))
	n.write("maggie.toml", fmt.Sprintf("%s\n[[trust]]\nid = \"%s\"\nmay = [%s]\n", data, other.id, may))
}

type testProcess struct {
	t      *testing.T
	cmd    *exec.Cmd
	out    *bufio.Reader
	errors *strings.Builder
	kill   *time.Timer
}

func (n *testNode) start(args ...string) *testProcess {
	n.t.Helper()
	p := &testProcess{t: n.t, cmd: exec.Command(os.Args[0], append([]string{"--allow-net"}, args...)...), errors: &strings.Builder{}}
	p.cmd.Dir = n.dir
	p.cmd.Env = append(os.Environ(), "TEST_AS_MAG=1")
	p.cmd.Stderr = p.errors
	out, err := p.cmd.StdoutPipe()
	if err != nil {
		n.t.Fatal(err)
	}
	p.out = bufio.NewReader(out)
	if err := p.cmd.Start(); err != nil {
		n.t.Fatal(err)
	}
	p.kill = time.AfterFunc(time.Minute, func() { _ = p.cmd.Process.Kill() })
	n.t.Cleanup(func() {
		p.kill.Stop()
		_ = p.cmd.Process.Kill()
		_ = p.cmd.Wait()
	})
	return p
}

// startProgram runs a program that prints its address first.
func (n *testNode) startProgram(source string) (*testProcess, string) {
	n.t.Helper()
	n.write("serve.mag", source)
	p := n.start("serve.mag")
	return p, p.line()
}

// serve runs `mag node`.
func (n *testNode) serve() (*testProcess, string) {
	n.t.Helper()
	p := n.start("node", "localhost:0")
	fields := strings.Fields(p.line())
	return p, fields[len(fields)-1]
}

func (p *testProcess) line() string {
	p.t.Helper()
	line, err := p.out.ReadString('\n')
	if err != nil {
		_ = p.cmd.Wait()
		p.t.Fatalf("no output: %v\n%s", err, p.errors)
	}
	return strings.TrimSpace(line)
}

func (p *testProcess) rest() string {
	out, _ := io.ReadAll(p.out)
	_ = p.cmd.Wait()
	return string(out)
}

// check runs definitions and then statements, in lines. Those with ==> say
// what the expression answers. NODE is where the other node listens.
func (n *testNode) check(address, definitions, statements string) {
	n.t.Helper()
	program := &strings.Builder{}
	program.WriteString(definitions)
	fmt.Fprintf(program, "\nnode := (Node connect: '%s') onSuccess: [:n | n] onFailure: [:reason | nil].\n", address)
	var lines, wants []string
	for line := range strings.Lines(statements) {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		expression, want, ok := strings.Cut(line, " ==> ")
		if !ok {
			fmt.Fprintln(program, line)
			continue
		}
		lines, wants = append(lines, expression), append(wants, want)
		fmt.Fprintf(program, "([(%s) printString] on: Error do: [:e | e return: e class name, ': ', e messageText asString]) println.\n", expression)
	}
	n.write("check.mag", program.String())
	p := n.start("check.mag")
	got := strings.Split(strings.TrimSuffix(p.rest(), "\n"), "\n")
	for i, want := range wants {
		if i >= len(got) {
			n.t.Errorf("stopped before %s\n%s", lines[i], withoutWarnings(p.errors.String()))
			return
		}
		if got[i] != want {
			n.t.Errorf("%s\nanswers  %s\nbut want %s", lines[i], got[i], want)
		}
	}
	if s := withoutWarnings(p.errors.String()); s != "" {
		n.t.Errorf("client: %s", s)
	}
}

func withoutWarnings(text string) string {
	var b strings.Builder
	for line := range strings.Lines(text) {
		if !strings.Contains(line, ": warning: ") {
			b.WriteString(line)
		}
	}
	return b.String()
}

func pair(t *testing.T, may string) (client, server *testNode) {
	t.Parallel()
	client, server = newTestNode(t), newTestNode(t)
	client.trust(server, "")
	server.trust(client, may)
	return client, server
}

func TestNodeConnections(t *testing.T) {
	client, server := pair(t, "")
	stranger := newTestNode(t)
	_, address := server.serve()

	client.check(address, "", `
		node class ==> Node
		node id = '`+server.id.String()+`' ==> true
		Node id value = '`+client.id.String()+`' ==> true
		node isConnected ==> true
		Node all size ==> 1
		node close isConnected ==> false
		Node all size ==> 0
		([1] forkOn: node) await ==> RemoteError: the connection to the node at `+address+` is closed
		(Node connect: 'localhost:1') isFailure ==> true
		Node new ==> PrimitiveError: new: a Node cannot be created this way
	`)
	stranger.check(address, "", `
		(Node connect: '`+address+`') error ==> 'the node at `+address+` refused: it does not trust this node, whose id is `+stranger.id.String()+`'
	`)
	// Trust has to be mutual.
	server.trust(stranger, "")
	_, address = server.serve()
	stranger.check(address, "", `
		(Node connect: '`+address+`') error ==> 'the node at `+address+` is not one that this node trusts; its id is `+server.id.String()+`'
	`)
}

func TestNodeCommandPrintsID(t *testing.T) {
	n := newTestNode(t)
	if got := n.start("node").line(); got != n.id.String() {
		t.Errorf("mag node printed %s, but want %s", got, n.id)
	}
	n.write("maggie.toml", "[project]\nname = \"test\"\n[[trust]]\nname = \"x\"\nid = \"1234\"\n")
	p := n.start("node")
	p.rest()
	if want := "maggie.toml, [[trust]] x: a node's id is 64 hexadecimal digits"; !strings.Contains(p.errors.String(), want) {
		t.Errorf("printed %s", p.errors)
	}
}

// waitForLoss is a program that says when everything that waits for the other
// node has found out that it is gone.
const waitForLoss = `
Watcher subclass: Object
  classMethod: startAt: address [ | node out channel waits |
      node := (Node connect: address) value.
      channel := [([Channel new] forkOn: node) await].
      out := Channel new: 10.
      waits := {
          [([Process sleep: 100000] forkOn: node) await].
          [([Process sleep: 100000] spawnOn: node) wait].
          [channel value receive].
          [channel value send: 1].
          [Channel select: {channel value onReceive: [:v | v]}]}.
      waits do: [:each | [[each value] on: RemoteError do: [:e | out send: #lost]] fork].
      [ | p |
          p := [Process sleep: 100000] spawnOn: node.
          Process current monitor: p.
          out send: (Process receive payload at: 3)] fork.
      [[node isConnected] whileTrue: [Process sleep: 5]. out send: #gone] fork.
      Process sleep: 200.
      'ready' println.
      7 timesRepeat: [out receive println] ]

`

func TestNodeKilled(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	peer, address := server.serve()
	client.write("watch.mag", waitForLoss+"Watcher startAt: '"+address+"'.\n")
	watcher := client.start("watch.mag")
	if got := watcher.line(); got != "ready" {
		t.Fatal(got)
	}
	start := time.Now()
	if err := peer.cmd.Process.Kill(); err != nil {
		t.Fatal(err)
	}
	checkLoss(t, watcher)
	if d := time.Since(start); d > 5*time.Second {
		t.Errorf("it took %v to notice", d)
	}
}

func TestNodeSilent(t *testing.T) {
	if testing.Short() {
		t.Skip("takes 15 seconds")
	}
	client, server := pair(t, `"spawn"`)
	peer, address := server.serve()
	client.write("watch.mag", waitForLoss+"Watcher startAt: '"+address+"'.\n")
	watcher := client.start("watch.mag")
	if got := watcher.line(); got != "ready" {
		t.Fatal(got)
	}
	if err := peer.cmd.Process.Signal(syscall.SIGSTOP); err != nil {
		t.Fatal(err)
	}
	start := time.Now()
	checkLoss(t, watcher)
	if d := time.Since(start); d < 5*time.Second || d > 25*time.Second {
		t.Errorf("it took %v to notice", d)
	}
}

func checkLoss(t *testing.T, watcher *testProcess) {
	t.Helper()
	got := strings.Fields(watcher.rest())
	count := map[string]int{}
	for _, word := range got {
		count[word]++
	}
	if count["lost"] != 5 || count["noconnection"] != 1 || count["gone"] != 1 {
		t.Errorf("printed %v\n%s", got, watcher.errors)
	}
}

// serverProgram registers processes for the tests of messages.
const serverProgram = `
Pair subclass: Object
  instanceVars: left right
  classMethod: left: a right: b [ ^self new setLeft: a right: b ]
  method: setLeft: a right: b [ left := a. right := b ]
  method: left [ ^left ]
  method: right [ ^right ]

Other subclass: Object
  instanceVars: a b

Server subclass: Object
  classMethod: echo [ [| m | m := Process receive. m isRequest ifTrue: [m reply: m payload]] repeat ]
  classMethod: collect [ | list m |
      list := OrderedCollection new.
      [m := Process receive.
       m isRequest ifTrue: [m reply: list. list := OrderedCollection new] ifFalse: [list add: m payload]] repeat ]
  classMethod: answer [ | m |
      [m := Process receive.
       m selector == #describe: ifTrue: [m reply: m payload class name, ' ', m payload printString].
       m selector == #back: ifTrue: [m sender send: #hello: with: m payload].
       m selector == #ignore: ifTrue: [^nil].
       m selector == #fail: ifTrue: [Error signal: 'oh dear'].
       m selector == #mutex: ifTrue: [m reply: Mutex new].
       m selector == #twice: ifTrue: [m reply: 1. m reply: 2].
       m selector == #put: ifTrue: [m payload send: 'put'. m reply: true]] repeat ]
  classMethod: keep: name running: aBlock [
      [[| p | p := aBlock fork. p registerAs: name. [p wait] on: Error do: [:e | nil]] repeat] fork ]
  classMethod: start [
      self keep: 'echo' running: [self echo].
      self keep: 'collect' running: [self collect].
      self keep: 'answer' running: [self answer].
      ([Process sleep: 100000] fork) registerAs: 'stuck'.
      Process sleep: 50.
      (Node listen: 'localhost:0') value println.
      Process sleep: 100000 ]

Server start.
`

const pairClass = `
Pair subclass: Object
  instanceVars: left right
  classMethod: left: a right: b [ ^self new setLeft: a right: b ]
  method: setLeft: a right: b [ left := a. right := b ]
  method: left [ ^left ]
  method: right [ ^right ]
  method: = other [ ^other class == self class and: [left = other left and: [right = other right]] ]
  method: hash [ ^left hash bitXor: right hash ]

Other subclass: Object
  instanceVars: a b c

Only subclass: Object

Echo subclass: Object
  classVars: Process
  classMethod: use: aProcess [ Process := aProcess ]
  classMethod: of: value [ ^(Process asyncSend: #echo: with: value) await ]
  classMethod: keeps: value [ | copy | copy := self of: value. ^copy = value and: [copy class == value class] ]

`

func TestNodeValues(t *testing.T) {
	client, server := pair(t, `"message"`)
	_, address := server.startProgram(serverProgram)
	client.check(address, pairClass, `
		Echo use: (node processNamed: 'echo').
		#(nil true false 0 -1 140737488355327 -140737488355328 $a #sym #at:put: 'str' '' 1.5 -0.0 #(1 #(2)) #()) allSatisfy: [:each | Echo keeps: each] ==> true
		{100 factorial. 100 factorial negated. 1/3. 1.0e100. Float infinity. 'äöü€😀'. $😀} allSatisfy: [:each | Echo keeps: each] ==> true
		(Echo of: Float nan) isNaN ==> true
		Echo of: #[0 1 255] ==> #[0 1 255]
		Echo of: (OrderedCollection withAll: #(1 2 3)) ==> an OrderedCollection(1 2 3)
		(Echo of: (Set withAll: #(1 2 3))) includes: 3 ==> true
		(Echo of: (Dictionary new at: 'a' put: 1; at: #b put: 2; yourself)) at: 'a' ==> 1
		((Echo of: (Bag withAll: 'hello')) occurrencesOf: $l) ==> 2
		Echo of: (1 to: 5) ==> (1 to: 5)
		(Echo of: (SortedCollection sortBlock: [:a :b | a > b])) size ==> RemoteError: a Block (in sortBlock of a SortedCollection) cannot be sent in a message: use forkOn: or spawnOn: to run one on another node
		Echo of: 3 -> 4 ==> 3->4
		time := DateTime now.
		(Echo of: time) = time ==> true
		Echo of: 3 @ 4 ==> 3@4
		(Echo of: (Pair left: 1 right: 'x')) left ==> 1
		Echo keeps: (Pair left: (Pair left: 1 right: 2) right: #(3)) ==> true
		Echo of: String ==> String
		Echo of: String class ==> String class
		(Echo of: Pair) == Pair ==> true
		(Echo of: (Success with: 3)) value ==> 3
		(Echo of: (Failure with: 'no')) error ==> 'no'
		(Echo of: ([1 / 0] on: ZeroDivide do: [:e | e])) messageText ==> 'division by zero'

		s := 'shared' , ''.
		a := Echo of: {s. s}.
		a first == a last ==> true
		loop := Array new: 2.
		loop at: 1 put: loop.
		a := Echo of: loop.
		(a at: 1) == a ==> true
		p := Pair left: 1 right: nil.
		p setLeft: p right: (OrderedCollection with: p).
		a := Echo of: p.
		a left == a and: [a right first == a] ==> true
		d := Dictionary new.
		d at: 1 put: (Pair left: d right: 1).
		a := Echo of: d.
		(a at: 1) left == a ==> true
		k := Pair left: 1 right: 2.
		d := Dictionary new at: k put: 'found'; yourself.
		(Echo of: d) at: (Pair left: 1 right: 2) ==> 'found'
		c := (Pair left: 1 right: 2) copy.
		(Echo of: c) right ==> 2
		deep := nil.
		9000 timesRepeat: [deep := {deep}].
		(Echo of: deep) size ==> 1
		2000 timesRepeat: [deep := {deep}].
		Echo of: deep ==> RemoteError: something nested more than 10000 deep cannot be sent to another node
		big := String new: 3000000 withAll: $x.
		(Echo of: big) size ==> 3000000

		Echo of: Mutex new ==> RemoteError: a Mutex cannot be sent to another node
		Echo of: (Pair left: Semaphore new right: 1) ==> RemoteError: a Semaphore (in left of a Pair) cannot be sent to another node
		Echo of: [1] ==> RemoteError: a Block cannot be sent in a message: use forkOn: or spawnOn: to run one on another node
		Echo of: node ==> RemoteError: a Node cannot be sent to another node
		Echo of: Only new ==> RemoteError: the class Only does not exist on the node that got it
		Echo of: Other new ==> RemoteError: Other has the instance variables (a b c) on one node and (a b) on the other

		ch := Channel new.
		(Echo of: ch) == ch ==> true
		(Echo of: Process current) == Process current ==> true
	`)
}

func TestNodeMessages(t *testing.T) {
	client, server := pair(t, `"message"`)
	peer, address := server.startProgram(serverProgram)
	client.check(address, "", `
		answer := node processNamed: 'answer'.
		collect := node processNamed: 'collect'.
		answer ==> a RemoteProcess (answer on `+address+`)
		(answer asyncSend: #describe: with: 3 / 4) await ==> 'Fraction (3/4)'
		answer isAlive ==> true
		(node processNamed: 'nobody') isAlive ==> false

		1 to: 4000 do: [:i | collect send: i].
		list := (collect asyncSend: #all with: nil) await.
		list size ==> 4000
		list = (1 to: 4000) asOrderedCollection ==> true
		((node processNamed: 'stuck') asyncSend: #x with: 1) await: 50 ifTimeout: ['timeout'] ==> 'timeout'
		5000 timesRepeat: [last := (node processNamed: 'stuck') asyncSend: #x with: 1].
		last await ==> RemoteError: the mailbox of the process is full

		answer send: #back: with: 'you'.
		m := Process receive.
		m selector ==> #hello:
		m payload ==> 'you'
		m sender class ==> RemoteProcess
		m sender isAlive ==> true

		ch := Channel new: 1.
		(answer asyncSend: #put: with: ch) await ==> true
		ch receive ==> 'put'

		(answer asyncSend: #ignore: with: 1) await ==> RemoteError: the process ended without a reply
		Process sleep: 100.
		(answer asyncSend: #fail: with: 1) await ==> RemoteError: the process ended without a reply
		Process sleep: 100.
		(answer asyncSend: #mutex: with: 1) await ==> RemoteError: a Mutex cannot be sent to another node
		(answer asyncSend: #twice: with: 1) await ==> 1
		Process sleep: 100.
		((node processNamed: 'nobody') asyncSend: #x with: 1) await ==> RemoteError: no process is registered as nobody on the other node
		answer asyncSend: #x with: Mutex new ==> RemoteError: a Mutex cannot be sent to another node
		answer send: Mutex new ==> RemoteError: a Mutex cannot be sent to another node
		answer terminate ==> RemoteError: a process that is only known by its name cannot be terminated from another node

		r := Process current monitor: (node processNamed: 'nobody').
		m := Process receive.
		m selector ==> #processDown:
		(m payload at: 1) = r ==> true
		m payload at: 3 ==> #noprocess
		r := Process current monitor: answer.
		answer send: #ignore: with: 1.
		(Process receive payload at: 3) ==> #normal
		Process sleep: 100.
		r := Process current monitor: answer.
		answer send: #fail: with: 1.
		(Process receive payload at: 3) ==> 'error: Error: oh dear'
		Process sleep: 100.
		r := Process current monitor: answer.
		Process current demonitor: r ==> true
		answer send: #ignore: with: 1.
		(Process receive: 100) ==> nil

		([1] forkOn: node) await ==> RemoteError: the node does not let this one, whose id is `+client.id.String()+`, run code there
		[1] spawnOn: node ==> RemoteError: the node does not let this one, whose id is `+client.id.String()+`, run code there
		node close.
		answer send: 1 ==> false
		answer isAlive ==> false
		(answer asyncSend: #x with: 1) await ==> RemoteError: the connection to the node at `+address+` is closed
	`)
	_ = peer.cmd.Process.Kill()
	peer.rest()
	if s := withoutWarnings(peer.errors.String()); s != "" {
		t.Errorf("server: %s", s)
	}
}

func TestNodeMessagesNeedPermission(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	_, address := server.startProgram(serverProgram)
	denied := "RemoteError: the node does not let this one, whose id is " + client.id.String() + ", send messages to processes there"
	client.check(address, "", `
		p := node processNamed: 'echo'.
		(p asyncSend: #x with: 1) await ==> `+denied+`
		p wait ==> `+denied+`
		([p isNil] forkOn: node) await ==> `+denied+`
		([Process named: 'echo'] forkOn: node) await ==> RestrictedGlobal: the registry of processes is not for a restricted process
	`)
}

const codeClasses = `
Shape subclass: Object
  instanceVars: name
  classVars: Made
  classMethod: made [ ^Made ifNil: [0] ]
  classMethod: named: aString [ Made := self made + 1. ^self new setName: aString ]
  method: setName: aString [ name := aString ]
  method: describe [ ^name, ' of area ', self area printString ]
  method: area [ ^self subclassResponsibility ]
  method: describeOn: node [ ^[self describe] forkOn: node ]
  method: failOn: node [ ^[self foo] forkOn: node ]

Square subclass: Shape
  instanceVars: side
  classMethod: side: n [ ^(self named: 'square') setSide: n ]
  method: setSide: n [ side := n ]
  method: area [ ^side * side ]
  method: describe [ ^'a ', super describe ]
  method: superOn: node [ ^[super describe] forkOn: node ]
  method: twice [ ^Square side: side * 2 ]
  method: growOn: node [ ^[side := side + 1. self] forkOn: node ]
  method: earlyOn: node [ ^[side > 0 ifTrue: [^#early]. #late] forkOn: node ]

Even subclass: Object
  classMethod: test: n [ ^n = 0 or: [Odd test: n - 1] ]

Odd subclass: Object
  classMethod: test: n [ ^n = 0 ifTrue: [false] ifFalse: [Even test: n - 1] ]

Boom subclass: Error
  instanceVars: code
  method: code [ ^code ]
  method: code: n [ code := n ]

Locked subclass: Object
  classVars: Lock
  classMethod: setUp [ Lock := Mutex new ]
  classMethod: run [ ^Lock critical: [1] ]

Holder subclass: Object
  classVars: Table
  classMethod: at: k put: v [ (Table ifNil: [Table := Dictionary new]) at: k put: v ]
  classMethod: at: k [ ^Table at: k ]

`

func TestNodeCode(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	peer, address := server.serve()
	client.check(address, codeClasses, `
		([3 + 4] forkOn: node) await ==> 7
		([:x | x * 2] forkOn: node with: 21) await ==> 42
		([:x | x] forkOn: node with: nil) await ==> nil
		[:x | x] forkOn: node ==> WrongArgumentCount: this block expects 1 argument, but was called with 0
		[1] forkOn: 3 ==> TypeError: forkOn: argument 1 must be a Node, got SmallInteger
		square := Square side: 3.
		(square describeOn: node) await ==> 'a square of area 9'
		(square superOn: node) await ==> 'square of area 9'
		(square growOn: node) await area ==> 16
		square area ==> 9
		(square earlyOn: node) await ==> #early
		([(Square side: 5) twice] forkOn: node) await area ==> 100
		([(Square side: 5) twice] forkOn: node) await class == Square ==> true
		Shape made ==> 1
		([Shape made] forkOn: node) await ==> 5
		([Even test: 101] forkOn: node) await ==> false
		([Even test: 5000] forkOn: node) await ==> true

		a := 1. b := {a. 'x'}.
		([b first: 1] forkOn: node) await ==> #(1)
		n := 10.
		fact := nil.
		fact := [:k | k = 0 ifTrue: [1] ifFalse: [k * (fact value: k - 1)]].
		([:f | f value: 20] forkOn: node with: [:k | (1 to: k) inject: 1 into: [:x :y | x * y]]) await ==> 2432902008176640000
		([n := n + 1. n] forkOn: node) await ==> 11
		n ==> 10
		([[n := n + 1] value. [n := n + 1] value. n] forkOn: node) await ==> 12
		([brandNew := 1. brandNew] forkOn: node) await ==> 1
		([| x y | x := 1. y := [:z | x := x + z]. y value: 5. y value: 6. x] forkOn: node) await ==> 12
		([| t | t := 0. #(1 2 3) do: [:e | e odd ifTrue: [t := t + (n * e)]]. t] forkOn: node) await ==> 40
		(([[:x | x + n] value: 1] forkOn: node) await) ==> 11

		([1 / 0] forkOn: node) await ==> ZeroDivide: division by zero
		([nil foo] forkOn: node) await ==> MessageNotUnderstood: nil does not understand #foo
		(square failOn: node) await ==> MessageNotUnderstood: a Square does not understand #foo
		([(Boom new) code: 7; signal: 'boom'] forkOn: node) await ==> Boom: boom
		[([(Boom new) code: 7; signal: 'boom'] forkOn: node) await] on: Boom do: [:e | e return: e code] ==> 7
		([Mutex new] forkOn: node) await ==> RemoteError: a Mutex cannot be sent to another node
		([[1] ] forkOn: node) await ==> RemoteError: a Block cannot be sent in a message: use forkOn: or spawnOn: to run one on another node
		([File] forkOn: node) await ==> RestrictedGlobal: access to restricted global 'File' (read) from a restricted process
		([Node] forkOn: node) await ==> RestrictedGlobal: access to restricted global 'Node' (read) from a restricted process
		([(Compiler evaluate: '[File] value') value] forkOn: node) await ==> RestrictedGlobal: access to restricted global 'File' (read) from a restricted process
		([[File] fork wait] forkOn: node) await ==> RestrictedGlobal: access to restricted global 'File' (read) from a restricted process
		([:c | c] forkOn: node with: File) await ==> RemoteError: code from another node may not use File here
		([node] forkOn: node) await ==> RemoteError: a Node cannot be sent to another node

		Locked setUp.
		([Locked run] forkOn: node) await ==> RemoteError: a Mutex (in the class variable Lock of Locked) cannot be sent to another node
		Holder at: #x put: square.
		([(Holder at: #x) area] forkOn: node) await ==> 9
		Holder at: #x put: 5.
		([(Holder at: #x) area] forkOn: node) await ==> 9

		w := [| sum | sum := 0. [| m | m := Process receive. m selector == #add: ifTrue: [sum := sum + m payload area]. m isRequest ifTrue: [m reply: (Square side: sum)]] repeat] spawnOn: node.
		w class ==> RemoteProcess
		w send: #add: with: square.
		w send: #add: with: (Square side: 1).
		(w asyncSend: #total with: nil) await area ==> 100
		w isAlive ==> true
		w wait: 20 ifTimeout: ['busy'] ==> 'busy'
		w terminate.
		w wait ==> nil
		w isAlive ==> false
		w send: 1 ==> true
		(w asyncSend: #total with: nil) await ==> RemoteError: the process has ended
		([5] spawnOn: node) wait ==> 5
		([Boom new code: 8; signal: 'again'] spawnOn: node) wait ==> Boom: again
		m := [Process receive. 1 / 0] spawnOn: node.
		r := Process current monitor: m.
		m send: 1.
		Process receive payload last: 2 ==> #('error: ZeroDivide: division by zero' nil)

		Even compileAndInstall: 'v ^1'.
		([Even new v] forkOn: node) await ==> 1
		Even compileAndInstall: 'v ^2'.
		([Even new v] forkOn: node) await ==> 2
		old := [[| m | m := Process receive. m reply: Even new v] repeat] spawnOn: node.
		(old asyncSend: #v with: nil) await ==> 2
	`)
	// The classes are not among the server's own.
	_ = peer.cmd.Process.Kill()
}

// TestNodeHostileHash: decoding a Dictionary runs the hash of its keys, in the
// sandbox, and no longer than the connection lasts.
func TestNodeHostileHash(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	peer, address := server.startProgram(`(Node listen: 'localhost:0') value println.
[Node all isEmpty] whileTrue: [Process sleep: 5].
[Node all isEmpty] whileFalse: [Process sleep: 5].
'gone' println.
Process sleep: 100000.
`)
	client.check(address, `
Key subclass: Object
  classVars: Local
  instanceVars: how
  classMethod: how: aSymbol [ Local := Channel new. ^self new setHow: aSymbol ]
  method: setHow: aSymbol [ how := aSymbol ]
  method: isHere [ ^Local class == Channel ]
  method: = other [ ^true ]
  method: hash [
      self isHere ifTrue: [^1].
      how == #file ifTrue: [^File hash].
      [true] whileTrue: [] ]
`, `
		d := Dictionary new at: (Key how: #file) put: 1; yourself.
		([d size] forkOn: node) await ==> RemoteError: access to restricted global 'File' (read) from a restricted process
		d := Dictionary new at: (Key how: #forever) put: 1; yourself.
		([d size] forkOn: node) await: 200 ifTimeout: ['still busy'] ==> 'still busy'
	`)
	if got := peer.line(); got != "gone" {
		t.Fatal(got)
	}
	time.Sleep(100 * time.Millisecond)
	before := peer.ticks()
	time.Sleep(500 * time.Millisecond)
	if used := peer.ticks() - before; used > 20 {
		t.Errorf("the server is still busy: it used %d ticks in half a second", used)
	}
}

// ticks answers how many hundredths of a second of processor time p has used, or
// 0 where the system does not tell.
func (p *testProcess) ticks() (sum int) {
	data, err := os.ReadFile(fmt.Sprintf("/proc/%d/stat", p.cmd.Process.Pid))
	if err != nil {
		return 0
	}
	fields := strings.Fields(string(data[strings.LastIndexByte(string(data), ')')+1:]))
	for _, field := range fields[11:13] {
		n, _ := strconv.Atoi(field)
		sum += n
	}
	return sum
}

// TestNodeVersions has two clients whose classes have the same name.
func TestNodeVersions(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	other := newTestNode(t)
	other.trust(server, "")
	server.trust(other, `"spawn"`)
	_, address := server.serve()
	first := "Thing subclass: Object\n  method: version [ ^1 ]\n"
	client.write("hold.mag", first+`node := (Node connect: '`+address+`') value.
w := [[| m | m := Process receive. m reply: Thing new version] repeat] spawnOn: node.
(w asyncSend: #v with: nil) await println.
Process sleep: 100000.
`)
	hold := client.start("hold.mag")
	if got := hold.line(); got != "1" {
		t.Fatalf("got %s", got)
	}
	other.check(address, "Thing subclass: Object\n  instanceVars: x\n  method: version [ ^2 ]\n", `
		([Thing new version] forkOn: node) await ==> 2
	`)
}

func TestNodeChannels(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	_, address := server.serve()
	client.check(address, codeClasses, `
		ch := ([Channel new: 2] forkOn: node) await.
		ch class ==> RemoteChannel
		ch capacity ==> 2
		ch trySend: 1 ==> true
		(ch send: 2) == ch ==> true
		ch trySend: 3 ==> false
		ch size ==> 2
		ch isEmpty ==> false
		ch receive ==> 1
		ch receive ==> 2
		ch tryReceive ==> nil
		ch tryReceiveIfEmpty: ['none'] ==> 'none'
		ch send: nil.
		ch tryReceiveIfEmpty: ['none'] ==> nil
		ch send: (Square side: 4).
		ch receive area ==> 16
		ch send: Mutex new ==> RemoteError: a Mutex cannot be sent to another node
		Channel select: {ch onReceive: [:v | v]} ifNone: ['nothing'] ==> 'nothing'
		ch send: 5.
		Channel select: {ch onReceive: [:v | v]} ifNone: ['nothing'] ==> 5
		here := Channel new: 1.
		here send: 'here'.
		Channel select: {ch onReceive: [:v | v]. here onReceive: [:v | v]} ==> 'here'
		ch send: 'there'.
		Channel select: {here onReceive: [:v | v]. ch onReceive: [:v | v]} ==> 'there'
		ch onSend: 1 do: [] ==> MessageNotUnderstood: a RemoteChannel does not understand #onSend:do:

		waiter := [ch receive] fork.
		Process sleep: 20.
		waiter terminate.
		ch send: 'kept'.
		ch receive ==> 'kept'

		ch close.
		ch isClosed ==> true
		ch receive ==> nil
		ch receiveIfClosed: ['closed'] ==> 'closed'
		ch send: 1 ==> PrimitiveError: Channel send: the channel is closed
		ch trySend: 1 ==> false

		jobs := Channel new.
		done := Channel new.
		4 timesRepeat: [[| j | [(j := jobs receive) isNil] whileFalse: [done send: j area]. done send: nil] forkOn: node].
		[1 to: 500 do: [:i | jobs send: (Square side: i)]. jobs close] fork.
		sum := 0. ends := 0.
		[ends < 4] whileTrue: [(v := done receive) isNil ifTrue: [ends := ends + 1] ifFalse: [sum := sum + v]].
		sum ==> 41791750

		a := Channel new. b := Channel new. quit := Channel new. sums := Channel new.
		p := [| s | s := 0. [(Channel select: {a onReceive: [:v | s := s + v. true]. b onReceive: [:v | s := s - v. true]. quit onReceive: [:v | false]})] whileTrue: []. s] forkOn: node.
		[1 to: 300 do: [:i | a send: i]. sums send: 1] fork.
		[1 to: 200 do: [:i | b send: i]. sums send: 1] fork.
		sums receive + sums receive ==> 2
		Process sleep: 50.
		quit send: 1.
		p await ==> 25050

		"What a select that ended left behind goes to somebody else."
		jobs := Channel new.
		w := [Channel select: {quit onReceive: [:v | v]. jobs onReceive: [:v | v]}] forkOn: node.
		Process sleep: 50.
		"Both cases can proceed: whichever loses must not lose its value."
		[quit send: 1] fork. [jobs send: 2] fork.
		first := w await.
		(Channel select: {quit onReceive: [:v | v]. jobs onReceive: [:v | v]}) + first ==> 3

		third := [:c | c receive * 2] forkOn: node with: a.
		a send: 21.
		third await ==> 42
	`)
}

// TestNodeProcessesEndWithConnection: what a client started does not outlive it.
func TestNodeProcessesEndWithConnection(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	_, address := server.startProgram(`(Node listen: 'localhost:0') value println.
[Node all isEmpty] whileTrue: [Process sleep: 5].
[Node all isEmpty] whileFalse: [Process sleep: 5].
Process sleep: 50.
`)
	client.check(address, "", `
		w := [[[Process receive] ensure: ['ended' println]] fork wait] spawnOn: node.
		w isAlive ==> true
		Process sleep: 50.
	`)
}

// TestNodeExamples runs the examples as their READMEs say.
func TestNodeExamples(t *testing.T) {
	folder := func(name, may string) *testNode {
		n := newTestNode(t)
		n.trust(n, may)
		files, _ := filepath.Glob("../../examples/" + name + "/*.mag")
		for _, file := range files {
			text, err := os.ReadFile(file)
			if err != nil {
				t.Fatal(err)
			}
			n.write(filepath.Base(file), string(text))
		}
		return n
	}
	run := func(n *testNode, want string, args ...string) {
		t.Helper()
		p := n.start(args...)
		if got := p.rest(); got != want {
			t.Errorf("%v printed %q, but want %q\n%s", args, got, want, p.errors)
		}
	}

	counter := folder("distributed-counter", `"message"`)
	server := counter.start("server.mag", "--", "localhost:0")
	address := strings.TrimPrefix(server.line(), "Counting at ")
	run(counter, "The total is 150\n", "client.mag", "--", address)
	run(counter, "The total is 300\n", "client.mag", "--", address)

	primes := folder("code-on-demand", `"spawn"`)
	_, first := primes.serve()
	_, second := primes.serve()
	run(primes, "9592 primes\n", "client.mag", "--", first, second)
}

// chaosProgram uses three nodes for as long as it is told, whatever happens to
// them. Every result is right, or a RemoteError.
const chaosProgram = `
Square subclass: Object
  instanceVars: side
  classMethod: side: n [ ^self new setSide: n ]
  method: setSide: n [ side := n ]
  method: area [ ^side * side ]

Pool subclass: Object
  instanceVars: addresses nodes lock
  method: setAddresses: list [ addresses := list. nodes := Dictionary new. lock := Mutex new ]
  method: any [ | address node |
      address := addresses at: (Random nextBetween: 1 and: addresses size).
      node := lock critical: [nodes at: address ifAbsent: [nil]].
      (node notNil and: [node isConnected]) ifTrue: [^node].
      ^(Node connect: address) onSuccess: [:new | lock critical: [nodes at: address put: new]. new] onFailure: [:e | RemoteError signal: e] ]
  method: close [ nodes values do: [:each | each close] ]

Chaos subclass: Object
  instanceVars: pool right lost wrong until
  method: setPool: aPool until: time [ pool := aPool. until := time. right := 0. lost := 0. wrong := 0 ]
  method: counts [ ^{right. lost. wrong} ]

  method: check: value is: wanted during: name [
      value = wanted ifTrue: [right := right + 1. ^self].
      wrong := wrong + 1.
      (name printString, ' answered ', value printString, ' but should have ', wanted printString) println ]

  method: compute [ | n shape |
      n := Random nextBetween: 1 and: 1000.
      shape := Square side: n.
      self check: (([shape area + (Square side: 1) area] forkOn: pool any) await: 30000 ifTimeout: ['nothing']) is: n * n + 1 during: #compute ]

  method: ask [ | worker total |
      worker := [| sum | sum := 0. [| m | m := Process receive. sum := sum + m payload. m isRequest ifTrue: [m reply: sum]] repeat] spawnOn: pool any.
      1 to: 50 do: [:i | worker send: i].
      total := (worker asyncSend: #last with: 0) await: 30000 ifTimeout: ['nothing'].
      worker terminate.
      self check: total is: 1275 during: #ask ]

  method: pipe [ | in out sum last feeder |
      in := Channel new: 3. out := Channel new.
      last := [| v | [(v := in receive) isNil] whileFalse: [out send: v + 1]. out close] forkOn: pool any.
      feeder := [1 to: 30 do: [:i | in send: i]. in close] fork.
      [[last await] on: RemoteError do: [:e | feeder terminate. out close]] fork.
      sum := 0.
      [| v | [(v := out receive) isNil] whileFalse: [sum := sum + v]] value.
      last await.
      self check: sum is: 495 during: #pipe ]

  method: watch [ | worker reason |
      worker := [Process sleep: 5. 'done'] spawnOn: pool any.
      Process current monitor: worker.
      reason := (Process receive: 30000) ifNil: ['nothing'] ifNotNil: [:m | m payload at: 3].
      reason == #noconnection ifTrue: [lost := lost + 1] ifFalse: [self check: reason is: #normal during: #watch] ]

  method: run [
      [DateTime now epochSeconds < until] whileTrue: [
          [self perform: (#(compute ask pipe watch) at: (Random nextBetween: 1 and: 4))]
              on: RemoteError do: [:e | lost := lost + 1. Process sleep: 5]] ]

  classMethod: for: seconds on: addresses [ | pool all totals |
      pool := Pool new setAddresses: addresses; yourself.
      all := (1 to: 8) collect: [:i | self new setPool: pool until: DateTime now epochSeconds + seconds; yourself].
      (all collect: [:each | [each run] fork]) do: [:each | each wait].
      totals := all inject: #(0 0 0) into: [:sum :each | sum with: each counts collect: [:a :b | a + b]].
      pool close.
      totals printString println ]

`

// TestNodeChaos kills nodes at random while they are used. CHAOS_SECONDS says
// for how long.
func TestNodeChaos(t *testing.T) {
	seconds := 3
	if s := os.Getenv("CHAOS_SECONDS"); s != "" {
		seconds, _ = strconv.Atoi(s)
	} else if testing.Short() {
		t.Skip("takes 3 seconds")
	}
	client, server := newTestNode(t), newTestNode(t)
	client.trust(server, "")
	server.trust(client, `"spawn"`)
	servers, addresses := make([]*testProcess, 3), make([]string, 3)
	for i := range servers {
		servers[i], addresses[i] = server.serve()
	}
	client.write("chaos.mag", chaosProgram+fmt.Sprintf("Chaos for: %d on: #('%s').\n", seconds, strings.Join(addresses, "' '")))
	p := client.start("chaos.mag")
	p.kill.Reset(time.Duration(seconds+60) * time.Second)
	result := make(chan string, 1)
	go func() { result <- p.rest() }()
	kills := 0
	for {
		select {
		case out := <-result:
			var right, lost, wrong int
			if _, err := fmt.Sscanf(out, "#(%d %d %d)", &right, &lost, &wrong); err != nil || wrong > 0 || right < 20*seconds || lost == 0 {
				t.Errorf("printed %s\n%s", out, withoutWarnings(p.errors.String()))
			}
			t.Logf("killed %d nodes: %s", kills, out)
			return
		case <-time.After(time.Duration(50+rand.IntN(400)) * time.Millisecond):
		}
		i := rand.IntN(len(servers))
		_ = servers[i].cmd.Process.Kill()
		_ = servers[i].cmd.Wait()
		kills++
		servers[i] = server.start("node", addresses[i])
		servers[i].kill.Reset(time.Duration(seconds+60) * time.Second)
		servers[i].line()
	}
}

// TestNodeSupervisor restarts a worker on a node that dies and comes back, as
// the guide shows.
func TestNodeSupervisor(t *testing.T) {
	client, server := pair(t, `"spawn"`)
	peer, address := server.serve()
	client.write("supervise.mag", `
beats := Channel new.
address := '`+address+`'.
supervisor := Supervisor new: #oneForOne children: {
    ChildSpec id: 'beater' start: [
        | node |
        Process sleep: 100.
        node := (Node connect: address) value.
        [([[beats send: 'beat'. Process sleep: 5] repeat] spawnOn: node) wait] ensure: [node close]]} maxRestarts: 100 maxSeconds: 10.
supervisor start.
3 timesRepeat: [beats receive].
'ready' println.
[(Node all isEmpty)] whileFalse: [beats tryReceive. Process sleep: 1].
'lost' println.
[beats tryReceive notNil] whileTrue.
beats receive println.
supervisor stop.
Node all size println.
`)
	p := client.start("supervise.mag")
	if got := p.line(); got != "ready" {
		t.Fatal(got)
	}
	_ = peer.cmd.Process.Kill()
	if got := p.line(); got != "lost" {
		t.Fatal(got)
	}
	server.start("node", address).line()
	if got := p.rest(); got != "beat\n0\n" {
		t.Errorf("printed %q\n%s", got, withoutWarnings(p.errors.String()))
	}
}
