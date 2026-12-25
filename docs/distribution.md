# Distribution: design and milestones

What it is for: a program on several machines, written with the same processes,
messages, channels and supervisors as a program on one. How to use it is in
chapter 15 of the guide; this is how and why it works.

## What was wrong

The first version had each side dial the other. A reply, the result of a
remote block, the news that a process died and a request for missing code each
travelled on a connection of their own, back to an address the other side had
to know. So a client had to be a server too, and any of these could fail
without anyone finding out. Messages could overtake each other. Code that
arrived was installed among the receiver's own classes, by name. A block that
used `self` got nil.

## The design

**One connection, both ways** (`vm/node.go`). `Node connect:` opens one TLS
connection, and everything between the two nodes uses it, in either direction.
Only one of them has to listen. What a node sends arrives in the order it was
sent. When the connection is lost, everything that was waiting on it fails at
once, with an error that says so.

On the wire there are frames: four bytes of length, a kind, and contents. Some
are calls, which have a number, and get one reply that names it. One goroutine
writes, and sends all that has gathered since its last write in one go. Another
reads, and does what each frame asks for. It must never wait for anything, since
what it waited for could be behind it in the stream: whatever may take a while,
such as receiving from a channel, gets a goroutine of its own. A node that has
nothing to say sends a ping every five seconds, and one that is silent for 15 is
given up.

**Keys are identities** (`vm/node_identity.go`). A node has an Ed25519 key, and
its public half is its id. Both ends of the TLS connection prove theirs in the
handshake, so no message needs a signature of its own. `[[trust]]` in
`maggie.toml` says which ids may do what: `message` (send to processes registered
by name) and `spawn` (run code). Nobody else may connect.

**References are capabilities** (`vm/node_refs.go`). A channel or process sent to
another node arrives there as a reference to the original: a number that means
something on this connection only. A node can use what it has been sent and
nothing else, so there is nothing to guess. When it no longer needs a reference,
which its garbage collector tells, it says so. A reference cannot be passed on to
a third node, which may have no connection to the owner.

**Code travels with a block, and stays apart** (`vm/node_code.go`).
`[...] forkOn: node` sends the compiled block, what it captured, `self` if it uses
it, and the program's classes that it names. Each class goes in full when it is
first needed on a connection, and its methods again if they have changed. Its
class variables go along once, as they are then. On the other side the block runs
in the sandbox, and finds the classes that it was sent. They are never installed
among the node's own, so two clients with different versions of a class do not
disturb each other, and they are gone when the connection is. The bytecode is
checked before it runs.

**Messages carry data, not code** (`vm/node_wire.go`). An object sent to one of a
node's own processes must be of a class that the node's program has, with the same
instance variables. Otherwise sending a message would be a way around `spawn`.

**Failures are loud.** `Node connect:` and `Node listen:` answer a Result.
`Future>>await` and `spawnOn:` signal: a `RemoteError` if the node could not be
reached or refused, or the exception that ended the block over there. Only `send:`
promises nothing, as it does not to a process that has died.

What this leaves out, on purpose: discovery and membership, replication, global
names, references across three nodes, select cases that send to a remote channel,
delivery that survives a lost connection, and moving code except with a block.
`mag sync` is gone, and with it the hashes of all code. Deploy programs as you would
any other.

## Milestones

Each ended with its tests passing between separate `mag` processes, not only
inside one: see `cmd/mag/node_test.go`. All are done.

1. **Connections.** Identity, mutual TLS, trust, listening, frames, calls,
   keep-alive. *Done when* two processes connect, strangers are refused, and a
   killed peer is noticed at once, a silent one within 15 seconds.
2. **Values.** A new serializer for every kind of data, with references to
   channels, processes and classes. *Done when* every sendable kind survives a
   round trip, shared and cyclic structure included, and fuzzing finds no
   crash.
3. **Messages.** Names, sends, requests and replies, monitors. *Done when*
   order holds under load, every request ends in a reply or an error, and a
   monitor reports a death, a lost node and a name nobody has.
4. **Code.** `forkOn:` and `spawnOn:`. *Done when* a node with no program runs
   a client's classes, two versions of one class run side by side, the sandbox
   holds, and errors come back as themselves.
5. **Channels.** Send, receive, close and select across nodes. *Done when* a
   pipeline over two nodes loses nothing, and a lost node wakes everyone who was
   waiting.
6. **Proof.** Examples that run in the test suite, a guide, a benchmark, and a
   soak in which nodes are killed at random.

## Measurements

Two processes on one machine with 4 cores:

| | |
| --- | --- |
| connect, with the handshake and disconnecting | 1.8 ms |
| `[3 + 4] forkOn: node`, and `await` | 0.2 ms |
| a request and its reply | 0.17 ms |
| a value through a channel without capacity | 0.16 ms |
| one of many `send:` | 2 µs |

The soak of `TestNodeChaos` ran for 20 minutes: eight processes computed, asked,
watched and used channels on nodes of which 3765 were killed. Of their 1.6 million
operations, 1.52 million gave the right answer, 0.11 million an error that said the
node was lost, and none a wrong answer. Memory stayed at 40 MB, and at 33 MB in a
node that served a new client every two seconds meanwhile.
