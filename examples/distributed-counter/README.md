# Distributed counter

A program that counts, and another that uses it. They exchange messages, not
code, so the server's `maggie.toml` lets the client `message`, but not `spawn`.

To try it on one machine, make a node that trusts itself, in this folder:

```bash
cd examples/distributed-counter
cat > maggie.toml <<END
[project]
name = "distributed-counter"

[[trust]]
id = "$(mag node)"
may = ["message"]
END

mag server.mag --allow-net=localhost &     # Counting at 127.0.0.1:7400
mag client.mag --allow-net=localhost       # The total is 150
```

Both take another address after `--`, such as `mag client.mag --allow-net=build2 -- build2:7400`.
With real machines, each has a folder with a `maggie.toml` of its own, which
lists the id of the other. See the Distribution chapter of the guide.
