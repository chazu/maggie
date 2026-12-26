# Code on demand

Counts primes on other nodes. They run nothing but `mag node`: the class
`Primes` goes along with the blocks that use it.

To try it on one machine, make a node that trusts itself, in this folder:

```bash
cd examples/code-on-demand
cat > maggie.toml <<END
[project]
name = "code-on-demand"

[[trust]]
id = "$(mag node)"
may = ["spawn"]
END
```

Then start two nodes, and run the program on both:

```bash
mag node localhost:7400 &
mag node localhost:7401 &
mag client.mag --allow-net=localhost -- localhost:7400 localhost:7401     # 9592 primes
```

With real machines, each has a folder with a `maggie.toml` of its own, which
lists the ids of the others. See the Distribution chapter of the guide.
