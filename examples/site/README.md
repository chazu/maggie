# A website out of Markdown files

```bash
cd examples/site
mag -m Site::Main.start -- build        # content/ becomes public/
mag -m Site::Main.start -- serve        # and again after each change; the browser follows
mag test
```

It shows how to give code no more than it needs:

- `markdown/` is a dependency. `maggie.toml` gives it no `uses`, so it can neither
  read a file nor open a connection. It is handed a text, and answers HTML.
- `Generator` gets two directories, one of them `readOnly`, and never names `File`.
- `Template` evaluates the expressions in `template.html` in a sandbox, which is
  given the page. So a template from anybody can compute, and that is all.
- `[permissions]` in `maggie.toml` holds for all of it: `content` to read, `public` to
  write.

For the rest, it is a program like many: `Main` has the command line, `Server` a web
server with a watcher, and `Report` collects what the processes that make the pages
have to say.
