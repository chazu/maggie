---
title: Templates
date: 2026-12-20
---
# How templates work

`template.html` holds the layout of all pages. What stands between `{{` and `}}`
is Maggie, evaluated in a sandbox: `{{ pages size }}` tells how many pages there
are. Use a template from anybody: it can compute, and that is all.
