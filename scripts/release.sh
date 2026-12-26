#!/bin/bash
# Build what a release has, in dist/: scripts/release.sh v1.0.0
set -euo pipefail
cd "$(dirname "$0")/.."

version="v$(go run ./cmd/mag version | cut -d' ' -f2)"
if [ "${1:-}" != "$version" ]; then
  echo "usage: $0 $version (the version in version/version.go)" >&2
  exit 1
fi

mkdir -p dist
for platform in linux/amd64 linux/arm64 darwin/amd64 darwin/arm64; do
  name="mag-${platform/\//-}"
  mkdir -p "dist/$name"
  CGO_ENABLED=0 GOOS="${platform%/*}" GOARCH="${platform#*/}" \
    go build -trimpath -ldflags='-s -w' -o "dist/$name/mag" ./cmd/mag
  cp LICENSE README.md "dist/$name/"
  tar -C dist -czf "dist/$name.tar.gz" "$name"
done
(cd dist && sha256sum mag-*.tar.gz > SHA256SUMS)
# The part of the changelog about this version.
awk '/^## /{n++} n==1' CHANGELOG.md > dist/NOTES.md
