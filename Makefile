.PHONY: all bootstrap mag install clean test check fuzz proto serve deploy-docs

# Default target builds everything
all: mag

# Build the bootstrap tool and generate maggie.image
bootstrap:
	go run ./cmd/bootstrap/

# Copy image to mag directory and build the mag binary
mag: bootstrap
	cp maggie.image cmd/mag/
	go build -o mag ./cmd/mag/
	@if command -v codesign >/dev/null; then codesign -s - mag; fi

# Install the mag binary into GOBIN (or GOPATH/bin)
install: mag
	cp mag $(shell go env GOBIN 2>/dev/null || echo "$(shell go env GOPATH)/bin")/mag

# Generate Go code from protobuf definitions
proto:
	cd proto && buf generate

# Start the language server on port 4567
serve: mag
	./mag --serve --port 4567

# Push docs to pgs.sh
deploy-docs: mag
	./mag doc --output site
	rsync -rv site/ pgs.sh:/maggie/
# Run Go unit tests
test:
	go test ./...

# Everything CI runs. Run it before pushing.
check:
	@test -z "$$(gofmt -l $$(git ls-files '*.go'))" || { gofmt -l $$(git ls-files '*.go'); echo 'run gofmt -w'; exit 1; }
	go vet ./...
	go run honnef.co/go/tools/cmd/staticcheck@v0.8.2 ./...
	go test -race ./...
	go run ./cmd/mag doctest lib/

# Fuzz the lexer, parser, image and wire decoders
FUZZTIME ?= 1m
fuzz:
	@for pkg in ./compiler/ ./vm/ ./vm/dist/; do \
	  for t in $$(grep -rhoE '^func Fuzz[A-Za-z0-9_]+' $$pkg*_test.go | sed 's/func //'); do \
	    go test -run='^$$' -fuzz="^$$t\$$" -fuzztime=$(FUZZTIME) $$pkg || exit 1; \
	  done; \
	done

# Clean build artifacts
clean:
	rm -f mag
