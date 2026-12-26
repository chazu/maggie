// Package lib holds the source of the class library, for tools that read it:
// what a program runs is the image that cmd/bootstrap makes of it.
package lib

import "embed"

// Sources is every file of the library, by its path in this directory. It
// leaves out the guide.
//
//go:embed *.mag Cli/*.mag
var Sources embed.FS
