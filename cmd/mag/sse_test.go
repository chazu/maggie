package main

import (
	"bufio"
	"net/http"
	"strings"
	"testing"
)

// A block that handles events may send them for as long as somebody listens.
func TestEventsFromBlockThatDoesNotEnd(t *testing.T) {
	v := newTestVM(t)
	port := evaluate(t, v, `| server |
		server := HttpServer new: 0.
		server sseRoute: '/numbers' handler: [:connection :request | | n |
			n := 0.
			[connection send: (n := n + 1) printString] whileTrue].
		server sseRoute: '/broken' handler: [:connection :request | connection send: 'one'. nil foo].
		server listen value.
		[server start] fork.
		server port`)
	read := func(path string, lines int) string {
		response, err := http.Get("http://127.0.0.1:" + port + path)
		if err != nil {
			t.Fatal(err)
		}
		defer response.Body.Close()
		var got []string
		for in := bufio.NewScanner(response.Body); len(got) < lines && in.Scan(); {
			if text, ok := strings.CutPrefix(in.Text(), "data: "); ok {
				got = append(got, text)
			}
		}
		return strings.Join(got, " ")
	}
	if got := read("/numbers", 40); !strings.HasSuffix(got, " 39 40") {
		t.Errorf("got %q", got)
	}
	if got := read("/broken", 2); got != "one" { // and then it is closed
		t.Errorf("got %q", got)
	}
}
