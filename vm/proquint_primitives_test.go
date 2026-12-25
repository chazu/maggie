package vm

import (
	"math/rand/v2"
	"testing"
)

// The examples are those of the proposal.
func TestProquint(t *testing.T) {
	for _, c := range []struct {
		n     uint64
		words int
		want  string
	}{
		{0x7f000001, 2, "lusab-babad"}, // 127.0.0.1
		{0x3f54dcc1, 2, "gutih-tugad"}, // 63.84.220.193
		{0xd82344d7, 2, "tobog-higil"}, // 216.35.68.215
		{0xffffffff, 2, "zuzuz-zuzuz"},
		{0x7f000001, 4, "babab-babab-lusab-babad"},
	} {
		if got := proquint(c.n, c.words); got != c.want {
			t.Errorf("%#x is %s, want %s", c.n, got, c.want)
		}
		if got, err := parseProquint(c.want, c.words); got != c.n || err != nil {
			t.Errorf("%s is %#x (%v), want %#x", c.want, got, err, c.n)
		}
	}
	for range 1000 {
		n := rand.Uint64()
		if got, err := parseProquint(proquint(n, 4), 4); got != n || err != nil {
			t.Fatalf("%#x comes back as %#x (%v)", n, got, err)
		}
	}
	for _, s := range []string{"", "lusab", "lusab-babad-babab", "lusab_babad", "lusab-babaq", "lasub-bbbad", "LUSAB-BABAD"} {
		if n, err := parseProquint(s, 2); err == nil {
			t.Errorf("%q is %#x", s, n)
		}
	}
}
