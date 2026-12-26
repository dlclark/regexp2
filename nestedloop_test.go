package regexp2

import (
	"math"
	"slices"
	"strings"
	"testing"
	"time"
)

// The lengths have to come in the order in which plain backtracking first reaches them.
func TestNestedLoopOrder(t *testing.T) {
	type bounds struct{ m, n, p, q, limit int }
	// backtrack appends every new length after count iterations that took length characters.
	var backtrack func(l bounds, lazy bool, count, length int, got []int) []int
	backtrack = func(l bounds, lazy bool, count, length int, got []int) []int {
		stop := func() {
			if count >= l.p && !slices.Contains(got, length) {
				got = append(got, length)
			}
		}
		if lazy {
			stop()
		}
		if longest := min(l.n, l.limit-length); count < l.q {
			for i := l.m; i <= longest; i++ {
				taken := i
				if !lazy {
					taken = longest - (i - l.m)
				}
				got = backtrack(l, lazy, count+1, length+taken, got)
			}
		}
		if !lazy {
			stop()
		}
		return got
	}

	for _, lazy := range []bool{false, true} {
		for m := 2; m <= 4; m++ {
			for _, n := range []int{4, 5, 6, 8, 9, math.MaxInt32} {
				if n < 2*m || !lazy && n == math.MaxInt32 {
					continue
				}
				for p := 0; p <= 4; p++ {
					for _, q := range []int{1, 2, 3, 5, math.MaxInt32} {
						for limit := 0; limit <= 15 && p <= q; limit++ {
							l := bounds{m: m, n: n, p: p, q: q, limit: limit}
							want := backtrack(l, lazy, 0, 0, nil)
							var got []int
							var loop NestedLoop
							for ok := loop.Init(m, n, p, q, limit, lazy); ok && len(got) <= len(want); ok = loop.Next(lazy) {
								got = append(got, int(loop.Length(lazy)))
							}
							if !slices.Equal(got, want) {
								t.Fatalf("lazy %t, (X{%d,%d}){%d,%d} on %d characters: got %v, want %v", lazy, m, n, p, q, limit, got, want)
							}
						}
					}
				}
			}
		}
	}
}

func TestNestedLoopSaveRestore(t *testing.T) {
	const pattern = "nested-loop-stack"
	opt := OptionMaxBacktrackingStackSize(5)
	RegisterEngine(pattern, RuntimeEngineData{
		CapSize:       1,
		FindFirstChar: func(r *Runner) bool { return r.Runtextpos == 0 },
		Execute: func(r *Runner) error {
			var loop NestedLoop
			if !loop.Init(2, 4, 1, 2, 5, false) || loop.Length(false) != 4 {
				t.Fatal("expected first length 4")
			}
			if err := loop.Save(r, 1); err != nil {
				return err
			}
			// Another iteration overwrites the local, but cannot fit on the stack.
			if !loop.Init(2, 4, 1, 2, 2, false) {
				t.Fatal("expected a second match")
			}
			if err := loop.Save(r, 3); err != ErrBacktrackingStackLimit {
				t.Fatalf("second Save returned %v, want ErrBacktrackingStackLimit", err)
			}
			start := loop.Restore(r)
			if !loop.Next(false) || loop.Length(false) != 5 {
				t.Fatal("expected restored iterator to advance to length 5")
			}
			r.Capture(0, start, start+int(loop.Length(false)))
			return nil
		},
	}, opt)
	match, err := MustCompile(pattern, opt).FindStringMatch("baaaaa")
	if err != nil || match == nil || match.String() != "aaaaa" {
		t.Fatalf("expected aaaaa, got %v, %v", match, err)
	}
}

// RE2 mode follows Go and ECMAScript mode follows Node, unless they don't support something in the
// pattern. Then it's the same as in the default mode, which follows .NET.
func TestNestedLoop(t *testing.T) {
	const none, invalid = "no match", "compile error"
	const ecmaUnicode = ECMAScript | Unicode
	modes := []RegexOptions{None, RE2, ECMAScript, ecmaUnicode}
	for _, tt := range []struct {
		pattern, input string
		want           [4]string // for each of the modes
	}{
		{`(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaa", "aaaa", "aaaa"}},
		{`(?:[ab]{2,6}){1,2}`, "abababa", [4]string{"abababa", "ababab", "ababab", "ababab"}},
		{`(?:.{2,6}){1,2}`, "aaaaaaa", [4]string{"aaaaaaa", "aaaaaa", "aaaaaa", "aaaaaa"}},
		{`(?:a{1,3}){1,2}`, "aaaaaaa", [4]string{"aaaaaa", "aaaaaa", "aaaaaa", "aaaaaa"}},
		{`^(?:.{2,}?){2,}?a`, "bbbbbaa", [4]string{"bbbbba", "bbbbbaa", "bbbbbaa", "bbbbbaa"}},
		{`^(?:.{2,4}?){1,2}?a`, "bbbaa", [4]string{"bbba", "bbbaa", "bbbaa", "bbbaa"}},
		{`(?<x>(?:a{2,4})+)`, "aaaaa", [4]string{"aaaaa", "aaaa", "aaaa", "aaaa"}},
		{`^(?:(?:a{2,4}){2,3})+$`, "aaaaaaaaaaa", [4]string{"aaaaaaaaaaa", "aaaaaaaaaaa", "aaaaaaaaaaa", "aaaaaaaaaaa"}},
		{`(?:(?:a{2,4})+)+`, "aaaaa", [4]string{"aaaaa", "aaaa", "aaaa", "aaaa"}},
		{`(?:(?:a{2,4}){0,2}){1,3}`, "aaaaa", [4]string{"aaaa", "aaaa", "aaaa", "aaaa"}},
		{`^(?:(?:.{2,4}?)+?){1,2}?b`, "aaaaabb", [4]string{"aaaaab", "aaaaabb", "aaaaabb", "aaaaabb"}},
		{`^(?:(?:.{2,4}?){1,2}?){1,2}?b`, "aaaaaaabb", [4]string{"aaaaaaab", "aaaaaaab", "aaaaaaab", "aaaaaaab"}},
		// next to something else
		{`(?:a{2,4})+b`, "aaaaab", [4]string{"aaaaab", "aaaaab", "aaaaab", "aaaaab"}},
		{`(?:a{2,4})+b?`, "aaaaab", [4]string{"aaaaab", "aaaa", "aaaa", "aaaa"}},
		{`(?:a{2,4})+b?$`, "aaaaab", [4]string{"aaaaab", "aaaaab", "aaaaab", "aaaaab"}},
		{`(?:a{3,6})+a?`, "aaaaaaaa", [4]string{"aaaaaaaa", "aaaaaaa", "aaaaaaa", "aaaaaaa"}},
		{`a+(?:a{3,6})+`, "aaaaaaaa", [4]string{"aaaaaaaa", "aaaaaaaa", "aaaaaaaa", "aaaaaaaa"}},
		{`^bb?b?(?:a{2,4}){1,2}a+$`, "baa", [4]string{none, none, none, none}},
		{`^bb?b?(?:a{2,4}){1,2}a+$`, "baaa", [4]string{"baaa", "baaa", "baaa", "baaa"}},
		{`^(?:\w{3,7})+(?:\w+)+(?:c|$)`, "aaabaaaa", [4]string{"aaabaaaa", "aaabaaaa", "aaabaaaa", "aaabaaaa"}},
		{`a{0,4}(?:a{2,4})+`, "aaaaaaaaa", [4]string{"aaaaaaaaa", "aaaaaaaa", "aaaaaaaa", "aaaaaaaa"}},
		{`(?:a{5,10})+(?:a{2,4})+`, "aaaaaaaaaaaaaaa", [4]string{"aaaaaaaaaaaaaaa", "aaaaaaaaaaaaaa", "aaaaaaaaaaaaaa", "aaaaaaaaaaaaaa"}},
		// what Go or Node doesn't support, before and after the loop
		{`^(?>(?:a{2,4})+)$`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaaa", "aaaaa"}},
		{`^(?:a{2,4})++$`, "aaaaa", [4]string{"aaaaa", "aaaaa", invalid, invalid}},
		{`c?+(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaaa", invalid, invalid}},
		{`^(?>(?:(?:a{2,4})+){0,2})$`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaaa", "aaaaa"}},
		{`^(?=((?:a{2,4})+))\1$`, "aaaaa", [4]string{"aaaaa", "aaaaa", none, none}},
		{`\A(?=((?:a{2,4})+))\1\z`, "aaaaa", [4]string{"aaaaa", "aaaaa", none, "aaaaa"}}, // just an A and z without Unicode
		{`\A(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaa", none, "aaaaa"}},
		{`(?:a{2,4})+b?\z`, "aaaaa", [4]string{"aaaaa", "aaaaa", none, "aaaaa"}},
		{`(?:a{2,4})+(?:b|\Z|)`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaa", "aaaaa"}},
		{`\G(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaaa", none, "aaaaa"}},
		{`(?:a{2,4})+(?=)`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaa", "aaaa"}},
		{`(?:a{2,4})+(?!b)`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaa", "aaaa"}},
		{`(?<=^|c)(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaa", "aaaa"}},
		{`(?<!b)(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaa", "aaaa"}},
		{`(b)\1(?:a{2,4})+`, "bbaaaaa", [4]string{"bbaaaaa", "bbaaaaa", "bbaaaa", "bbaaaa"}},
		{`(?<x>b)\k<x>(?:a{2,4})+`, "bbaaaaa", [4]string{"bbaaaaa", "bbaaaaa", "bbaaaa", "bbaaaa"}},
		{`(?P<x>b)(?P=x)(?:a{2,4})+`, "bbaaaaa", [4]string{invalid, "bbaaaaa", invalid, invalid}},
		{`(c)?(?:a{2,4})+(?(1)c|b?)`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaaa", "aaaaa"}},
		{`(?:a{2,4})+(?(?=b)b|c?)`, "aaaaa", [4]string{"aaaaa", "aaaaa", "aaaaa", "aaaaa"}},
		{`(?:a{2,4})+[b-d-[c]]?`, "aaaaa", [4]string{"aaaaa", "aaaaa", none, invalid}},
		{`(?<x>c)?(?<-x>c)?(?:a{2,4})+`, "aaaaa", [4]string{"aaaaa", "aaaaa", invalid, invalid}},
	} {
		for i, mode := range modes {
			got := none
			if re, err := Compile(tt.pattern, mode); err != nil {
				got = invalid
			} else if m, err := re.FindStringMatch(tt.input); err != nil {
				t.Fatal(err)
			} else if m != nil {
				got = m.String()
			}
			if got != tt.want[i] {
				t.Errorf("%s (options %d) on %q = %q, want %q", tt.pattern, mode, tt.input, got, tt.want[i])
			}
		}
	}

	// Go and Node can't match from right to left.
	for _, mode := range modes {
		m, err := MustCompile(`(?:a{2,4})+`, mode|RightToLeft).FindStringMatch("aaaaa")
		if err != nil || m == nil || m.String() != "aaaaa" {
			t.Errorf("right to left (options %d): got %v, %v", mode, m, err)
		}
	}

	// The whole match can be the same with different captures.
	re := MustCompile(`^(?P<q>['"])(?P<code>(?:[0-9]{2,4})+)(?P<suffix>[0-9]?)(?P=q)$`, RE2)
	m, err := re.FindStringMatch(`"12345"`)
	if err != nil || m == nil || m.GroupByName("code").String() != "12345" || m.GroupByName("suffix").String() != "" {
		t.Errorf("captures: got %v, %v", m, err)
	}
}

func TestNestedLoopBacktracking(t *testing.T) {
	for _, tt := range []struct {
		pattern, suffix string
		length          int
		want            bool
	}{
		// These would run into the default limit of the backtracking stack if every iteration were kept on it.
		{`^(?:a{2,4})+$`, "", 100_000, true},
		{`^(?:a{2,4})+(?:a|aa)$`, "", 100_000, true},
		{`^(?:(?:a{2,4}){2,3})+$`, "", 200_000, true},
		// These would run into the timeout if they took exponential time.
		{`^(?:a{2,4})+(?:a|aa)$`, "x", 200, false},
		{`^(?:a{2,4}?)+?(?:a|aa)$`, "x", 200, false},
		{`^a+(?:a{2,4})+(?:a|aa)$`, "x", 200, false},
		{`^(?:a{2,4})+(?:a{2,4})+(?:a|aa)$`, "x", 200, false},
		{`^(?:(?:a{2,4}){2,3})+(?:a|aa)$`, "x", 200, false},
		{`^(?:(?:(?:a{2,4}){2,3}){2,3})+(?:a|aa)$`, "x", 200, false},
		{`^(?:(?:a{2,4})*)+(?:a|aa)$`, "x", 200, false},
		{`^(?:a?(?:a{2,4})+)+(?:a|aa)$`, "x", 200, false},
	} {
		for _, mode := range []RegexOptions{RE2, ECMAScript} {
			re := MustCompile(tt.pattern, mode)
			re.MatchTimeout = 5 * time.Second
			got, err := re.MatchString(strings.Repeat("a", tt.length) + tt.suffix)
			if err != nil || got != tt.want {
				t.Errorf("%s (options %d) = %t, %v, want %t", tt.pattern, mode, got, err, tt.want)
			}
		}
	}
}

func TestLongPatternAllocations(t *testing.T) {
	for _, part := range []string{"a?", "(?:a{2,4})+", "(?:a{2,4})+b"} {
		allocs := func(n int) float64 {
			return testing.AllocsPerRun(1, func() { MustCompile(strings.Repeat(part, n), RE2) })
		}
		if small, large := allocs(128), allocs(1024); large > 10*small {
			t.Errorf("%s: %v allocations for 128, %v for 1024", part, small, large)
		}
	}
}

func BenchmarkNestedLoop(b *testing.B) {
	input := strings.Repeat("a", 1000) + "x"
	for _, pattern := range []string{`^(?:a{2,4})+(?:a|aa)$`, `^(?:a{2,4}?)+?(?:a|aa)$`, `^a+(?:a{2,4})+(?:a|aa)$`} {
		re := MustCompile(pattern, RE2)
		b.Run(pattern, func(b *testing.B) {
			for b.Loop() {
				if got, err := re.MatchString(input); err != nil || got {
					b.Fatal(got, err)
				}
			}
		})
	}
}

func BenchmarkCompileNestedLoops(b *testing.B) {
	pattern := strings.Repeat("(?:a{2,4})+b", 256)
	b.ReportAllocs()
	for b.Loop() {
		MustCompile(pattern, RE2)
	}
}
