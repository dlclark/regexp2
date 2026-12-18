package regexp2

import (
	"regexp"
	"strings"
	"testing"
	"unicode/utf8"
)

func TestRE2CompatCapture(t *testing.T) {
	r := MustCompile(`re(?P<a>2)`, RE2)
	if m, err := r.FindStringMatch("blahre2blah"); m == nil {
		t.Fatal("Expected match")
	} else if err != nil {
		t.Fatalf("Unexpected error: %v", err)
	} else {
		g := m.GroupByName("a")
		if want, got := "2", g.String(); want != got {
			t.Fatalf("Wanted %v got %v", want, got)
		}
	}
}

func TestRE2CompatPythonNamedBackreference(t *testing.T) {
	r := MustCompile(`(?P<word>\w+)-(?P=word)`, RE2)
	if m, err := r.MatchString("abc-abc"); err != nil {
		t.Fatalf("Unexpected error: %v", err)
	} else if !m {
		t.Fatal("Expected match")
	}

	if m, err := r.MatchString("abc-def"); err != nil {
		t.Fatalf("Unexpected error: %v", err)
	} else if m {
		t.Fatal("Expected no match")
	}
}

func TestRE2CompatCapture_Invalid(t *testing.T) {
	bogus := []string{
		`(?P<name>a`,
		`(?P<name>`,
		`(?P<name`,
		`(?P<x y>a)`,
		`(?P<>a)`,
	}
	for _, inp := range bogus {
		t.Run(inp, func(t *testing.T) {
			r, err := Compile(inp, RE2)
			if err == nil {
				t.Fatal("Expected failure to parse")
			}
			if r != nil {
				t.Fatal("expected regexp to be nil")
			}
		})
	}
}

func TestRE2CompatPythonNamedBackreference_Invalid(t *testing.T) {
	bogus := []string{
		`(?P=name)`,
		`(?P=)`,
		`(?P<name>a)(?P=name`,
		`(?P<name>a)(?P=x y)`,
	}
	for _, inp := range bogus {
		t.Run(inp, func(t *testing.T) {
			r, err := Compile(inp, RE2)
			if err == nil {
				t.Fatal("Expected failure to parse")
			}
			if r != nil {
				t.Fatal("expected regexp to be nil")
			}
		})
	}
}

func TestPythonNamedBackreferenceRequiresRE2(t *testing.T) {
	r, err := Compile(`(?P<word>\w+)-(?P=word)`)
	if err == nil {
		t.Fatal("Expected failure to parse")
	}
	if r != nil {
		t.Fatal("expected regexp to be nil")
	}
}

func TestRE2NamedAscii(t *testing.T) {
	table := []struct {
		nm  string
		pos string
		neg string
	}{
		{nm: "alnum", pos: "1", neg: "!"},
		{nm: "alpha", pos: "g", neg: "0"},
		{nm: "blank", pos: " ", neg: "_"},
		{nm: "ascii", pos: "*", neg: "\x8f"},
		{nm: "cntrl", pos: "\t", neg: "A"},
		{nm: "graph", pos: "!", neg: " "},
		{nm: "lower", pos: "a", neg: "A"},
		{nm: "print", pos: " ", neg: "\r"},
		{nm: "punct", pos: "@", neg: "A"},
		{nm: "space", pos: " ", neg: "A"},
		{nm: "digit", pos: "1", neg: "A"},
		{nm: "upper", pos: "A", neg: "a"},
		{nm: "word", pos: "_", neg: "-"},
		{nm: "xdigit", pos: "A", neg: "G"},
	}

	for _, row := range table {
		t.Run(row.nm, func(t *testing.T) {
			r := MustCompile(`[[:`+row.nm+`:]]`, RE2)
			if m, _ := r.MatchString(row.pos); !m {
				t.Fatal("Expected match")
			}
			if m, _ := r.MatchString(row.neg); m {
				t.Fatal("Expected no match")
			}
		})
		t.Run(row.nm+" negate", func(t *testing.T) {
			r := MustCompile(`[[:^`+row.nm+`:]]`, RE2)
			if m, _ := r.MatchString(row.neg); !m {
				t.Fatal("Expected match")
			}
			if m, _ := r.MatchString(row.pos); m {
				t.Fatal("Expected no match")
			}
		})
	}

}
func TestRE2NamedAscii_Concat(t *testing.T) {
	r := MustCompile(`[[:digit:]a]`, RE2)
	if m, _ := r.MatchString("b"); m {
		t.Fatal("Expected no match")
	}
	if m, _ := r.MatchString("a"); !m {
		t.Fatal("Expected match")
	}
	if m, _ := r.MatchString("["); m {
		t.Fatal("Expected no match")
	}
	if m, _ := r.MatchString("5"); !m {
		t.Fatal("Expected match")
	}
}

func TestRE2Dollar_Singleline(t *testing.T) {
	// PCRE allows for \n after the $ and RE2 doesn't
	r := MustCompile(`^ac$\n`, RE2)
	if m, _ := r.MatchString("ac"); m {
		t.Fatal("Expected no match")
	}
	if m, _ := r.MatchString("ac\n"); m {
		t.Fatal("Expected no match")
	}
}

func TestRE2Dollar_Multiline(t *testing.T) {
	r := MustCompile(`^ac$\n`, RE2|Multiline)
	if m, _ := r.MatchString("ac"); m {
		t.Fatal("Expected no match")
	}
	if m, err := r.MatchString("ac\n"); err != nil {
		t.Fatal(err)
	} else if !m {
		t.Fatal("Expected match")
	}
}

func TestRE2ExtendedZero(t *testing.T) {
	notZero := "߀" // \u07c0
	r := MustCompile(`^\d$`, RE2)
	if m, _ := r.MatchString(notZero); m {
		t.Fatal("Expected no match")
	}

	r = MustCompile(`^\D$`, RE2)
	if m, _ := r.MatchString(notZero); !m {
		t.Fatal("Expected match")
	}
}

func TestRE2NegativeDigitIgnoreCase(t *testing.T) {
	r := MustCompile(`\D`, IgnoreCase|RE2)
	if m, _ := r.MatchString("test"); !m {
		t.Fatal("Expected match")
	}
	if m, _ := r.MatchString("1"); m {
		t.Fatal("Expected no match")
	}
}

func TestRegularExtendedZero(t *testing.T) {
	notZero := "߀" // \u07c0

	r := MustCompile(`^\d$`)
	if m, _ := r.MatchString(notZero); !m {
		t.Fatal("Expected match")
	}

	r = MustCompile(`^\D$`)
	if m, _ := r.MatchString(notZero); m {
		t.Fatal("Expected no match")
	}
}

func TestRE2Word(t *testing.T) {
	r := MustCompile(`\w`, RE2)
	if m, _ := r.MatchString("å"); m {
		t.Fatal("Expected no match")
	}

	r = MustCompile(`\W`, RE2)
	if m, _ := r.MatchString("å"); !m {
		t.Fatal("Expected match")
	}

}

// \b and \B must use the same ASCII word characters as \w in RE2 mode.
func TestRE2WordBoundary(t *testing.T) {
	tests := []struct {
		pattern string
		input   string
		want    bool
	}{
		{`\b`, "å", false},
		{`\Bå`, "aå", false},
		{`a\b`, "aå", true},
		{`a\B`, "aå", false},
		{`\ba\b`, "å a å", true},
		{`\b`, "a", true},
		{`a\b`, "a_", false},
	}
	for _, tt := range tests {
		r := MustCompile(tt.pattern, RE2)
		if got, err := r.MatchString(tt.input); err != nil {
			t.Fatalf("%q on %q: unexpected error: %v", tt.pattern, tt.input, err)
		} else if got != tt.want {
			t.Errorf("%q on %q: got %v, want %v", tt.pattern, tt.input, got, tt.want)
		}
	}
}

func TestRegularWordBoundary(t *testing.T) {
	r := MustCompile(`\b`)
	if m, _ := r.MatchString("å"); !m {
		t.Fatal("Expected match")
	}
	r = MustCompile(`a\B`)
	if m, _ := r.MatchString("aå"); !m {
		t.Fatal("Expected match")
	}
}

func TestRegularWord(t *testing.T) {
	r := MustCompile(`\w`)
	if m, _ := r.MatchString("å"); !m {
		t.Fatal("Expected match")
	}
	r = MustCompile(`\W`)
	if m, _ := r.MatchString("å"); m {
		t.Fatal("Expected no match")
	}
}

func TestRE2Space(t *testing.T) {
	r := MustCompile(`\s`, RE2)
	if m, _ := r.MatchString("\x0b"); m {
		t.Fatal("Expected no match")
	}
	r = MustCompile(`\S`, RE2)
	if m, _ := r.MatchString("\x0b"); !m {
		t.Fatal("Expected match")
	}
}

func TestRegularSpace(t *testing.T) {
	r := MustCompile(`\s`)
	if m, _ := r.MatchString("\x0b"); !m {
		t.Fatal("Expected match")
	}
	r = MustCompile(`\S`)
	if m, _ := r.MatchString("\x0b"); m {
		t.Fatal("Expected no match")
	}
}

func TestEscapeLiteralDefaults(t *testing.T) {
	_, err := Compile(`a\_test`)
	if err == nil {
		t.Fatal("Expected compile fail")
	}

	r := MustCompile(`a\_test`, RE2)
	if m, _ := r.MatchString("a_test"); !m {
		t.Fatal("Expected match")
	}
	if m, _ := r.MatchString("a\\_test"); m {
		t.Fatal("Expected no match")
	}
}

/*
func TestRE2EndZ_Singleline(t *testing.T) {
	// PCRE allows for \n after the $ and RE2 doesn't
	r := MustCompile(`^ac$\Z`, RE2, OptionDebug())
	if m, _ := r.MatchString("ac"); m {
		t.Fatal("Expected no match")
	}
	if m, _ := r.MatchString("ac\n"); m {
		t.Fatal("Expected no match")
	}
}*/

// goMatchIndexes returns the rune offsets of every match of pattern in input
// using Go's regexp package, which regexp2 in RE2 mode should agree with.
func goMatchIndexes(pattern, input string) [][2]int {
	re := regexp.MustCompile(pattern)
	var out [][2]int
	for _, loc := range re.FindAllStringIndex(input, -1) {
		out = append(out, [2]int{utf8.RuneCountInString(input[:loc[0]]), utf8.RuneCountInString(input[:loc[1]])})
	}
	return out
}

func regexp2MatchIndexes(t *testing.T, pattern string, options RegexOptions, input string) [][2]int {
	t.Helper()
	re, err := Compile(pattern, options)
	if err != nil {
		t.Fatalf("Compile(%q, %v): %v", pattern, options, err)
	}
	var out [][2]int
	m, err := re.FindStringMatch(input)
	for ; m != nil && err == nil; m, err = re.FindNextMatch(m) {
		out = append(out, [2]int{m.RuneIndex, m.RuneIndex + m.RuneLength})
	}
	if err != nil {
		t.Fatalf("matching %q on %q: %v", pattern, input, err)
	}
	return out
}

// \b and \B stay strictly ASCII in RE2 mode, even with IgnoreCase and
// Unicode, whose folding adds U+017F and U+212A to Go's case-insensitive \w.
// Match positions must agree with Go's regexp.
func TestRE2WordBoundaryMatchesGo(t *testing.T) {
	patterns := []string{
		`\b`, `\B`, `a\b`, `a\B`, `\ba`, `\Ba`, `\bk`, `\Bk`, `k\b`, `k\B`, `s\b`, `s\B`,
		`\w+\b`, `\w+\B`, `\d+\b`, `\d+\B`, `é+\b`, `é+\B`, `.\b.`, `.\B.`,
		`(?:\b|x)`, `(?:\B)+`, `\S*\bk`, `\S*\Bk`, `\b(?:ab|cd)`, `\B(?:ab|cd)`, `(?:^|\b)a`, `a+?\b`, `\w+?\b`, `[^\x00-\x7f]+\b`, `[A-Za-z0-9_]+\b`, `\p{L}+\b`, `foo\bbar`, `foo\Bbar`, `[a-z]+\b`, `漢+\b`,
	}
	inputs := []string{
		"", "a", "a\u212a", "a\u212a", "\u212aa", "aſ", "ſa", "a\u212a b", "\u212a ſ", "k", "s", "k\u212a", "sſ", "x\u212a", "xſ",
		"å", "aå", "åa", "a å", "é漢", "ééé漢", "ééé a", "abc def", "_1 2_", "123abc", "!@#", "I İ ı i", "a\nb",
	}
	for _, options := range []RegexOptions{RE2, RE2 | IgnoreCase, RE2 | Unicode, RE2 | IgnoreCase | Unicode} {
		for _, pattern := range patterns {
			goPattern := pattern
			if options&IgnoreCase != 0 {
				goPattern = "(?i)" + pattern
			}
			for _, input := range inputs {
				want := goMatchIndexes(goPattern, input)
				got := regexp2MatchIndexes(t, pattern, options, input)
				if len(want) != len(got) {
					t.Errorf("%q options %v on %q: got %v, want %v", pattern, options, input, got, want)
					continue
				}
				for i := range want {
					if want[i] != got[i] {
						t.Errorf("%q options %v on %q: got %v, want %v", pattern, options, input, got, want)
						break
					}
				}
			}
		}
	}
}

// Scoped and inline options must not change the word characters of \b and \B.
func TestRE2WordBoundaryScopedOptions(t *testing.T) {
	tests := []struct {
		pattern string
		options RegexOptions
		input   string
		want    bool
	}{
		{`a\b`, RE2 | IgnoreCase | Unicode, "a\u212a", true},
		{`a\b`, RE2 | IgnoreCase | Unicode, "a\u017f", true},
		{`a\B`, RE2 | IgnoreCase | Unicode, "a\u212a", false},
		{`(?i)a\b`, RE2 | Unicode, "a\u212a", true},
		{`(?iu:a\b)`, RE2, "a\u212a", true},
		{`(?iu:a\b)`, RE2, "a\u017f", true},
		{`(?iu:a\B)`, RE2, "a\u212a", false},
		{`(?iu:a\B)`, RE2, "ab", true},
		{`(?iu:\b)a`, RE2, "a", true},
		{`a(?iu:\b)`, RE2, "a\u212a", true},
		{`\Bb`, RE2 | IgnoreCase | Unicode, "ab", true},
		{`\Bb`, RE2 | IgnoreCase | Unicode, "b", false},
		{`a\B`, RE2, "ab", true},
		{`a\B`, RE2, "a ", false},
	}
	for _, tt := range tests {
		re := MustCompile(tt.pattern, tt.options)
		if got, err := re.MatchString(tt.input); err != nil || got != tt.want {
			t.Errorf("%q options %v on %q: got %v, %v; want %v", tt.pattern, tt.options, tt.input, got, err, tt.want)
		}
	}
}

// With both RE2 and ECMAScript the ECMAScript word boundaries apply, so with
// IgnoreCase and Unicode the Kelvin sign and long s are word characters.
func TestRE2ECMAScriptWordBoundaryPrecedence(t *testing.T) {
	tests := []struct {
		pattern string
		options RegexOptions
		input   string
		want    bool
	}{
		{`a\b`, RE2 | ECMAScript | IgnoreCase | Unicode, "a\u212a", false},
		{`a\B`, RE2 | ECMAScript | IgnoreCase | Unicode, "a\u212a", true},
		{`a\b`, RE2 | ECMAScript | IgnoreCase, "a\u212a", true},
		{`a\b`, RE2 | ECMAScript | Unicode, "a\u212a", true},
		{`a\b`, ECMAScript | IgnoreCase | Unicode, "a\u212a", false},
		{`a\b`, RE2 | IgnoreCase | Unicode, "a\u212a", true},
	}
	for _, tt := range tests {
		re := MustCompile(tt.pattern, tt.options)
		if got, err := re.MatchString(tt.input); err != nil || got != tt.want {
			t.Errorf("%q options %v on %q: got %v, %v; want %v", tt.pattern, tt.options, tt.input, got, err, tt.want)
		}
	}
}

// A loop followed by \b can give back characters only between two characters
// of the loop, where \b never holds, so the loop is atomic whether or not the
// loop's character is an ASCII word character.
func TestRE2WordBoundaryAtomicLoop(t *testing.T) {
	for _, pattern := range []string{`\d+\b`, `é+\b`, `\w+\b`, `\W+\b`, `漢+\b`} {
		re := MustCompile(pattern, RE2)
		if dump := re.code.Dump(); !strings.Contains(dump, "loopatomic") {
			t.Errorf("%q: loop before \\b is not atomic:\n%s", pattern, dump)
		}
	}
	// \B holds between two characters of the loop, so the loop must backtrack.
	for _, pattern := range []string{`\d+\B`, `é+\B`} {
		re := MustCompile(pattern, RE2)
		if dump := re.code.Dump(); strings.Contains(dump, "loopatomic") {
			t.Errorf("%q: loop before \\B must not be atomic:\n%s", pattern, dump)
		}
	}
}

func BenchmarkRE2WordBoundaryAtomicLoop(b *testing.B) {
	for _, bc := range []struct{ name, pattern, input string }{
		{"NonASCIIWordLoop", `é+\b`, strings.Repeat("é", 4096) + "漢"},
		{"DigitLoop", `\d+\b`, strings.Repeat("1", 4096) + "x"},
	} {
		re := MustCompile(bc.pattern, RE2)
		b.Run(bc.name, func(b *testing.B) {
			b.ReportAllocs()
			for i := 0; i < b.N; i++ {
				if _, err := re.MatchString(bc.input); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func TestRE2WordBoundaryOpcodeNames(t *testing.T) {
	for pattern, want := range map[string]string{`a\b`: "ASCIIBoundary", `a\B`: "NonASCIIBoundary"} {
		if dump := MustCompile(pattern, RE2).code.Dump(); !strings.Contains(dump, want+"(") && !strings.Contains(dump, want+"\n") {
			t.Errorf("%q: dump has no %s:\n%s", pattern, want, dump)
		}
	}
}
