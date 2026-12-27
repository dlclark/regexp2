package regexp2

import (
	"regexp"
	"slices"
	"strings"
	"testing"
	"unicode"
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

func TestRE2NamedAscii_AfterHyphen(t *testing.T) {
	for _, pattern := range []string{
		`[\w-[:space:]]`, `[a-c-[:digit:]]`, `[a-c-[:^digit:]]`, `[^\s-[:alpha:]]`,
		`[[:alpha:]-[:digit:]]`, `(?i)[a-c-[:upper:]]`, `[-[:digit:]]`,
		// The hyphen makes a range up to the bracket.
		`[A-[:word:]]`, `[a-[:word:]]`,
		`[\w-[:nope:]]`,
	} {
		want, wantErr := regexp.Compile(pattern)
		got, err := Compile(pattern, RE2)
		if (err != nil) != (wantErr != nil) {
			t.Errorf("%s: got error %v, want %v", pattern, err, wantErr)
		}
		if err != nil || wantErr != nil {
			continue
		}
		for c := rune(0); c < 0x80; c++ {
			for _, s := range []string{string(c), string(c) + "]"} {
				if m, _ := got.MatchString(s); m != want.MatchString(s) {
					t.Errorf("%s on %q: got %v", pattern, s, m)
				}
			}
		}
	}

	// Other classes after a hyphen are still subtracted, and so are named
	// ones in the default mode.
	for _, tt := range []struct {
		pattern string
		opt     RegexOptions
		no      string
	}{
		{`^[a-z-[aeiou]]$`, RE2, "a"},
		{`^[\w-[[:digit:]]]$`, RE2, "1"},
		{`^[\w-[:alpha]]$`, RE2, "a"},
		{`^[\w-[:alpha:]]`, None, "a"},
	} {
		re := MustCompile(tt.pattern, tt.opt)
		if m, _ := re.MatchString(tt.no); m {
			t.Errorf("%s matches %q", tt.pattern, tt.no)
		}
		if m, _ := re.MatchString("z"); !m {
			t.Errorf("%s doesn't match %q", tt.pattern, "z")
		}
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

func TestRE2NamedAsciiDigitAndSpace(t *testing.T) {
	tests := []struct {
		pattern string
		match   []string
		noMatch []string
	}{
		{
			pattern: `^[[:digit:]]$`,
			match:   []string{"0", "5", "9"},
			noMatch: []string{"a", "\u0660", "\u07c0", "\u0966", "\uff10"},
		},
		{
			pattern: `^[[:^digit:]]$`,
			match:   []string{"a", "\u0660", "\u07c0", "\u0966", "\uff10"},
			noMatch: []string{"0", "5", "9"},
		},
		{
			pattern: `^[[:space:]]$`,
			match:   []string{"\t", "\n", "\v", "\f", "\r", " "},
			noMatch: []string{"a", "\u00a0", "\u1680", "\u2000", "\u2028", "\u2029", "\u202f", "\u3000", "\ufeff"},
		},
		{
			pattern: `^[[:^space:]]$`,
			match:   []string{"a", "\u00a0", "\u1680", "\u2000", "\u2028", "\u2029", "\u202f", "\u3000", "\ufeff"},
			noMatch: []string{"\t", "\n", "\v", "\f", "\r", " "},
		},
	}

	for _, tt := range tests {
		for _, opts := range []RegexOptions{RE2, RE2 | IgnoreCase} {
			stdPrefix := ""
			if opts&IgnoreCase != 0 {
				stdPrefix = "(?i)"
			}
			std := regexp.MustCompile(stdPrefix + tt.pattern)
			re := MustCompile(tt.pattern, opts)
			for _, input := range tt.match {
				if !std.MatchString(input) {
					t.Fatalf("stdlib regexp(%q) did not match %q", stdPrefix+tt.pattern, input)
				}
				if got, err := re.MatchString(input); err != nil || !got {
					t.Errorf("pattern %q opts=%v on %q: got %v, %v; want true", tt.pattern, opts, input, got, err)
				}
			}
			for _, input := range tt.noMatch {
				if std.MatchString(input) {
					t.Fatalf("stdlib regexp(%q) unexpectedly matched %q", stdPrefix+tt.pattern, input)
				}
				if got, err := re.MatchString(input); err != nil || got {
					t.Errorf("pattern %q opts=%v on %q: got %v, %v; want false", tt.pattern, opts, input, got, err)
				}
			}
		}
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

// With IgnoreCase, RE2 mode's \w also matches U+017F and U+212A (they fold to
// s and k), and \W is the complement of that, like in Go's regexp.
func TestRE2WordIgnoreCase(t *testing.T) {
	tests := []struct {
		pattern string
		input   string
		want    bool
	}{
		{`(?i)\W`, "k", false},
		{`(?i)\W`, "K", false},
		{`(?i)\W`, "s", false},
		{`(?i)\W`, "S", false},
		{`(?i)\W`, "\u017f", false},
		{`(?i)\W`, "\u212a", false},
		{`(?i)\W`, "-", true},
		{`(?i)\W`, "\u00e9", true},
		{`(?i)[\W]`, "k", false},
		{`(?i)[\W]`, "S", false},
		{`(?i)[\W]`, "\u212a", false},
		{`(?i)[\W]`, "-", true},
		{`(?i)[^\W]`, "k", true},
		{`(?i)[^\W]`, "\u212a", true},
		{`(?i)\w`, "\u212a", true},
		{`(?i)\w`, "-", false},
		{`\W`, "k", false},
		{`\W`, "\u212a", true},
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

func TestRE2UnclosedNamedClassMatchesGo(t *testing.T) {
	const chars = "[:^adigtx5-"
	for _, pattern := range []string{
		`[[:]`, `[^[:]`, `[a[:]`, `[[:a]`, `[[:^]`, `[[:^x]`, `[[:a-x]`, `[[:digit]`, `[^[:digit]`, `[[:^digit]`,
		`[[:digit:][:]`, `[[:digit:][:x]`, `(?i)[[:^word]`,
	} {
		re, err := Compile(pattern, RE2)
		if err != nil {
			t.Errorf("%s: %v", pattern, err)
			continue
		}
		goRe := regexp.MustCompile(pattern)
		for _, r := range chars {
			got, err := re.MatchString(string(r))
			if want := goRe.MatchString(string(r)); err != nil || got != want {
				t.Errorf("%s on %q: got %v, %v; want %v", pattern, r, got, err, want)
			}
		}
	}
	for _, pattern := range []string{`[[:foo:]]`, `[[:foo-bar:]]`, `[[:]a[:]]`, `[[:a]b[[:digit:]]`} {
		if _, err := regexp.Compile(pattern); err == nil {
			t.Fatalf("%s compiles in Go", pattern)
		}
		if _, err := Compile(pattern, RE2); err == nil {
			t.Errorf("%s should not compile", pattern)
		}
	}
}

// In RE2 mode with IgnoreCase the word classes must agree with Go's regexp: Go folds the positive class and then complements it, so \W and
// [:^word:] exclude i, I, k, K, s, S, U+017F and U+212A but include U+0130 and
// U+0131.
func TestRE2IgnoreCaseWordClassesMatchGo(t *testing.T) {
	bodies := []string{
		`\w`, `\W`, `[\w]`, `[\W]`, `[^\w]`, `[^\W]`,
		`[[:word:]]`, `[[:^word:]]`, `[^[:word:]]`, `[^[:^word:]]`,
		`[\W\w]`, `[\w\W]`, `[\Wk]`, `[\WI]`, `[^\Wk]`, `[^\WI]`, `[\W\d]`, `[^\W\d]`,
		`[\Wİ]`, `[^\Wı]`, `[a-z\W]`, `[^a-z\W]`, `[[:^word:]k]`, `[\W[:^word:]]`,
		`[\w[:^word:]]`, `[\W[:word:]]`, `[^\W[:^word:]]`,
		`[\WA-\x{FFFF}]`, `[A-\x{FFFF}\W]`, `[^\WA-\x{FFFF}]`, `[\WB-\x{FFFF}]`,
		`[[:^alpha:]]`, `[[:^alnum:]]`, `[[:^upper:]]`, `[[:^lower:]]`, `[[:^punct:]]`, `[[:^xdigit:]]`, `[^[:^alpha:]]`, `[[:^alpha:]k]`,
		// Plain classes, which no longer go through the lowercase mapping.
		`[a-z]`, `[^a-z]`, `[İ]`, `[^ı]`, `[À-ÿ]`, `[Ā-ſ]`, `[ǅ]`, `[ẞ]`, `[Σ]`, `[Ⅰ-Ⅿ]`, `[K]`,
	}
	// All of ASCII, every rune with a simple case folding, and a sample of the
	// rest, including the ends of the code space and of the surrogate gap.
	runes := []rune{0x0130, 0x0131, 0x6F22, 0xD7FF, 0xE000, 0xFFFF, 0x10000, unicode.MaxRune}
	for r := rune(0); r <= unicode.MaxRune; r++ {
		if r >= 0xD800 && r <= 0xDFFF {
			continue
		}
		if r < 0x80 || unicode.SimpleFold(r) != r || r%1021 == 0 {
			runes = append(runes, r)
		}
	}
	for _, withOption := range []bool{false, true} {
		for _, body := range bodies {
			goRe := regexp.MustCompile(`(?i)^(?:` + body + `)$`)
			var re *Regexp
			if withOption {
				re = MustCompile(`^(?:`+body+`)$`, RE2|IgnoreCase)
			} else {
				re = MustCompile(`(?i)^(?:`+body+`)$`, RE2)
			}
			mismatches := 0
			for _, r := range runes {
				in := string(r)
				got, err := re.MatchString(in)
				if err != nil {
					t.Fatalf("%s: %v", body, err)
				}
				if want := goRe.MatchString(in); got != want {
					if mismatches++; mismatches <= 5 {
						t.Errorf("%s (option %v) on %U: got %v, want %v", body, withOption, r, got, want)
					}
				}
			}
		}
	}
}

func TestRE2IgnoreCaseWordClassFolding(t *testing.T) {
	const all = "IiKkSs\u017f\u212a\u0130\u0131"
	tests := []struct {
		pattern, matches string
	}{
		{`\W`, "\u0130\u0131"},
		{`[\W]`, "\u0130\u0131"},
		{`[^\W]`, "IiKkSs\u017f\u212a"},
		{`[[:^word:]]`, "\u0130\u0131"},
		{`[\W\w]`, all},
		{`[\w\W]`, all},
		{`[\W-[\w]]`, "\u0130\u0131"},
		{`[a-z-[\w\W]]`, ""},
		{`[\w\W-[\w]]`, "\u0130\u0131"},
		{`[\w-[\W]]`, "IiKkSs\u017f\u212a"},
		{`[a-z-[\W]]`, "IiKkSs\u017f\u212a"},
		{`[\W-[k]]`, "\u0130\u0131"},
		{`[İ]`, "\u0130"},
		{`[ı]`, "\u0131"},
		{`[\WI]`, "Ii\u0130\u0131"},
	}
	for _, tt := range tests {
		re := MustCompile(`^(?:`+tt.pattern+`)$`, RE2|IgnoreCase)
		for _, r := range all {
			want := false
			for _, m := range tt.matches {
				want = want || m == r
			}
			if got, err := re.MatchString(string(r)); err != nil || got != want {
				t.Errorf("%s on %U: got %v, %v; want %v", tt.pattern, r, got, err, want)
			}
		}
	}
}

func TestRE2IgnoreCaseWordClassInPattern(t *testing.T) {
	tests := []struct {
		pattern, input string
		want           bool
	}{
		{`[\W]x`, "kx", false},
		{`[\W]x`, "\u212ax", false},
		{`[\W]x`, "-x", true},
		{`(?:\W|q)+x`, "s\u017fx", false},
		{`(?:\W|q)+x`, "-q-x", true},
		{`\Wx`, "sx", false},
	}
	for _, tt := range tests {
		re := MustCompile(`(?i)`+tt.pattern, RE2)
		if got, err := re.MatchString(tt.input); err != nil || got != tt.want {
			t.Errorf("%s on %q: got %v, %v; want %v", tt.pattern, tt.input, got, err, tt.want)
		}
	}
}

// A standalone \W has to stay mergeable with the other branches of an
// alternation, otherwise the loop backtracks once per character.
func TestRE2IgnoreCaseWordClassAlternationMerge(t *testing.T) {
	input := strings.Repeat("!", 32768)
	for _, pattern := range []string{`(?i)^(?:\W|q)+$`, `(?i)^(?:q|\W)+$`} {
		re := MustCompile(pattern, RE2)
		if got, err := re.MatchString(input); err != nil || !got {
			t.Errorf("%s: got %v, %v; want true", pattern, got, err)
		}
	}
}

// Without IgnoreCase the word classes stay ASCII only, and when ECMAScript is
// also set its classes take precedence over the RE2 ones.
func TestRE2IgnoreCaseWordClassOptions(t *testing.T) {
	tests := []struct {
		options RegexOptions
		word    string // the runes of all that are word characters
	}{
		{RE2, "kKsSiI"},
		{RE2 | ECMAScript, "kKsSiI"},
		{RE2 | ECMAScript | IgnoreCase, "kKsSiI"},
		{RE2 | ECMAScript | IgnoreCase | Unicode, "kKsSiI\u017f\u212a"},
	}
	const all = "kKsSiI\u017f\u212a\u0130\u0131"
	for _, tt := range tests {
		for _, pattern := range []string{`\w`, `[\w]`, `\W`, `[\W]`} {
			re := MustCompile(`^`+pattern+`$`, tt.options)
			negated := strings.Contains(pattern, "W")
			for _, r := range all {
				want := strings.ContainsRune(tt.word, r) != negated
				if got, err := re.MatchString(string(r)); err != nil || got != want {
					t.Errorf("%s (options %v) on %U: got %v, %v; want %v", pattern, tt.options, r, got, err, want)
				}
			}
		}
	}
}

func BenchmarkRE2WordClassCompile(b *testing.B) {
	for _, pattern := range []string{`\w`, `\W`, `\w+\W+`} {
		b.Run(pattern, func(b *testing.B) {
			b.ReportAllocs()
			for i := 0; i < b.N; i++ {
				if _, err := Compile(pattern, RE2); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func BenchmarkRE2IgnoreCaseWordClassCompile(b *testing.B) {
	for _, pattern := range []string{`(?i)\W`, `(?i)[\W]`, `(?i)[^\w]`, `(?i)[\W\w]`, `(?i)[[:^word:]]`, `(?i)[\WA-\x{FFFF}]`} {
		b.Run(pattern, func(b *testing.B) {
			b.ReportAllocs()
			for i := 0; i < b.N; i++ {
				if _, err := Compile(pattern, RE2); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func TestRE2UngreedyFlag(t *testing.T) {
	for _, tc := range []struct {
		pattern, input, want string
	}{
		{`(?U)a+`, "aaa", "a"},
		{`(?U)a+?`, "aaa", "aaa"},
		{`(?U)a{1,3}`, "aaa", "a"},
		{`(?U)[[:alpha:]]*?`, "abc", "abc"},
		{`(?U)<.*>`, "<a><b>", "<a>"},
		{`(?U:a+)a+`, "aaaa", "aaaa"},
		{`x(?U:a+)`, "xaaa", "xa"},
		{`(?U)x(?-U)a+`, "xaaa", "xaaa"},
		{`(?U)a++`, "aaa", "aaa"}, // possessive stays possessive
	} {
		m, err := MustCompile(tc.pattern, RE2).FindStringMatch(tc.input)
		if err != nil {
			t.Fatalf("%s: %v", tc.pattern, err)
		}
		if m == nil {
			t.Fatalf("%s on %q: no match, want %q", tc.pattern, tc.input, tc.want)
		}
		if got := m.String(); got != tc.want {
			t.Errorf("%s on %q: got %q, want %q", tc.pattern, tc.input, got, tc.want)
		}
	}

	// U is still the Unicode option without RE2 or together with ECMAScript,
	// and lowercase u is never the ungreedy flag.
	for _, tc := range []struct {
		pattern string
		options RegexOptions
	}{
		{`(?U)a+`, None},
		{`(?U)a+`, RE2 | ECMAScript},
		{`(?U:a+)`, RE2 | ECMAScript},
		{`(?u)a+`, RE2},
		{`(?u:a+)`, RE2},
	} {
		m, err := MustCompile(tc.pattern, tc.options).FindStringMatch("aaa")
		if err != nil || m == nil || m.String() != "aaa" {
			t.Errorf("%s with options %#x: got %v, %v", tc.pattern, tc.options, m, err)
		}
	}
}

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

func TestRE2WordBoundaryInvalidRunes(t *testing.T) {
	tests := []struct {
		pattern string
		input   []rune
	}{
		{`^[^\W]+\b`, []rune{'1', -1}},
		{`^[^\D]+\b`, []rune{'1', utf8.MaxRune + 1}},
	}
	for _, tt := range tests {
		re := MustCompile(tt.pattern, RE2)
		if ok, err := re.MatchRunes(tt.input); err != nil || !ok {
			t.Errorf("%q on %v: got %v, %v; want true, nil",
				tt.pattern, tt.input, ok, err)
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

func TestRE2WordBoundaryMatchesGo(t *testing.T) {
	patterns := []string{
		`\b`, `\B`, `a\b`, `a\B`, `\ba`, `\Ba`, `\bk`, `\Bk`, `k\b`, `k\B`, `s\b`, `s\B`,
		`\w+\b`, `\w+\B`, `\d+\b`, `\d+\B`, `é+\b`, `é+\B`, `.\b.`, `.\B.`,
		`(?:\b|x)`, `(?:\B)+`, `\S*\bk`, `\S*\Bk`, `\b(?:ab|cd)`, `\B(?:ab|cd)`, `(?:^|\b)a`, `a+?\b`, `\w+?\b`, `[^\x00-\x7f]+\b`, `[A-Za-z0-9_]+\b`, `\p{L}+\b`, `foo\bbar`, `foo\Bbar`, `[a-z]+\b`, `漢+\b`,
		// Loops over sets, which must only be atomic when \b can't hold inside them.
		`\W+\b`, `\D+\b`, `\s+\b`, `\S+\b`, `[^\w]+\b`, `[^\W]+\b`, `[^\s]+\b`, `[^a]+\b`, `[^\d_]+\b`, "[k\u212a]+\\b", `[[:alpha:]é]+\b`,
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
			goRe := regexp.MustCompile(goPattern)
			re := MustCompile(pattern, options)
			for _, input := range inputs {
				want := goRe.FindAllStringIndex(input, -1)
				got, err := re.FindAllStringIndex(input, -1)
				if err != nil || !slices.EqualFunc(got, want, slices.Equal) {
					t.Errorf("%q options %v on %q: got %v, %v; want %v", pattern, options, input, got, err, want)
				}
			}
		}
	}
}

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

func BenchmarkRE2WordBoundaryCompile(b *testing.B) {
	for _, pattern := range []string{`\p{ASCII_Hex_Digit}+\b`, `\W+\b`, `\p{L}+\b`} {
		b.Run(pattern, func(b *testing.B) {
			b.ReportAllocs()
			for i := 0; i < b.N; i++ {
				if _, err := Compile(pattern, RE2); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func TestUnicodeClassNegationAndAny(t *testing.T) {
	inputs := []string{"", "abc", "日本 x", "123", "αβ γ", "a\nb", "\U0001F600!"}
	for _, pattern := range []string{
		`\p{^L}+`, `\P{^L}+`, `\p{^Greek}+`, `[\p{^L}]+`, `[^\p{^L}]+`, `[\P{^Greek}\d]+`, `(?i)\p{^Lu}+`,
		`\p{Any}+`, `\P{Any}`, `\p{^Any}`, `[\p{Any}]+`, `[^\p{Any}]`, `\p{Any}{2}`,
	} {
		std := regexp.MustCompile(pattern)
		for _, options := range []RegexOptions{None, RE2} {
			re, err := Compile(pattern, options)
			if err != nil {
				t.Errorf("%q options %v: %v", pattern, options, err)
				continue
			}
			for _, input := range inputs {
				var got string
				m, err := re.FindStringMatch(input)
				if m != nil {
					got = m.String()
				}
				if want := std.FindString(input); err != nil || got != want {
					t.Errorf("%q options %v on %q: got %q, %v; want %q", pattern, options, input, got, err, want)
				}
			}
		}
	}

	for _, pattern := range []string{`\p{^}`, `\p{^^L}`, `\p{^L`, `\p{L^}`} {
		if _, err := Compile(pattern, RE2); err == nil {
			t.Errorf("%q should not compile", pattern)
		}
	}
	if _, err := Compile(`\p{^L}`, ECMAScript|Unicode); err == nil {
		t.Error("ECMAScript should not accept a negated property name")
	}
}

func TestRE2CaptureOrderMatchesStdlib(t *testing.T) {
	pattern := `(?<first>this).+?(testing).+?(?<last>stuff)`
	re := MustCompile(pattern, RE2)
	m, err := re.FindStringMatch(`this is a testing stuff`)
	if err != nil {
		t.Fatalf("unexpected match err: %v", err)
	}
	if m == nil {
		t.Fatal("expected match")
	}
	if want, got := []string{"0", "first", "2", "last"}, re.GetGroupNames(); !slices.Equal(want, got) {
		t.Fatalf("group names wanted %v got %v", want, got)
	}
	groups := m.Groups()
	for i, want := range []string{"this is a testing stuff", "this", "testing", "stuff"} {
		if got := groups[i].String(); want != got {
			t.Fatalf("group %d wanted %q got %q", i, want, got)
		}
	}
	if got := re.GroupNumberFromName("first"); got != 1 {
		t.Fatalf("GroupNumberFromName(first) = %d, want 1", got)
	}
	// Numeric backreferences follow the same pattern order in RE2 mode.
	backref := MustCompile(`(?<word>\w+)-(\w+)-\1-\2`, RE2)
	if ok, err := backref.MatchString("abc-def-abc-def"); err != nil || !ok {
		t.Fatalf("backreference match = %v, %v; want true, nil", ok, err)
	}
	if ok, err := backref.MatchString("abc-def-def-abc"); err != nil || ok {
		t.Fatalf("backreference mismatch = %v, %v; want false, nil", ok, err)
	}
}

func TestRE2NumericGroupNamesAreOrdinaryNames(t *testing.T) {
	for _, tt := range []struct {
		pattern string
		names   []string
		groups  []string
	}{
		{`(?<5>a)`, []string{"0", "5"}, []string{"a", "a"}},
		{`(?<2>a)(b)`, []string{"0", "2", ""}, []string{"ab", "a", "b"}},
		{`(?P<2>a)(b)`, []string{"0", "2", ""}, []string{"ab", "a", "b"}},
		{`(?<0>a)`, []string{"", "0"}, []string{"a", "a"}},
		{`(?<01>a)(b)`, []string{"0", "01", "2"}, []string{"ab", "a", "b"}},
	} {
		re := MustCompile(tt.pattern, RE2)
		if got := re.GetGroupNames(); !slices.Equal(tt.names, got) {
			t.Fatalf("%s group names wanted %v got %v", tt.pattern, tt.names, got)
		}
		m, err := re.FindStringMatch("ab")
		if err != nil || m == nil {
			t.Fatalf("%s match = %v, %v", tt.pattern, m, err)
		}
		for i, want := range tt.groups {
			if got := m.Groups()[i].String(); want != got {
				t.Fatalf("%s group %d wanted %q got %q", tt.pattern, i, want, got)
			}
		}
	}
	// Default mode keeps .NET explicit-slot numbering.
	re := MustCompile(`(?<5>a)(b)`)
	if want, got := []string{"0", "1", "5"}, re.GetGroupNames(); !slices.Equal(want, got) {
		t.Fatalf("default group names wanted %v got %v", want, got)
	}
}

func TestRE2ReplacementAndDuplicateNames(t *testing.T) {
	re := MustCompile(`(?<first>a)(b)`, RE2)
	if got, err := re.Replace("ab", "$2$1 ${first} $0", -1, -1); err != nil || got != "ba a ab" {
		t.Fatalf("Replace = %q, %v; want %q, nil", got, err, "ba a ab")
	}
	// Duplicate names keep the .NET shared-slot extension in RE2 mode,
	// unlike Go's regexp, which gives each declaration its own slot.
	dup := MustCompile(`(?<x>a)(b)(?<x>c)`, RE2)
	m, err := dup.FindStringMatch("abc")
	if err != nil || m == nil {
		t.Fatalf("duplicate-name match = %v, %v", m, err)
	}
	if want, got := []string{"0", "x", "2"}, dup.GetGroupNames(); !slices.Equal(want, got) {
		t.Fatalf("duplicate group names wanted %v got %v", want, got)
	}
	if got := m.GroupByName("x"); got == nil || got.String() != "c" || len(got.Captures) != 2 {
		t.Fatalf("duplicate group = %v, want last capture %q with 2 captures", got, "c")
	}
}
