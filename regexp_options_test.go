package regexp2

import (
	"fmt"
	"math/rand"
	"regexp"
	"strings"
	"testing"
	"unicode"
)

func TestIgnoreCase_BackreferenceFolding(t *testing.T) {
	re := MustCompile(`^(s)\1$`, IgnoreCase)
	if got, err := re.MatchString("sſ"); err != nil || !got {
		t.Fatalf("backreference on sſ = %v, %v; want true, nil", got, err)
	}
	for _, options := range []RegexOptions{None, Unicode, RE2, RE2 | Unicode} {
		for _, direction := range []RegexOptions{None, RightToLeft} {
			for _, form := range []struct {
				ltr, rtl   string
				options    RegexOptions
				ignoreCase bool
			}{
				{`^([\s\S]*)#\1$`, `^\1#([\s\S]*)$`, IgnoreCase, true},
				{`^(?<v>[\s\S]*)#\k<v>$`, `^\k<v>#(?<v>[\s\S]*)$`, IgnoreCase, true},
				{`^([\s\S]*)#(?i:\1)$`, `^(?i:\1)#([\s\S]*)$`, None, true},
				{`^(?i:([\s\S]*))#\1$`, `^\1#(?i:([\s\S]*))$`, None, false},
				{`^([\s\S]*)#(?-i:\1)$`, `^(?-i:\1)#([\s\S]*)$`, IgnoreCase, false},
			} {
				pattern := form.ltr
				if direction != 0 {
					pattern = form.rtl
				}
				opts := options | direction | form.options
				re := MustCompile(pattern, opts)
				for _, tc := range []struct {
					a, b string
					fold bool
				}{
					{"s", "ſ", true}, {"Σ", "ς", true}, {"σ", "ς", true},
					{"k", "K", true}, {"ß", "ẞ", true}, {"\u0345", "Ι", true},
					{"\u1f80", "\u1f88", true}, {"𐐀", "𐐨", true},
					{"i", "İ", false}, {"I", "ı", false}, {"ß", "ss", false},
					{"é", "e\u0301", false}, {"KΣs𐐀!", "kςſ𐐨!", true},
					{"KΣs!", "kςſ?", false}, {"s", "ſs", false},
					{"same!", "same!", true}, {"", "", true}, {"s", "", false},
				} {
					want := tc.a == tc.b || form.ignoreCase && tc.fold
					for _, input := range []string{tc.a + "#" + tc.b, tc.b + "#" + tc.a} {
						if got, err := re.MatchString(input); err != nil || got != want {
							t.Errorf("%s options %v on %q = %v, %v; want %v", pattern, opts, input, got, err, want)
						}
					}
				}
			}
		}
	}
}

func TestIgnoreCase_BackreferenceBacktracking(t *testing.T) {
	for _, tc := range []struct{ pattern, input, capture string }{
		{`^(s)\1+$`, "sſS", "s"},
		{`^(.+)\1$`, "sΣſς", "sΣ"},
		{`^(.+?)\1$`, "sΣſς", "sΣ"},
		{`^(sΣ)(?:\1x|\1y)$`, "sΣſςy", "sΣ"},
		{`^(sΣ)(?:\1|ſσ?)$`, "sΣſ", "sΣ"},
	} {
		re := MustCompile(tc.pattern, IgnoreCase)
		m, err := re.FindStringMatch(tc.input)
		if err != nil || m == nil {
			t.Fatalf("%s on %q = %v, %v; want a match", tc.pattern, tc.input, m, err)
		}
		if m.String() != tc.input || m.GroupByNumber(1).String() != tc.capture {
			t.Errorf("%s on %q: match %q, capture %q; want capture %q", tc.pattern, tc.input, m.String(), m.GroupByNumber(1).String(), tc.capture)
		}
	}
}

func TestIgnoreCase_Simple(t *testing.T) {
	r := MustCompile("aaamatch thisbbb", IgnoreCase)
	m, err := r.FindStringMatch("AaAMatch thisBBb")
	if err != nil {
		t.Fatalf("unexpected error: %v", err)
	}
	if m == nil {
		t.Fatalf("no match when one was expected")
	}
	if want, got := "AaAMatch thisBBb", m.String(); want != got {
		t.Fatalf("group 0 wanted '%v', got '%v'", want, got)
	}
}

func TestIgnoreCase_Inline(t *testing.T) {
	r := MustCompile("aaa(?i:match this)bbb")
	m, err := r.FindStringMatch("aaaMaTcH ThIsbbb")
	if err != nil {
		t.Fatalf("unexpected error: %v", err)
	}
	if m == nil {
		t.Fatalf("no match when one was expected")
	}
	if want, got := "aaaMaTcH ThIsbbb", m.String(); want != got {
		t.Fatalf("group 0 wanted '%v', got '%v'", want, got)
	}
}

func TestIgnoreCase_Revert(t *testing.T) {

	r := MustCompile("aaa(?-i:match this)bbb", IgnoreCase)
	m, err := r.FindStringMatch("AaAMatch thisBBb")
	if err != nil {
		t.Fatalf("unexpected error: %v", err)
	}
	if m != nil {
		t.Fatalf("had a match but expected no match")
	}
}

func TestIgnoreCase_NonECMAScriptModeIsolation(t *testing.T) {
	// Default mode combines Go's simple folding with Unicode word classes.
	// ECMAScript's legacy folding and ASCII word rules must not leak into it,
	// including when the Unicode option is set on its own.
	for _, options := range []RegexOptions{
		IgnoreCase, IgnoreCase | Unicode,
		IgnoreCase | RightToLeft, IgnoreCase | Unicode | RightToLeft,
	} {
		for _, tc := range []struct{ pattern, matches, misses string }{
			{`k`, "kK\u212a", "s"},
			{`[a-z]`, "kK\u212a\u017f", "!"},
			{`Σ`, "Σσς", "s"},
			{`[Σ]`, "Σσς", "s"},
			{`\u212a`, "kK\u212a", "s"},
			{`[\u212a]`, "kK\u212a", "s"},
			{`[\u1f80]`, "\u1f80\u1f88", "a"},
			{`\w`, "IiK\u212aéα\u0130\u0131\u017f", "!"},
			{`[\w]`, "IiK\u212aéα\u0130\u0131\u017f", "!"},
			{`\W`, "!", "IiK\u212aéα\u0130\u0131\u017f"},
			{`[\W]`, "!", "IiK\u212aéα\u0130\u0131\u017f"},
			{`[^\W]`, "IiK\u212aéα\u0130\u0131\u017f", "!"},
		} {
			re := MustCompile(`^(?:`+tc.pattern+`)$`, options)
			for _, inputs := range []struct {
				chars string
				want  bool
			}{{tc.matches, true}, {tc.misses, false}} {
				for _, r := range inputs.chars {
					if got, err := re.MatchString(string(r)); err != nil || got != inputs.want {
						t.Errorf("%s options %v on %U = %v, %v; want %v", tc.pattern, options, r, got, err, inputs.want)
					}
				}
			}
		}
	}
}

func TestInlineOptions_ConditionalBranches(t *testing.T) {
	for _, tc := range []struct{ pattern, input, want string }{
		{`(?(cat)(?i)CAT|dog)`, "cat", "cat"},
		{`(?(cat)cat|(?i)dog)`, "DOG", "DOG"},
		{`(?(cat)(?i:CAT)|dog)`, "cat", "cat"},
		{`(?(cat)cat|(?i:dog))`, "DOG", "DOG"},
		{`(?(?=cat)(?i)CAT|dog)`, "cat", "cat"},
		{`(?(?!cat)(?i:DOG)|cat)`, "dog", "dog"},
		{`(?(?<=x)(?i:CAT)|dog)`, "xcat", "cat"},
		{`(?(?=c)(?s:c.t)|c.g)`, "c\nt", "c\nt"},
		{`(?(?=cat)(?i-s:C.T)|dog)`, "cat", "cat"},
		{`(?(?=cat)(?x) c a t |dog)`, "cat", "cat"},
		{`(?(?=c)(?(?=ca)(?i:CAT)|cog)|dog)`, "cat", "cat"},
		{`(cat)?(?(1)(?i)dog|pig)`, "catDOG", "catDOG"},
		// The options end with the conditional.
		{`(?(cat)(?i)CAT|dog)s`, "catS cats", "cats"},
	} {
		re, err := Compile(tc.pattern)
		if err != nil {
			t.Errorf("%s: %v", tc.pattern, err)
			continue
		}
		m, err := re.FindStringMatch(tc.input)
		if err != nil || m == nil || m.String() != tc.want {
			t.Errorf("%s on %q = %v, %v; want %q", tc.pattern, tc.input, m, err, tc.want)
		}
	}

	// A group with options still can't be the condition itself.
	for _, pattern := range []string{`(?(?i)yes|no)`, `(?(?i:yes)yes|no)`} {
		if _, err := Compile(pattern); err == nil {
			t.Errorf("%s compiled; want an error", pattern)
		}
	}
}

func TestIgnoreCase_ClassSubtraction(t *testing.T) {
	for _, tc := range []struct{ pattern, input, want string }{
		{`(?i)[a-z-[b]]+`, "Bac", "ac"},
		{`(?i)[a-z-[B]]+`, "bac", "ac"},
		{`(?i)[^a-[b]]+`, "aBc", "c"},
		{`(?i)[a-z-[^b]]+`, "aBc", "B"},
		{`(?i)[a-z-[a-c-[b]]]+`, "ABcd", "B"},
		{`(?i)[\s\S-[b]]+`, "Bac", "ac"},
		// Simple folding maps the Kelvin sign to k, but U+0130 to nothing.
		{`(?i)[a-z-[\u212a]]+`, "jkK\u212a", "j"},
		{`(?i)[a-z-[\u0130]]+`, "iI", "iI"},
		{`(?i)[a-z-[\u0100-\u0140]]+`, "iI", "iI"},
		// The leading set has to leave out both cases too.
		{`(?i)(?(x)y*|[a-z-[b]])a`, "Baya", "ya"},
		{`[a-z-[b]]+`, "Bac", "ac"},
	} {
		m, err := MustCompile(tc.pattern).FindStringMatch(tc.input)
		if err != nil || m == nil || m.String() != tc.want {
			t.Errorf("%s on %q = %v, %v; want %q", tc.pattern, tc.input, m, err, tc.want)
		}
	}
}

// foldTestRunes returns ASCII, every rune with a simple case folding, their
// neighbors, and U+0130 and U+0131, which have none.
func foldTestRunes() []rune {
	runes := []rune{0x0130, 0x0131}
	folds := func(r rune) bool { return unicode.SimpleFold(r) != r }
	for r := rune(0); r < 0x1F000; r++ {
		if r < 0x80 || (r < 0xD800 || r > 0xDFFF) && (folds(r-1) || folds(r) || folds(r+1)) {
			runes = append(runes, r)
		}
	}
	return runes
}

// randomFoldClass returns the inside of a character class made of single runes
// and ranges from the blocks that have letters with case.
func randomFoldClass(rnd *rand.Rand) string {
	blocks := []struct{ first, last rune }{
		{0x20, 0x7F}, {0xA0, 0x24F}, {0x250, 0x2AF}, {0x340, 0x52F}, {0x530, 0x58F}, {0x10A0, 0x10FF},
		{0x13A0, 0x13FD}, {0x1C80, 0x1CBF}, {0x1D79, 0x1FFF}, {0x2100, 0x218F}, {0x24B0, 0x24EF},
		{0x2C00, 0x2D2F}, {0xA640, 0xA7FF}, {0xAB50, 0xABBF}, {0xFB00, 0xFB06}, {0xFF20, 0xFF5F},
		{0x10400, 0x105BF}, {0x10C80, 0x10CFF}, {0x118A0, 0x118DF}, {0x16E40, 0x16E7F}, {0x1E900, 0x1E943},
	}
	var b strings.Builder
	if rnd.Intn(3) == 0 {
		b.WriteByte('^')
	}
	for range 1 + rnd.Intn(4) {
		block := blocks[rnd.Intn(len(blocks))]
		first := block.first + rnd.Int31n(block.last-block.first+1)
		fmt.Fprintf(&b, `\x{%X}`, first)
		switch rnd.Intn(8) {
		case 0, 1, 2:
			fmt.Fprintf(&b, `-\x{%X}`, first+rnd.Int31n(4))
		case 3, 4:
			fmt.Fprintf(&b, `-\x{%X}`, first+rnd.Int31n(0x60))
		case 5:
			fmt.Fprintf(&b, `-\x{%X}`, first+rnd.Int31n(0x3000))
		}
	}
	return b.String()
}

func TestIgnoreCase_ClassMatchesGo(t *testing.T) {
	bodies := []string{
		`İ`, `^İ`, `ı`, `Ö-Ø`, `^Ö-Ø`, `×`, `÷`, `K`, `k`, `ſ`, `ß`, `ẞ`, `Σ`, `ς`, `Ω`, `Å`, `µ`, `ǅ`, `^ǅ`, `Ǆ-ǆ`,
		`Ⅰ-Ⅿ`, `Ⓐ-ⓐ`, `Ⴀ-Ⴥ`, `Ꭰ-Ꮿ`, `ﬅ`, `Ā-ſ`, `^Ā-ſ`, `A-Z`, `^A-Z`, `\x{0}-\x{FFFF}`,
	}
	rnd := rand.New(rand.NewSource(1))
	for range 50 {
		bodies = append(bodies, randomFoldClass(rnd))
	}
	runes := foldTestRunes()
	for i, body := range bodies {
		inner := bodies[rnd.Intn(len(bodies))]
		goRe, goInner := regexp.MustCompile(`(?i)^[`+body+`]$`), regexp.MustCompile(`(?i)^[`+inner+`]$`)
		for _, options := range []RegexOptions{None, RE2} {
			re := MustCompile(`(?i)^[`+body+`]$`, options)
			sub := MustCompile(`(?i)^[`+body+`-[`+inner+`]]$`, options)
			mismatches := 0
			for _, r := range runes {
				in := string(r)
				want := goRe.MatchString(in)
				if got, err := re.MatchString(in); err != nil || got != want {
					mismatches++
					t.Errorf("%d: %s (%v) on %U = %v, %v; want %v", i, re, options, r, got, err, want)
				}
				want = want && !goInner.MatchString(in)
				if got, err := sub.MatchString(in); err != nil || got != want {
					mismatches++
					t.Errorf("%d: %s (%v) on %U = %v, %v; want %v", i, sub, options, r, got, err, want)
				}
				if mismatches > 5 {
					break
				}
			}
		}
	}
}

// TestIgnoreCase_SingleCharacterMatchesGo checks every rune with a simple case
// folding outside of a class, written as itself and as an escape.
func TestIgnoreCase_SingleCharacterMatchesGo(t *testing.T) {
	for _, r := range foldTestRunes() {
		escaped := fmt.Sprintf(`\x{%X}`, r)
		inputs := []rune{r - 1, r, r + 1, unicode.ToLower(r), unicode.ToUpper(r), unicode.ToTitle(r)}
		for f := unicode.SimpleFold(r); f != r; f = unicode.SimpleFold(f) {
			inputs = append(inputs, f)
		}
		goRe := regexp.MustCompile(`(?i)^` + escaped + `$`)
		for _, options := range []RegexOptions{None, RE2} {
			for _, char := range []string{escaped, Escape(string(r))} {
				for _, pattern := range []string{`(?i)^` + char + `$`, `(?i)^` + char + `+$`, `(?i)^(?:1` + char + `|` + char + `)$`} {
					re := MustCompile(pattern, options)
					for _, in := range inputs {
						if in < 0 || in >= 0xD800 && in <= 0xDFFF {
							continue
						}
						got, err := re.MatchString(string(in))
						if err != nil {
							t.Fatal(err)
						}
						if want := goRe.MatchString(string(in)); got != want {
							t.Errorf("%s with options %v on %q = %v, want %v", pattern, options, in, got, want)
						}
					}
				}
			}
		}
	}
}

func TestIgnoreCase_ClassMinusItself(t *testing.T) {
	bodies := []string{
		`\u0130`, `^\u0130`, `Ö-Ø`, `^Ö-Ø`, `a-z`, `^a-z`, `Kß`, `^Kß`, `\w`, `^\w`, `\WK`, `\p{Lu}`, `^\p{Lu}`, `\P{Lu}İ`,
		`\p{Greek}µ`, `\d\s_`, `\s\S`, `\u0000-\uFFFF`, `^\u0000-\uFFFF`,
	}
	rnd := rand.New(rand.NewSource(2))
	for range 100 {
		bodies = append(bodies, randomFoldClass(rnd))
	}
	runes := foldTestRunes()
	for i, body := range bodies {
		for _, options := range []RegexOptions{None, IgnoreCase, RE2, RE2 | IgnoreCase} {
			re := MustCompile(`^[`+body+`-[`+body+`]]$`, options)
			for _, r := range runes {
				if got, err := re.MatchString(string(r)); err != nil || got {
					t.Errorf("%d: %s (%v) on %U = %v, %v; want no match", i, re, options, r, got, err)
					break
				}
			}
		}
	}
}

func nestedSubtraction(depth int) string {
	return "(?i)" + strings.Repeat("[a-z-", depth) + "[b]" + strings.Repeat("]", depth)
}

func TestIgnoreCase_NestedClassSubtraction(t *testing.T) {
	for _, options := range []RegexOptions{None, RE2} {
		for depth := 1; depth <= 9; depth++ {
			re := MustCompile(nestedSubtraction(depth), options)
			// [a-z-[b]] is every letter but b, and subtracting that leaves b.
			want := "aAcCkK\u212asS\u017fzZ"
			if depth%2 == 0 {
				want = "bB"
			}
			got := ""
			for _, r := range "aAbBcCkK\u212asS\u017fzZ\u0130\u01310 " {
				if ok, err := re.MatchString(string(r)); err != nil {
					t.Fatal(err)
				} else if ok {
					got += string(r)
				}
			}
			if got != want {
				t.Errorf("depth %d (%v) matches %q, want %q", depth, options, got, want)
			}
		}
	}
}

func TestIgnoreCase_NestedClassSubtractionAllocs(t *testing.T) {
	if raceDetectorEnabled {
		t.Skip("AllocsPerRun is inflated by the race detector")
	}
	// Every class is folded once, so twice the depth is about twice the work.
	for _, options := range []RegexOptions{None, RE2} {
		allocs := func(depth int) float64 {
			pattern := nestedSubtraction(depth)
			return testing.AllocsPerRun(5, func() { MustCompile(pattern, options) })
		}
		if a, b := allocs(32), allocs(64); b > 2.5*a {
			t.Errorf("options %v: %v allocations for 32 nested classes, %v for 64", options, a, b)
		}
	}
}
