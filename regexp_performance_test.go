package regexp2

import (
	"fmt"
	"strings"
	"testing"
	"time"
)

func BenchmarkLiteral(b *testing.B) {
	x := strings.Repeat("x", 50) + "y"
	b.StopTimer()
	re := MustCompile("y")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkNotLiteral(b *testing.B) {
	x := strings.Repeat("x", 50) + "y"
	b.StopTimer()
	re := MustCompile(".y")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkMatchClass(b *testing.B) {
	b.StopTimer()
	x := strings.Repeat("xxxx", 20) + "w"
	re := MustCompile("[abcdw]")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}

	}
}

func BenchmarkMatchClass_InRange(b *testing.B) {
	b.StopTimer()
	// 'b' is between 'a' and 'c', so the charclass
	// range checking is no help here.
	x := strings.Repeat("bbbb", 20) + "c"
	re := MustCompile("[ac]")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkCategoryMatch(b *testing.B) {
	for _, tc := range []struct {
		name, pattern, text string
	}{
		{"LetterUnicode", `^\p{L}+$`, "é界Σ"},
		{"DigitUnicode", `^\d+$`, "١٢٣"},
		{"GreekUnicode", `^\p{Greek}+$`, "αβγ"},
		{"EmojiUnicode", `^\p{Emoji}+$`, "😀😃😄"},
		{"UnionUnicode", `^[\p{Lu}\p{Ll}\p{Nd}]+$`, "١٢٣"},
		{"NegatedUnicode", `^\P{Nd}+$`, "é界Σ"},
		// Controls for compiled ASCII bitmaps, special categories, and literals.
		{"DigitASCII", `^\d+$`, "123"},
		{"WordUnicode", `^\w+$`, "é界Σ"},
		{"LiteralASCII", `^a+$`, "aaa"},
	} {
		b.Run(tc.name, func(b *testing.B) {
			re := MustCompile(tc.pattern)
			input := []rune(strings.Repeat(tc.text, 1024))
			// Warm the runner and exclude compilation and input conversion.
			if ok, err := re.MatchRunes(input); err != nil || !ok {
				b.Fatalf("MatchRunes = %v, %v; want true, nil", ok, err)
			}
			b.ReportAllocs()
			for b.Loop() {
				if ok, err := re.MatchRunes(input); err != nil || !ok {
					b.Fatalf("MatchRunes = %v, %v; want true, nil", ok, err)
				}
			}
		})
	}
}

// BenchmarkWideUnicodeRangeCaseInsensitiveCompile is an end-to-end benchmark
// of compiling a real, user-writable case-insensitive pattern whose bracket
// expression spans a wide explicit Unicode range — e.g. "every printable
// code point except a few ASCII punctuation characters", a shape that shows
// up in real CSS/JS selectors (go-webengine/engine#452). Unlike a negated
// single literal such as `[^A]` (which the parser keeps as a one-rune
// CharSet plus a negate flag, never a materialized wide range — see
// addUnitNotone / nodeWithCaseConversion in syntax/parser.go), an explicit
// multi-character bracket range like this one reaches
// CharSet.addCaseEquivalences with the full wide range while it is parsed
// (scanCharSet), so this is the benchmark that demonstrates the real,
// end-to-end effect of clipping that loop to [minFold, maxFold]
// (syntax/charclass.go) rather than measuring the helper in isolation.
func BenchmarkWideUnicodeRangeCaseInsensitiveCompile(b *testing.B) {
	for _, tc := range []struct{ name, pattern string }{
		{"ExplicitWideRange", `(?i)[\x{30}-\x{10FFFF}]`},
		{"NegatedSingleLiteral", `(?i)[^A]`}, // for comparison: stays cheap regardless of this loop
		{"SubtractedWideRange", `(?i)[\s\S-[\u0000-\uFFFF]]`},
	} {
		b.Run(tc.name, func(b *testing.B) {
			MustCompile(tc.pattern)
			b.ReportAllocs()
			for b.Loop() {
				if _, err := Compile(tc.pattern); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func BenchmarkNestedSubtractionCaseInsensitiveCompile(b *testing.B) {
	for _, depth := range []int{8, 16, 32, 64} {
		pattern := nestedSubtraction(depth)
		b.Run(fmt.Sprintf("Depth%d", depth), func(b *testing.B) {
			b.ReportAllocs()
			for b.Loop() {
				if _, err := Compile(pattern, RE2); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

func BenchmarkCategoryCompile(b *testing.B) {
	for _, tc := range []struct{ name, pattern string }{
		{"Literal", `hello`},
		{"Digit", `^\d+$`},
		{"Letter", `^\p{L}+$`},
		{"Alias", `^\p{gcb=Extend}+$`},
	} {
		b.Run(tc.name, func(b *testing.B) {
			// This measures warm compilation. Use testdata/categorybench for
			// package initialization and the first compile in a fresh process.
			MustCompile(tc.pattern)
			b.ReportAllocs()
			for b.Loop() {
				if _, err := Compile(tc.pattern); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}

/*
func BenchmarkReplaceAll(b *testing.B) {

	x := "abcdefghijklmnopqrstuvwxyz"
	b.StopTimer()
	re := MustCompile("[cjrw]", 0)
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		re.ReplaceAllString(x, "")
	}

}
*/
func BenchmarkAnchoredLiteralShortNonMatch(b *testing.B) {
	b.StopTimer()
	x := "abcdefghijklmnopqrstuvwxyz"
	re := MustCompile("^zbc(d|e)")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); m || err != nil {
			b.Fatalf("unexpected match or error! %v", err)
		}
	}
}

func BenchmarkAnchoredLiteralLongNonMatch(b *testing.B) {
	b.StopTimer()

	data := "abcdefghijklmnopqrstuvwxyz"
	x := make([]rune, 32768*len(data))
	for i := 0; i < 32768; /*(2^15)*/ i++ {
		for j := 0; j < len(data); j++ {
			x[i*len(data)+j] = rune(data[j])
		}
	}

	re := MustCompile("^zbc(d|e)")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchRunes(x); m || err != nil {
			b.Fatalf("unexpected match or error! %v", err)
		}
	}
}

func BenchmarkAnchoredShortMatch(b *testing.B) {
	b.StopTimer()
	x := "abcdefghijklmnopqrstuvwxyz"
	re := MustCompile("^.bc(d|e)")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkAnchoredLongMatch(b *testing.B) {
	b.StopTimer()
	data := "abcdefghijklmnopqrstuvwxyz"
	x := make([]rune, 32768*len(data))
	for i := 0; i < 32768; /*(2^15)*/ i++ {
		for j := 0; j < len(data); j++ {
			x[i*len(data)+j] = rune(data[j])
		}
	}

	re := MustCompile("^.bc(d|e)")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchRunes(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkOnePassShortA(b *testing.B) {
	b.StopTimer()
	x := "abcddddddeeeededd"
	re := MustCompile("^.bc(d|e)*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkNotOnePassShortA(b *testing.B) {
	b.StopTimer()
	x := "abcddddddeeeededd"
	re := MustCompile(".bc(d|e)*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkOnePassShortB(b *testing.B) {
	b.StopTimer()
	x := "abcddddddeeeededd"
	re := MustCompile("^.bc(?:d|e)*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkNotOnePassShortB(b *testing.B) {
	b.StopTimer()
	x := "abcddddddeeeededd"
	re := MustCompile(".bc(?:d|e)*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkOnePassLongPrefix(b *testing.B) {
	b.StopTimer()
	x := "abcdefghijklmnopqrstuvwxyz"
	re := MustCompile("^abcdefghijklmnopqrstuvwxyz.*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkOnePassLongNotPrefix(b *testing.B) {
	b.StopTimer()
	x := "abcdefghijklmnopqrstuvwxyz"
	re := MustCompile("^.bcdefghijklmnopqrstuvwxyz.*$")
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := re.MatchString(x); !m || err != nil {
			b.Fatalf("no match or error! %v", err)
		}
	}
}

func BenchmarkDisjointAlternationDispatch(b *testing.B) {
	re := MustCompile(`\A(?:ABCD|CDEF|EFGH|GHIJ|IJKL|KLMN|MNOP|OPQR|QRST|STUV|UVWX|WXYZ)\z`)
	for _, tt := range []struct {
		name  string
		input string
		want  bool
	}{
		{"first", "ABCD", true},
		{"middle", "MNOP", true},
		{"last", "WXYZ", true},
		{"miss", "YZZZ", false},
	} {
		b.Run(tt.name, func(b *testing.B) {
			b.ReportAllocs()
			for i := 0; i < b.N; i++ {
				if got, err := re.MatchString(tt.input); err != nil || got != tt.want {
					b.Fatal(got, err)
				}
			}
		})
	}
}

func BenchmarkUnicodeNewlineDispatch(b *testing.B) {
	re := MustCompile(`\A(?:\R)+\z`)
	input := strings.Repeat("\r\n\u2028\n", 100)
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if got, err := re.MatchString(input); err != nil || !got {
			b.Fatal(got, err)
		}
	}
}

func BenchmarkDisjointAlternationDispatchLoop(b *testing.B) {
	re := MustCompile(`\A(?:AX|CY|EZ|GA|IB|KC|MD|OE|QF|SG|UH|WI)+\z`)
	input := strings.Repeat("WI", 256)
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if got, err := re.MatchString(input); err != nil || !got {
			b.Fatal(got, err)
		}
	}
}

var text []rune

func makeText(n int) []rune {
	if len(text) >= n {
		return text[:n]
	}
	text = make([]rune, n)
	x := ^uint32(0)
	for i := range text {
		x += x
		x ^= 1
		if int32(x) < 0 {
			x ^= 0x88888eef
		}
		if x%31 == 0 {
			text[i] = '\n'
		} else {
			text[i] = rune(x%(0x7E+1-0x20) + 0x20)
		}
	}
	return text
}

func benchmark(b *testing.B, re string, n int) {
	r := MustCompile(re)
	t := makeText(n)
	b.ResetTimer()
	b.SetBytes(int64(n))
	for i := 0; i < b.N; i++ {
		if m, err := r.MatchRunes(t); m {
			b.Fatal("match!")
		} else if err != nil {
			b.Fatalf("Err %v", err)
		}
	}
}

const (
	easy0  = "ABCDEFGHIJKLMNOPQRSTUVWXYZ$"
	easy1  = "A[AB]B[BC]C[CD]D[DE]E[EF]F[FG]G[GH]H[HI]I[IJ]J$"
	medium = "[XYZ]ABCDEFGHIJKLMNOPQRSTUVWXYZ$"
	hard   = "[ -~]*ABCDEFGHIJKLMNOPQRSTUVWXYZ$"
	hard1  = "ABCD|CDEF|EFGH|GHIJ|IJKL|KLMN|MNOP|OPQR|QRST|STUV|UVWX|WXYZ"
	parens = "([ -~])*(A)(B)(C)(D)(E)(F)(G)(H)(I)(J)(K)(L)(M)" +
		"(N)(O)(P)(Q)(R)(S)(T)(U)(V)(W)(X)(Y)(Z)$"
)

func BenchmarkMatchEasy0_32(b *testing.B)   { benchmark(b, easy0, 32<<0) }
func BenchmarkMatchEasy0_1K(b *testing.B)   { benchmark(b, easy0, 1<<10) }
func BenchmarkMatchEasy0_32K(b *testing.B)  { benchmark(b, easy0, 32<<10) }
func BenchmarkMatchEasy0_1M(b *testing.B)   { benchmark(b, easy0, 1<<20) }
func BenchmarkMatchEasy0_32M(b *testing.B)  { benchmark(b, easy0, 32<<20) }
func BenchmarkMatchEasy1_32(b *testing.B)   { benchmark(b, easy1, 32<<0) }
func BenchmarkMatchEasy1_1K(b *testing.B)   { benchmark(b, easy1, 1<<10) }
func BenchmarkMatchEasy1_32K(b *testing.B)  { benchmark(b, easy1, 32<<10) }
func BenchmarkMatchEasy1_1M(b *testing.B)   { benchmark(b, easy1, 1<<20) }
func BenchmarkMatchEasy1_32M(b *testing.B)  { benchmark(b, easy1, 32<<20) }
func BenchmarkMatchMedium_32(b *testing.B)  { benchmark(b, medium, 32<<0) }
func BenchmarkMatchMedium_1K(b *testing.B)  { benchmark(b, medium, 1<<10) }
func BenchmarkMatchMedium_32K(b *testing.B) { benchmark(b, medium, 32<<10) }
func BenchmarkMatchMedium_1M(b *testing.B)  { benchmark(b, medium, 1<<20) }
func BenchmarkMatchMedium_32M(b *testing.B) { benchmark(b, medium, 32<<20) }
func BenchmarkMatchHard_32(b *testing.B)    { benchmark(b, hard, 32<<0) }
func BenchmarkMatchHard_1K(b *testing.B)    { benchmark(b, hard, 1<<10) }
func BenchmarkMatchHard_32K(b *testing.B)   { benchmark(b, hard, 32<<10) }
func BenchmarkMatchHard_1M(b *testing.B)    { benchmark(b, hard, 1<<20) }
func BenchmarkMatchHard_32M(b *testing.B)   { benchmark(b, hard, 32<<20) }
func BenchmarkMatchHard1_32(b *testing.B)   { benchmark(b, hard1, 32<<0) }
func BenchmarkMatchHard1_1K(b *testing.B)   { benchmark(b, hard1, 1<<10) }
func BenchmarkMatchHard1_32K(b *testing.B)  { benchmark(b, hard1, 32<<10) }
func BenchmarkMatchHard1_1M(b *testing.B)   { benchmark(b, hard1, 1<<20) }
func BenchmarkMatchHard1_32M(b *testing.B)  { benchmark(b, hard1, 32<<20) }

func BenchmarkMatchLeadingPrefixesRunes_32K(b *testing.B) {
	r := MustCompile("apple|tiger", OptionIsCodeGen())
	t := []rune(strings.Repeat("zzzzzzzzzzzzzzzz", 2048))
	b.ResetTimer()
	b.SetBytes(int64(len(t)))
	for i := 0; i < b.N; i++ {
		if m, err := r.MatchRunes(t); m {
			b.Fatal("match!")
		} else if err != nil {
			b.Fatalf("Err %v", err)
		}
	}
}

func BenchmarkFindLeadingStringsLeftToRight(b *testing.B) {
	prefixRunes := [][]rune{[]rune("apple"), []rune("tiger")}
	t := []rune(strings.Repeat("zzzzzzzzzzzzzzzz", 2048))

	b.Run("precomputed_runes", func(b *testing.B) {
		runner := &Runner{Runtext: t, Runtextend: len(t)}
		b.SetBytes(int64(len(t)))
		for i := 0; i < b.N; i++ {
			runner.Runtextpos = 0
			if findLeadingStringsLeftToRight(runner, prefixRunes, []rune{'a', 't'}, nil, false) {
				b.Fatal("match!")
			}
		}
	})
}

func BenchmarkQuickCaptureElision(b *testing.B) {
	r := MustCompile(`^(z)*$`)
	t := []rune(strings.Repeat("z", 4<<10))
	b.SetBytes(int64(len(t)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchRunes(t); !ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkMatchStringLeadingSetMiss32K(b *testing.B) {
	r := MustCompile(`[a-q]`)
	input := strings.Repeat("z", 32<<10)
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchString(input); ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkMatchStringLeadingLiteralMiss32K(b *testing.B) {
	r := MustCompile(`needle`)
	input := strings.Repeat("z", 32<<10)
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchString(input); ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkMatchStringLeadingLiteralLateHit32K(b *testing.B) {
	r := MustCompile(`needle`)
	input := strings.Repeat("z", 32<<10) + "needle"
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchString(input); !ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkFindStringMatchLeadingLiteralLateHit32K(b *testing.B) {
	r := MustCompile(`needle`)
	input := strings.Repeat("z", 32<<10) + "needle"
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		m, err := r.FindStringMatch(input)
		if err != nil || m == nil || m.String() != "needle" {
			b.Fatal(m, err)
		}
	}
}

func BenchmarkMatchStringLeadingStringsMiss32K(b *testing.B) {
	r := MustCompile(`apple|tiger`)
	input := strings.Repeat("z", 32<<10)
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchString(input); ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkMatchRunesLeadingLiteralMiss32K(b *testing.B) {
	r := MustCompile(`needle`)
	input := []rune(strings.Repeat("z", 32<<10))
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchRunes(input); ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

func BenchmarkMatchRunesLeadingSetMiss32K(b *testing.B) {
	r := MustCompile(`[a-q]`)
	input := []rune(strings.Repeat("z", 32<<10))
	b.SetBytes(int64(len(input)))
	b.ReportAllocs()
	for i := 0; i < b.N; i++ {
		if ok, err := r.MatchRunes(input); ok || err != nil {
			b.Fatal(ok, err)
		}
	}
}

// TestProgramTooLongForBacktrack tests that a regex which is too long
// for the backtracker still executes properly.
func TestProgramTooLongForBacktrack(t *testing.T) {
	longRegex := MustCompile(`(one|two|three|four|five|six|seven|eight|nine|ten|eleven|twelve|thirteen|fourteen|fifteen|sixteen|seventeen|eighteen|nineteen|twenty|twentyone|twentytwo|twentythree|twentyfour|twentyfive|twentysix|twentyseven|twentyeight|twentynine|thirty|thirtyone|thirtytwo|thirtythree|thirtyfour|thirtyfive|thirtysix|thirtyseven|thirtyeight|thirtynine|forty|fortyone|fortytwo|fortythree|fortyfour|fortyfive|fortysix|fortyseven|fortyeight|fortynine|fifty|fiftyone|fiftytwo|fiftythree|fiftyfour|fiftyfive|fiftysix|fiftyseven|fiftyeight|fiftynine|sixty|sixtyone|sixtytwo|sixtythree|sixtyfour|sixtyfive|sixtysix|sixtyseven|sixtyeight|sixtynine|seventy|seventyone|seventytwo|seventythree|seventyfour|seventyfive|seventysix|seventyseven|seventyeight|seventynine|eighty|eightyone|eightytwo|eightythree|eightyfour|eightyfive|eightysix|eightyseven|eightyeight|eightynine|ninety|ninetyone|ninetytwo|ninetythree|ninetyfour|ninetyfive|ninetysix|ninetyseven|ninetyeight|ninetynine|onehundred)`)

	if m, err := longRegex.MatchString("two"); !m {
		t.Errorf("longRegex.MatchString(\"two\") was false, want true")
	} else if err != nil {
		t.Errorf("Error: %v", err)
	}
	if m, err := longRegex.MatchString("xxx"); m {
		t.Errorf("longRegex.MatchString(\"xxx\") was true, want false")
	} else if err != nil {
		t.Errorf("Error: %v", err)
	}
}

func BenchmarkLeading(b *testing.B) {
	b.StopTimer()
	r := MustCompile("[a-q][^u-z]{13}x")
	inp := makeText(1000000)
	b.StartTimer()
	for i := 0; i < b.N; i++ {
		if m, err := r.MatchRunes(inp); !m {
			b.Errorf("Expected match")
		} else if err != nil {
			b.Errorf("Error: %v", err)
		}
	}
}

func BenchmarkShortSearch(b *testing.B) {
	// set to default check period for benchmarking purposes
	// unit tests tend to send this low
	SetTimeoutCheckPeriod(DefaultClockPeriod)
	type benchmark struct {
		name     string
		parallel bool // Run in parallel?
		timeout  time.Duration
		increase time.Duration // timeout increase per match
	}
	for _, mode := range []benchmark{
		{"serial-no-timeout", false, DefaultMatchTimeout, 0},
		{"serial-fixed-timeout", false, time.Second, 0},
		{"serial-increasing-timeout", false, time.Second, time.Second},
		{"parallel-no-timeout", true, DefaultMatchTimeout, 0},
		{"parallel-fixed-timeout", true, time.Second, 0},
		{"parallel-increasing-timeout", true, time.Second, time.Second},
	} {
		b.Run(mode.name, func(b *testing.B) {
			t := makeText(100)
			b.SetBytes(int64(len(t)))
			matchOnce := func(r *Regexp) {
				if m, err := r.MatchRunes(t); m {
					b.Fatal("match!")
				} else if err != nil {
					b.Fatalf("Err %v", err)
				}
			}

			if !mode.parallel {
				r := MustCompile(easy0)
				r.MatchTimeout = mode.timeout
				for i := 0; i < b.N; i++ {
					matchOnce(r)
					r.MatchTimeout += mode.increase
				}
			} else {
				b.RunParallel(func(pb *testing.PB) {
					r := MustCompile(easy0)
					r.MatchTimeout = mode.timeout
					for pb.Next() {
						matchOnce(r)
						r.MatchTimeout += mode.increase
					}
				})
			}
		})
	}
}

func BenchmarkECMADuplicateBooleanMatch(b *testing.B) {
	for _, pattern := range []string{`^(?:(?<x>a)|(?<x>b))+$`, `^(?:(?<x>a)|(?<y>b))+$`} {
		b.Run(pattern, func(b *testing.B) {
			re := MustCompile(pattern, ECMAScript)
			input := strings.Repeat("ab", 512)
			b.ReportAllocs()
			for b.Loop() {
				if ok, err := re.MatchString(input); err != nil || !ok {
					b.Fatalf("MatchString = %v, %v", ok, err)
				}
			}
		})
	}
}

func BenchmarkECMADuplicateReplacement(b *testing.B) {
	re := MustCompile(`(?<x>a)|(?<x>b)`, ECMAScript, OptionMaxCachedReplacerDataEntries(0))
	b.ReportAllocs()
	for b.Loop() {
		if got, err := re.Replace("b", `${x}:${1}:${2}`, -1, -1); err != nil || got != "b::b" {
			b.Fatalf("Replace = %q, %v", got, err)
		}
	}
}

func BenchmarkECMAQuantifiedCaptures(b *testing.B) {
	// Default-mode controls isolate the cost of ECMAScript capture resets.
	// Match exercises capture elision, Find retains captures, and Compile
	// measures instruction generation.
	cases := []struct{ name, pattern, input string }{
		{"Literal", `^a+$`, strings.Repeat("a", 256)},
		{"NoncapturingLoop", `^(?:ab)+$`, strings.Repeat("ab", 128)},
		{"RepeatedCapture", `^(a)+$`, strings.Repeat("a", 256)},
		{"NestedCaptures", `^(a(b)?)+$`, strings.Repeat("ab", 128)},
		{"Backreference", `^(a(b)?)+\2$`, strings.Repeat("ab", 128) + "b"},
		{"DuplicateNames", `^(?:(?<x>a)|(?<x>b))+$`, strings.Repeat("ab", 128)},
	}
	for _, c := range cases {
		for _, mode := range []struct {
			name    string
			options RegexOptions
		}{{"Default", None}, {"ECMA", ECMAScript | Unicode}} {
			b.Run(c.name+"/"+mode.name, func(b *testing.B) {
				re := MustCompile(c.pattern, mode.options)
				b.Run("Match", func(b *testing.B) {
					b.ReportAllocs()
					for b.Loop() {
						if ok, err := re.MatchString(c.input); !ok || err != nil {
							b.Fatal(ok, err)
						}
					}
				})
				b.Run("Find", func(b *testing.B) {
					b.ReportAllocs()
					for b.Loop() {
						if m, err := re.FindStringMatch(c.input); m == nil || err != nil {
							b.Fatal(m, err)
						}
					}
				})
				b.Run("Compile", func(b *testing.B) {
					b.ReportAllocs()
					for b.Loop() {
						if _, err := Compile(c.pattern, mode.options); err != nil {
							b.Fatal(err)
						}
					}
				})
			})
		}
	}
}

func BenchmarkBackreference(b *testing.B) {
	for _, tc := range []struct {
		name, pattern, input string
		options              RegexOptions
	}{
		{"same8", `^(.{8})#\1$`, "abcdefgh#abcdefgh", IgnoreCase},
		{"fold8", `^(.{8})#\1$`, "abcdefgh#ABCDEFGH", IgnoreCase},
		{"same128", `^(.{128})#\1$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("abcd", 32), IgnoreCase},
		{"fold128", `^(.{128})#\1$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("ABCD", 32), IgnoreCase},
		{"unicode_same64", `^(.{64})#\1$`, strings.Repeat("é", 64) + "#" + strings.Repeat("é", 64), IgnoreCase},
		{"unicode_fold64", `^(.{64})#\1$`, strings.Repeat("é", 64) + "#" + strings.Repeat("É", 64), IgnoreCase},
		{"legacy_fold128", `^(.{128})#\1$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("ABCD", 32), IgnoreCase | ECMAScript},
		{"rtl_same128", `^\1#(.{128})$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("abcd", 32), IgnoreCase | RightToLeft},
		{"rtl_fold128", `^\1#(.{128})$`, strings.Repeat("ABCD", 32) + "#" + strings.Repeat("abcd", 32), IgnoreCase | RightToLeft},
		{"case_sensitive128", `^(.{128})#\1$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("abcd", 32), None},
		{"capture_scan128", `^([a-z]+)#\1$`, strings.Repeat("abcd", 32) + "#" + strings.Repeat("ABCD", 32), IgnoreCase},
	} {
		b.Run(tc.name, func(b *testing.B) {
			benchmarkMatch(b, tc.pattern, tc.input, tc.options, true)
		})
	}
}

func BenchmarkBackreferenceFailure(b *testing.B) {
	for _, length := range []int{8, 128, 4096} {
		for _, mode := range []struct {
			name, captured, candidate string
			options                   RegexOptions
		}{
			{"case_sensitive", "a", "a", None},
			{"exact_ignorecase", "a", "a", IgnoreCase},
			{"ascii_fold", "a", "A", IgnoreCase},
			{"unicode_fold", "é", "É", IgnoreCase},
			{"legacy_fold", "a", "A", ECMAScript | IgnoreCase},
			{"rtl_exact", "a", "a", RightToLeft | IgnoreCase},
			{"rtl_fold", "a", "A", RightToLeft | IgnoreCase},
		} {
			for _, mismatch := range []struct {
				name  string
				index int
			}{{"first", 0}, {"near_first", 1}, {"near_last", length - 2}, {"last", length - 1}} {
				// Positions refer to the candidate's slice order, including in RTL mode.
				captured := strings.Repeat(mode.captured, length)
				candidate := []rune(strings.Repeat(mode.candidate, length))
				candidate[mismatch.index] = '!'
				pattern := fmt.Sprintf(`^(.{%d})#\1$`, length)
				input := captured + "#" + string(candidate)
				if mode.options&RightToLeft != 0 {
					pattern = fmt.Sprintf(`^\1#(.{%d})$`, length)
					input = string(candidate) + "#" + captured
				}
				b.Run(fmt.Sprintf("%s/%d/%s", mode.name, length, mismatch.name), func(b *testing.B) {
					benchmarkMatch(b, pattern, input, mode.options, false)
				})
			}
		}
	}
}

func benchmarkMatch(b *testing.B, pattern, text string, options RegexOptions, want bool) {
	b.Helper()
	re := MustCompile(pattern, options)
	input := []rune(text)
	b.Run("runes", func(b *testing.B) {
		if got, err := re.MatchRunes(input); err != nil || got != want {
			b.Fatalf("warmup: %v, %v; want %v", got, err, want)
		}
		b.ReportAllocs()
		b.ResetTimer()
		for i := 0; i < b.N; i++ {
			if got, err := re.MatchRunes(input); err != nil || got != want {
				b.Fatalf("match: %v, %v; want %v", got, err, want)
			}
		}
	})
	b.Run("string", func(b *testing.B) {
		if got, err := re.MatchString(text); err != nil || got != want {
			b.Fatalf("warmup: %v, %v; want %v", got, err, want)
		}
		b.ReportAllocs()
		b.ResetTimer()
		for i := 0; i < b.N; i++ {
			if got, err := re.MatchString(text); err != nil || got != want {
				b.Fatalf("match: %v, %v; want %v", got, err, want)
			}
		}
	})
}

func BenchmarkLiteralMatch(b *testing.B) {
	for _, length := range []int{8, 128, 4096} {
		literal := strings.Repeat("abcd", length/4)
		for _, mode := range []struct {
			name    string
			options RegexOptions
		}{{"ltr", None}, {"rtl", RightToLeft}} {
			// Surrounding wildcards prevent literal-prefix filtering from rejecting
			// a candidate before the interpreter compares the literal itself.
			pattern := `\A.` + literal + `.\z`
			for _, mismatch := range []struct {
				name  string
				index int
			}{{"match", -1}, {"first", 0}, {"near_first", 1}, {"near_last", length - 2}, {"last", length - 1}} {
				candidate := []rune(literal)
				if mismatch.index >= 0 {
					candidate[mismatch.index] = '!'
				}
				input := "#" + string(candidate) + "#"
				b.Run(fmt.Sprintf("%d/%s/%s", length, mode.name, mismatch.name), func(b *testing.B) {
					benchmarkMatch(b, pattern, input, mode.options, mismatch.index < 0)
				})
			}
		}
	}
}

func BenchmarkLoops(b *testing.B) {
	for _, bm := range []struct {
		name, pattern, input string
		options              RegexOptions
	}{
		{"one", `a*b`, strings.Repeat("a", 64) + "b", 0},
		{"notone", `"[^"]*"`, `"` + strings.Repeat("a", 64) + `"`, 0},
		{"set", `[a-z_][a-z0-9_]*\(`, strings.Repeat("a", 64) + "(", 0},
		{"set short", `[a-z_][a-z0-9_]*\(`, "len(", 0},
		{"one short", `a*b`, "ab", 0},
		{"set backtrack", `\w+\d;`, strings.Repeat("a1", 32) + ";", 0},
		{"one rtl", `ba*`, "b" + strings.Repeat("a", 64), RightToLeft},
		{"notone rtl", `"[^"]*"`, `"` + strings.Repeat("a", 64) + `"`, RightToLeft},
		{"set rtl", `\([a-z0-9_]*`, "(" + strings.Repeat("a", 64), RightToLeft},
	} {
		b.Run(bm.name, func(b *testing.B) {
			re := MustCompile(bm.pattern, bm.options)
			input := []rune(bm.input)
			for b.Loop() {
				if m, err := re.MatchRunes(input); err != nil || !m {
					b.Fatalf("got %v, %v", m, err)
				}
			}
		})
	}
}

func BenchmarkCompileDeepCaptures(b *testing.B) {
	for _, depth := range []int{10, 10000} {
		b.Run(fmt.Sprint(depth), func(b *testing.B) {
			pattern := strings.Repeat("(", depth) + strings.Repeat(")", depth)
			b.ResetTimer()
			for i := 0; i < b.N; i++ {
				if _, err := Compile(pattern); err != nil {
					b.Fatal(err)
				}
			}
		})
	}
}
