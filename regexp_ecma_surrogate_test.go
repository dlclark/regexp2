package regexp2

import (
	"fmt"
	"testing"
)

func TestECMAUnicodeSurrogatePairs(t *testing.T) {
	for _, tt := range []struct {
		name, pattern, input string
		want                 bool
	}{
		{"literal pair", `^\uD83D\uDE00$`, "😀", true},
		{"class pair", `^[\uD83D\uDE00]$`, "😀", true},
		{"negated class pair", `^[^\uD83D\uDE00]$`, "😀", false},
		{"range endpoints", `^[\uD83D\uDE00-\uD83D\uDE01]$`, "😁", true},
		{"outside range", `^[\uD83D\uDE00-\uD83D\uDE01]$`, "😂", false},
		{"pair quantifier", `^(?:\uD83D\uDE00){2}$`, "😀😀", true},
		{"atom quantifier", `^\uD83D\uDE00{2}$`, "😀😀", true},
		{"lookbehind", `(?<=\uD83D\uDE00)a`, "😀a", true},
		{"capture", `^(\uD83D\uDE00)\1$`, "😀😀", true},
		{"escaped capture name", `^(?<\uD835\uDC9C>a)\k<𝒜>$`, "aa", true},
		{"braced high stays separate", `^\u{D83D}\uDE00$`, "😀", false},
		{"braced low stays separate", `^\uD83D\u{DE00}$`, "😀", false},
		{"both braced stay separate", `^\u{D83D}\u{DE00}$`, "😀", false},
		{"isolated high", `^\uD83D$`, "😀", false},
		{"isolated low", `^\uDE00$`, "😀", false},
		{"reversed", `^\uDE00\uD83D$`, "😀", false},
		{"group separates", `^\uD83D(?:)\uDE00$`, "😀", false},
		{"high followed by ordinary escape", `^\uD83D\u0061$`, "😀a", false},
	} {
		t.Run(tt.name, func(t *testing.T) {
			re, err := Compile(tt.pattern, ECMAScript|Unicode)
			if err != nil {
				t.Fatal(err)
			}

			got, err := re.MatchString(tt.input)

			if err != nil || got != tt.want {
				t.Fatalf("%s on %q = %v, %v; want %v", tt.pattern, tt.input, got, err, tt.want)
			}
		})
	}
}

// The rune API can represent isolated UTF-16 code units that UTF-8 strings
// cannot. A failed pair lookahead must leave the next escape unconsumed.
func TestECMAUnicodeUnpairedSurrogateRunes(t *testing.T) {
	for _, tt := range []struct {
		pattern string
		input   []rune
	}{
		{`^\uD83D$`, []rune{0xd83d}},
		{`^\uD83D\u0061$`, []rune{0xd83d, 'a'}},
		{`^\uD83D\uD83D$`, []rune{0xd83d, 0xd83d}},
		{`^\uD83D\uD83D\uDE00$`, []rune{0xd83d, '😀'}},
		{`^\uD83D\u{DE00}$`, []rune{0xd83d, 0xde00}},
		{`^\u{D83D}\uDE00$`, []rune{0xd83d, 0xde00}},
	} {
		t.Run(tt.pattern, func(t *testing.T) {
			re := MustCompile(tt.pattern, ECMAScript|Unicode)

			matched, err := re.MatchRunes(tt.input)

			if err != nil || !matched {
				t.Fatalf("MatchRunes(%U) = %v, %v; want true, nil", tt.input, matched, err)
			}
		})
	}
}

func TestECMAUnicodeMalformedSurrogateFollower(t *testing.T) {
	for _, pattern := range []string{`\uD83D\u`, `\uD83D\uXYZW`, `[\uD83D\uXYZW]`, `\uD83D\u{}`} {
		t.Run(pattern, func(t *testing.T) {
			re, err := Compile(pattern, ECMAScript|Unicode)

			if err == nil || re != nil {
				t.Fatalf("Compile = %v, %v; want nil expression and syntax error", re, err)
			}
		})
	}
}

func TestSurrogatePairModeIsolation(t *testing.T) {
	for _, options := range []RegexOptions{None, Unicode, RE2, ECMAScript} {
		t.Run(fmt.Sprint(options), func(t *testing.T) {
			re := MustCompile(`^\uD83D\uDE00$`, options)

			matched, err := re.MatchRunes([]rune{0xd83d, 0xde00})

			if err != nil || !matched {
				t.Fatalf("MatchRunes options %v = %v, %v; want separate surrogate runes", options, matched, err)
			}
		})
	}
}

// Without Unicode, ECMAScript patterns match UTF-16 code units, so callers pass
// each half of a pair as its own rune. The halves must stay distinct.
func TestSurrogateCodeUnitRunes(t *testing.T) {
	pair := []rune{'x', 0xd83d, 0xde00, 'y'}
	for _, tt := range []struct {
		name, pattern string
		input         []rune
		index, length int // index is -1 when there is no match
	}{
		{"high then low class", `[\ud800-\udbff][\udc00-\udfff]`, pair, 1, 2},
		{"low then high class", `[\udc00-\udfff][\ud800-\udbff]`, pair, -1, 0},
		{"both halves in a class", `[\ud83d\ude00]`, pair, 1, 1},
		{"both halves in a repeated class", `[\ud83d\ude00]+`, pair, 1, 2},
		{"other half in a class", `[\ud83d\ud83e]`, []rune{'x', 0xde00}, -1, 0},
		{"alternation", `\ud83e|\ude00`, pair, 2, 1},
		{"alternation of strings", `x\ud83e|x\ud83d`, pair, 0, 2},
		{"class after a letter", `x[\ud83d\ud83e]`, pair, 0, 2},
		{"letters around a pair", `x\ud83d\ude00y`, pair, 0, 4},
		{"repeated half", `\ude00{2}`, []rune{0xde00, 'x', 0xde00, 0xde00}, 2, 2},
		{"repeated other half", `\ude00{2}`, []rune{0xd83d, 0xd83d}, -1, 0},
		{"repeated halves", `(?:\ud83d{2}|x)\ude00{2}`, []rune{0xd83d, 0xd83d, 0xde00, 0xde00}, 0, 4},
		{"repeated half at the end", `\ud83d{2,3}?`, []rune{0xd83d, 0xd83d}, 0, 2},
		{"two strings", `\ud83d\ud83ex\ude00\ude01`, []rune{0xd83d, 0xd83e, 'x', 0xde00, 0xde01}, 0, 5},
		{"loop after a letter", `x\ud83d+`, []rune{'y', 'x', 0xd83d}, 1, 2},
		{"alternation with a short branch", `\ude00|\ude00y|xy`, []rune{'x', 0xde00}, 1, 1},
		{"half after a loop", `[a-z]+\ude00y`, []rune{'x', 0xd83d, 'x', 0xde00, 'y'}, 2, 3},
		{"half is not the replacement character", `\ufffd{2}|[\ufffd\ufffe]`, pair, -1, 0},
		{"letters before a half", `ab\ud83d`, []rune{'a', 'b', 'x', 'a', 'b', 0xd83d, 'y'}, 3, 3},
		{"letters after a half", `\ude00ab`, []rune{'y', 0xde00, 'a', 'b', 'x', 'a', 'b'}, 1, 3},
		{"letters around a half", `ab\ud83dcd`, []rune{'c', 'd', 'a', 'b', 0xd83d, 'c', 'd', 'a', 'b'}, 2, 5},
		{"letters between halves", `ab\ud83dcd\ude00ef`, []rune{'c', 'd', 'a', 'b', 0xd83d, 'c', 'd', 0xde00, 'e', 'f'}, 2, 8},
	} {
		for _, opts := range []RegexOptions{None, ECMAScript, ECMAScript | IgnoreCase, RightToLeft} {
			t.Run(fmt.Sprintf("%s/%d", tt.name, opts), func(t *testing.T) {
				if opts == RightToLeft && tt.name == "both halves in a class" {
					tt.index = 2 // the search starts at the other end
				}
				re := MustCompile(tt.pattern, opts)

				m, err := re.FindRunesMatch(tt.input)
				if err != nil {
					t.Fatal(err)
				}
				index, length := -1, 0
				if m != nil {
					index, length = m.RuneIndex, m.RuneLength
				}
				if index != tt.index || length != tt.length {
					t.Errorf("%s on %U = %d, %d; want %d, %d", tt.pattern, tt.input, index, length, tt.index, tt.length)
				}

				matched, err := re.MatchRunes(tt.input)
				if err != nil || matched != (tt.index >= 0) {
					t.Errorf("MatchRunes(%U) = %v, %v; want %v, nil", tt.input, matched, err, tt.index >= 0)
				}
			})
		}
	}
}

// U+FFFD is what a surrogate becomes in a string, but it is a different character.
func TestSurrogateDoesNotMatchReplacementCharacter(t *testing.T) {
	for _, pattern := range []string{`\ud83d`, `\ud83d{2}`, `\ud83d\ud83d`, `[\ud83d\ud83e]`} {
		for _, opts := range []RegexOptions{None, ECMAScript, RightToLeft} {
			if matched, err := MustCompile(pattern, opts).MatchString("\ufffd\ufffd"); err != nil || matched {
				t.Errorf("%s with options %d on two U+FFFD = %v, %v; want false, nil", pattern, opts, matched, err)
			}
		}
	}
}
