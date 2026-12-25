package syntax

import (
	"testing"
	"unicode/utf8"
)

func TestFcPrefixNotOneHighUnicode(t *testing.T) {
	tests := []struct {
		name     string
		pattern  string
		excluded rune
		included []rune
		opt      RegexOptions
	}{
		{
			name:     "BMP max U+FFFF",
			pattern:  "[^\uffff]",
			excluded: '\uffff',
			included: []rune{'a', '\ufffe', '\U00010000', '😀', utf8.MaxRune},
		},
		{
			name:     "supplementary rune",
			pattern:  `[^😀]`,
			excluded: '😀',
			included: []rune{'a', '\uffff', '\U0001f5ff', '😁', utf8.MaxRune},
		},
		{
			name:     "MaxRune",
			pattern:  "[^" + string(utf8.MaxRune) + "]",
			excluded: utf8.MaxRune,
			included: []rune{'\x00', 'a', '\uffff', '😀', utf8.MaxRune - 1},
		},
		{
			name:     "alternation with negated supplementary rune",
			pattern:  `[^😀]|a`,
			excluded: '😀',
			included: []rune{'a', '😁', utf8.MaxRune},
		},
		{
			name:     "RTL negated supplementary rune",
			pattern:  `[^😀]`,
			excluded: '😀',
			included: []rune{'a', '😁', utf8.MaxRune},
			opt:      RightToLeft,
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			tree, err := Parse(tc.pattern, ParseOptions{RegexOptions: tc.opt})
			if err != nil {
				t.Fatalf("Parse(%q) failed: %v", tc.pattern, err)
			}
			code, err := Write(tree)
			if err != nil {
				t.Fatalf("Write(%q) failed: %v", tc.pattern, err)
			}
			if code.FcPrefix == nil {
				t.Fatalf("FcPrefix is nil for %q", tc.pattern)
			}
			if code.FcPrefix.PrefixSet.Contains(tc.excluded) {
				t.Fatalf("FcPrefix for %q unexpectedly contains %U", tc.pattern, tc.excluded)
			}
			for _, r := range tc.included {
				if !code.FcPrefix.PrefixSet.Contains(r) {
					t.Errorf("FcPrefix for %q missing %U", tc.pattern, r)
				}
			}
		})
	}
}

func TestBmPrefixScanFFFF(t *testing.T) {
	tests := []struct {
		name    string
		pattern string
		text    string
		rtl     bool
		want    int
	}{
		{
			name:    "LTR outer mismatch on U+FFFF",
			pattern: "\uffffa",
			text:    "x\uffffa",
			want:    1,
		},
		{
			name:    "LTR inner mismatch on U+FFFF",
			pattern: "\uffffxyz",
			text:    "xx\uffffz\uffffxyz",
			want:    4,
		},
		{
			name:    "RTL outer mismatch on U+FFFF",
			pattern: "a\uffff",
			text:    "a\uffffx",
			rtl:     true,
			want:    2,
		},
		{
			name:    "RTL inner mismatch on U+FFFF",
			pattern: "xyz\uffff",
			text:    "xyz\uffffx\uffffyz",
			rtl:     true,
			want:    4,
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			bm := newBmPrefix([]rune(tc.pattern), false, tc.rtl)
			if bm == nil {
				t.Fatalf("newBmPrefix(%q, rtl=%v) returned nil", tc.pattern, tc.rtl)
			}
			runes := []rune(tc.text)
			start := 0
			if tc.rtl {
				start = len(runes)
			}
			if got := bm.Scan(runes, start, 0, len(runes)); got != tc.want {
				t.Fatalf("Scan(%q) = %d, want %d", tc.text, got, tc.want)
			}
		})
	}
}
