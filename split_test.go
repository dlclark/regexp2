package regexp2

import (
	"slices"
	"strings"
	"testing"
)

func TestBasicSplit(t *testing.T) {
	re := MustCompile("a(.)c(.)e")
	vals, err := re.Split("123abcde456aBCDe789", -1)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{"123", "b", "d", "456aBCDe789"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestBasicSplit_IgnoreCase(t *testing.T) {
	re := MustCompile("a(.)c(.)e", IgnoreCase)
	vals, err := re.Split("123abcde456aBCDe789", -1)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{"123", "b", "d", "456", "B", "D", "789"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestSplitUnmatchedGroups(t *testing.T) {
	// (x*) captures an empty string at the comma and does not participate
	// at the semicolon. ECMA-262 (2025) §22.2.6.14 includes unmatched
	// groups as undefined, which Split represents as "" in []string.
	for _, tc := range []struct {
		options RegexOptions
		want    []string
	}{
		{None, []string{"a", "", "b", ";", "c"}},
		{RE2, []string{"a", "b", "c"}},
		{RightToLeft, []string{"a", "", "b", ";", "c"}},
		{RE2 | RightToLeft, []string{"a", "b", "c"}},
		{ECMAScript, []string{"a", "", "", "b", "", ";", "c"}},
		{ECMAScript | RE2, []string{"a", "", "", "b", "", ";", "c"}},
	} {
		got, err := MustCompile(`,(x*)|(;)`, tc.options).Split("a,b;c", -1)
		if err != nil || !slices.Equal(got, tc.want) {
			t.Errorf("options %v: got %q, %v; want %q", tc.options, got, err, tc.want)
		}
	}
}

func TestSplitRightToLeftRegression(t *testing.T) {
	for _, tt := range []struct {
		pattern, input string
		count          int
		want           []string
	}{
		{`-`, "a-b-c", -1, []string{"a", "b", "c"}},
		{`-`, "a-b-c-d", 2, []string{"a-b", "c", "d"}},
		{`-`, "a-b-c", 1, []string{"a-b-c"}},
		{`-`, "abc", -1, []string{"abc"}},
		{`-`, "é-猫-日", -1, []string{"é", "猫", "日"}},
		{`(-)(:)`, "a-:b-:c", -1, []string{"a", ":", "-", "b", ":", "-", "c"}},
		{`(?=.)`, "abc", -1, []string{"", "a", "b", "c"}},
	} {
		t.Run(tt.pattern+tt.input, func(t *testing.T) {
			got, err := MustCompile(tt.pattern, RightToLeft).Split(tt.input, tt.count)
			if err != nil || !slices.Equal(got, tt.want) {
				t.Fatalf("got %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestSplit_ZeroWidth(t *testing.T) {
	re := MustCompile(`(?<=\G..)(?=..)`)
	vals, err := re.Split("aabbccdd", -1)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{"aa", "bb", "cc", "dd"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestSplit_LimitCountRemainder(t *testing.T) {
	re := MustCompile("a(.)c(.)e", IgnoreCase)
	vals, err := re.Split("123abcde456aBCDe789abcde", 2)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{"123", "b", "d", "456", "B", "D", "789abcde"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestSplit_LimitCount1(t *testing.T) {
	re := MustCompile("a(.)c(.)e", IgnoreCase)
	vals, err := re.Split("123abcde456aBCDe789abcde", 1)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{"123abcde456aBCDe789abcde"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestSplit_UnicodePrefixCaptures(t *testing.T) {
	re := MustCompile(`(needle)`)
	prefix := strings.Repeat("pré", 8)
	input := prefix + "needle" + "tail"
	vals, err := re.Split(input, -1)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{prefix, "needle", "tail"}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}

func TestSplit_LimitCount0(t *testing.T) {
	re := MustCompile("a(.)c(.)e", IgnoreCase)
	vals, err := re.Split("123abcde456aBCDe789abcde", 0)
	if err != nil {
		t.Fatalf("Expected no error, got %v", err)
	}
	if want, got := []string{}, vals; !slices.Equal(want, got) {
		t.Errorf("wanted %v got %v", want, got)
	}
}
