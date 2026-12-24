package regexp2

import (
	"errors"
	"fmt"
	"slices"
	"strconv"
	"strings"
	"testing"

	"github.com/dlclark/regexp2/v2/syntax"
)

func TestBacktrackingStackLimit(t *testing.T) {
	for _, pattern := range []string{`(?:^){100}`, `(?:^){100}?`} {
		t.Run(pattern, func(t *testing.T) {
			re := MustCompile(pattern, OptionMaxBacktrackingStackSize(32))
			matched, err := re.MatchString("")
			if matched {
				t.Fatal("MatchString unexpectedly matched")
			}
			if !errors.Is(err, ErrBacktrackingStackLimit) {
				t.Fatalf("MatchString error = %v, want ErrBacktrackingStackLimit", err)
			}

			// Measure the runner that executed the match. sync.Pool may drop the
			// cached runner between Put and Get (and does so aggressively under
			// the race detector), so getRunner() after MatchString is not the
			// instance that just ran.
			runner := &Runner{re: re, code: re.code}
			if re.quickCode != nil {
				runner.code = re.quickCode
			}
			m, err := runner.scan(nil, nil, 0, 0, -1, scanBounds, re.MatchTimeout)
			if m != nil {
				t.Fatal("scan unexpectedly matched")
			}
			if !errors.Is(err, ErrBacktrackingStackLimit) {
				t.Fatalf("scan error = %v, want ErrBacktrackingStackLimit", err)
			}
			if got, want := len(runner.runtrack), 32; got != want {
				t.Fatalf("allocated backtracking stack size = %d, want %d", got, want)
			}
		})
	}
}

func TestDefaultBacktrackingStackLimit(t *testing.T) {
	re := MustCompile(`(?:^){60000}`)
	matched, err := re.MatchString("")
	if matched {
		t.Fatal("MatchString unexpectedly matched")
	}
	if !errors.Is(err, ErrBacktrackingStackLimit) {
		t.Fatalf("MatchString error = %v, want ErrBacktrackingStackLimit", err)
	}
}

func TestBacktrackingStackLimitOverride(t *testing.T) {
	for _, limit := range []int{200000, -1} {
		t.Run(strconv.Itoa(limit), func(t *testing.T) {
			re := MustCompile(`(?:^){60000}`, OptionMaxBacktrackingStackSize(limit))
			matched, err := re.MatchString("")
			if err != nil {
				t.Fatalf("MatchString failed: %v", err)
			}
			if !matched {
				t.Fatal("MatchString did not match")
			}
		})
	}
}

func TestRunnerReusableAfterBacktrackingStackLimit(t *testing.T) {
	re := MustCompile(`x|(?:^){100}`, OptionMaxBacktrackingStackSize(64))
	if matched, err := re.MatchString(""); matched || !errors.Is(err, ErrBacktrackingStackLimit) {
		t.Fatalf("first MatchString = %v, %v; want false, ErrBacktrackingStackLimit", matched, err)
	}
	if matched, err := re.MatchString("x"); !matched || err != nil {
		t.Fatalf("second MatchString = %v, %v; want true, nil", matched, err)
	}
}

func TestLargeEmptyRepeatDoesNotUseBacktrackingStack(t *testing.T) {
	for _, pattern := range []string{
		`(?:){50000000}`,
		`(?:){50000000}?`,
		`a(?:){50000000}b`,
		`(?:){2147483647}`,
	} {
		t.Run(pattern, func(t *testing.T) {
			re := MustCompile(pattern, OptionMaxBacktrackingStackSize(16))
			input := ""
			if pattern[0] == 'a' {
				input = "ab"
			}
			matched, err := re.MatchString(input)
			if err != nil {
				t.Fatalf("MatchString failed: %v", err)
			}
			if !matched {
				t.Fatal("MatchString did not match")
			}
		})
	}
}

func TestEmptyCaptureRepeatIsNotReduced(t *testing.T) {
	re := MustCompile(`(){2}`)
	match, err := re.FindStringMatch("")
	if err != nil {
		t.Fatalf("FindStringMatch failed: %v", err)
	}
	if match == nil {
		t.Fatal("FindStringMatch did not match")
	}
	if got, want := len(match.GroupByNumber(1).Captures), 2; got != want {
		t.Fatalf("capture count = %d, want %d", got, want)
	}
}

func TestReductionsPreserveMatches(t *testing.T) {
	for _, tc := range []struct {
		pattern, input, want string
		index                int
	}{
		// [ab]* must give back the b that ([bc]*) captures for \1.
		{`^[ab]*([bc]*)c\1$`, "bcb", "bcb", 0},
		// Matching right to left, a* must give back the a that ends the next "ba",
		{`(?<=(?:a*(ba)){2})$`, "baba", "", 4},
		// or every a, so that the next end anchor holds.
		{`(?<=(?:a*\z){2})$`, "a", "", 1},
		{`(?<=(?:a*$){2})$`, "a", "", 1},
		{`(?m)(?<=(?:a*$){2})$`, "a", "", 1},
		// Matching right to left, a* meets the b of "ab", not its a.
		{`(?<=aba*)`, "ab", "", 2},
	} {
		m, err := MustCompile(tc.pattern).FindStringMatch(tc.input)
		if err != nil {
			t.Fatal(err)
		}
		if m == nil || m.String() != tc.want || m.RuneIndex != tc.index {
			t.Errorf("%q on %q: match = %s, want %q at %d", tc.pattern, tc.input, matchSummary(m), tc.want, tc.index)
		}
	}
}

func TestReplacerDataCacheBounded(t *testing.T) {
	re := MustCompile(`a`, OptionMaxCachedReplacerDataEntries(2), OptionMaxCachedReplacerDataBytes(-1))
	for _, replacement := range []string{"one", "two", "three"} {
		if _, err := re.Replace("a", replacement, -1, -1); err != nil {
			t.Fatalf("Replace(%q) failed: %v", replacement, err)
		}
	}

	if got := len(re.replaceCache.cache); got != 2 {
		t.Fatalf("cache size = %d, want 2", got)
	}
	if _, ok := re.replaceCache.cache["one"]; ok {
		t.Fatalf("least recently used replacement was not evicted")
	}
}

func TestReplacerDataCacheDisabled(t *testing.T) {
	re := MustCompile(`a`, OptionMaxCachedReplacerDataEntries(0))
	if _, err := re.Replace("a", "x", -1, -1); err != nil {
		t.Fatalf("Replace failed: %v", err)
	}
	if re.replaceCache != nil {
		t.Fatalf("replaceCache was initialized when caching was disabled")
	}
}

func TestReplacerDataCacheMaxBytes(t *testing.T) {
	re := MustCompile(`a`, OptionMaxCachedReplacerDataEntries(4), OptionMaxCachedReplacerDataBytes(3))
	if _, err := re.Replace("a", "toolong", -1, -1); err != nil {
		t.Fatalf("Replace failed: %v", err)
	}
	if got := len(re.replaceCache.cache); got != 0 {
		t.Fatalf("cache size = %d, want 0", got)
	}
}

func TestReplacerDataCacheEvictionMatchesUncached(t *testing.T) {
	cached := MustCompile(`a+`, OptionMaxCachedReplacerDataEntries(2), OptionMaxCachedReplacerDataBytes(-1))
	uncached := MustCompile(`a+`, OptionMaxCachedReplacerDataEntries(0))
	input := "xxaa--a--aaa"

	for i := 0; i < 20; i++ {
		for _, repl := range []string{"<" + strconv.Itoa(i) + ">", "[$&]", "$`"} {
			got, err := cached.Replace(input, repl, -1, -1)
			if err != nil {
				t.Fatalf("cached Replace(%q) failed: %v", repl, err)
			}
			want, err := uncached.Replace(input, repl, -1, -1)
			if err != nil {
				t.Fatalf("uncached Replace(%q) failed: %v", repl, err)
			}
			if got != want {
				t.Fatalf("Replace(%q) = %q, want %q", repl, got, want)
			}
		}
	}
}

func TestFindOptimizationsCarriedToCode(t *testing.T) {
	re := MustCompile(`..abc`)
	if re.code.FindOptimizations == nil {
		t.Fatal("FindOptimizations was not retained on compiled code")
	}
	if got, want := re.code.FindOptimizations.FindMode, syntax.FixedDistanceString_LeftToRight; got != want {
		t.Fatalf("FindMode = %v, want %v", got, want)
	}
}

func TestLeadingSetUsesOptimizedScanner(t *testing.T) {
	re := MustCompile(`[a-q]`)
	if got, want := re.code.FindOptimizations.FindMode, syntax.LeadingSet_LeftToRight; got != want {
		t.Fatalf("FindMode = %v, want %v", got, want)
	}
	runner := &Runner{
		re:         re,
		code:       re.code,
		Runtext:    []rune("zzb"),
		Runtextend: 3,
	}
	if !re.findFirstChar(runner) {
		t.Fatal("compiled finder did not find the leading set")
	}
	if got, want := runner.Runtextpos, 2; got != want {
		t.Fatalf("Runtextpos = %d, want %d", got, want)
	}
}

func TestFindLeadingStringsSkipsToFirstRune(t *testing.T) {
	prefixes := [][]rune{[]rune("apple"), []rune("apricot"), []rune("tiger")}
	runner := &Runner{Runtext: []rune("zzapricot"), Runtextend: 9}
	if !findLeadingStringsLeftToRight(runner, prefixes, []rune{'a', 't'}, nil, false) {
		t.Fatal("expected prefix")
	}
	if got, want := runner.Runtextpos, 2; got != want {
		t.Fatalf("Runtextpos = %d, want %d", got, want)
	}
}

func TestQuickMatchCaptureLiveness(t *testing.T) {
	re := MustCompile(`^(a)(b)\1$`)
	if got, want := re.code.CaptureSlotInUse, []bool{true, true, false}; !slices.Equal(got, want) {
		t.Fatalf("CaptureSlotInUse = %v, want %v", got, want)
	}
	if len(re.code.QuickCodes) == 0 || len(re.code.QuickCodes) >= len(re.code.Codes) {
		t.Fatalf("quick code size = %d, full code size = %d; want smaller quick code", len(re.code.QuickCodes), len(re.code.Codes))
	}

	runner := re.getRunner()
	defer re.putRunner(runner)
	runner.code = re.quickCode
	input := []rune("aba")
	m, err := runner.scan(input, nil, 0, 0, -1, scanBounds, re.MatchTimeout)
	if err != nil || m == nil {
		t.Fatalf("scan = %v, %v; want match", m, err)
	}
	if got := runner.runmatch.matchcount[1]; got != 1 {
		t.Fatalf("live capture count = %d, want 1", got)
	}
	if got := runner.runmatch.matchcount[2]; got != 0 {
		t.Fatalf("dead capture count = %d, want 0", got)
	}

	// A subsequent full match must still return every capture.
	full, err := re.FindRunesMatchStartingAt(input, 0)
	if err != nil || full == nil {
		t.Fatalf("full match = %v, %v", full, err)
	}
	if got, want := full.GroupByNumber(2).String(), "b"; got != want {
		t.Fatalf("group 2 = %q, want %q", got, want)
	}
}

func TestQuickMatchRetainsBalancingCaptures(t *testing.T) {
	re := MustCompile(`^\((?>[^()]+|\((?<depth>)|\)(?<-depth>))*(?(depth)(?!))\)$`)
	for i, input := range []string{"((a(b))c)", "((a(b))c"} {
		got, err := re.MatchString(input)
		if err != nil {
			t.Fatalf("MatchString(%q): %v", input, err)
		}
		want := i == 0
		if got != want {
			t.Fatalf("MatchString(%q) = %v, want %v", input, got, want)
		}
	}
}

func TestLeadingSetConditionalMatches(t *testing.T) {
	for _, tc := range []struct{ pattern, input string }{
		{`(?(x)y*|\S)a`, "0a"},
		{`(?(x)y*|[^0-9])a`, "ba"},
		{`(x)?(?(1)y*|\S)a`, "0a"},
		{`(?(x)y*|[b-d-[c]])a`, "ba"},
		{`(?=(.))(?(1)\1|y*)a`, "ba"},
	} {
		t.Run(tc.pattern, func(t *testing.T) {
			re := MustCompile(tc.pattern)
			if m, err := re.FindStringMatch(tc.input); err != nil || m == nil || m.String() != tc.input {
				t.Errorf("FindStringMatch(%q) = %v, %v; want full match", tc.input, m, err)
			}
			if m, err := re.FindRunesMatch([]rune(tc.input)); err != nil || m == nil || m.String() != tc.input {
				t.Errorf("FindRunesMatch(%q) = %v, %v; want full match", tc.input, m, err)
			}
		})
	}
}

func TestFixedDistanceStringFindFirstChar(t *testing.T) {
	re := MustCompile(`..abc`)
	m, err := re.FindStringMatch("zzxxabc")
	if err != nil {
		t.Fatalf("FindStringMatch failed: %v", err)
	}
	if m == nil {
		t.Fatal("expected match")
	}
	if got, want := m.RuneIndex, 2; got != want {
		t.Fatalf("match index = %d, want %d", got, want)
	}
}

func TestMinRequiredLengthShortCircuits(t *testing.T) {
	re := MustCompile(`abc`)
	if got, want := re.code.FindOptimizations.MinRequiredLength, 3; got != want {
		t.Fatalf("MinRequiredLength = %d, want %d", got, want)
	}
	m, err := re.FindStringMatch("ab")
	if err != nil {
		t.Fatalf("FindStringMatch failed: %v", err)
	}
	if m != nil {
		t.Fatalf("unexpected match %q", m.String())
	}
}

func TestStringPrefixFilterFindStringMatchStartingAtInvalidBoundary(t *testing.T) {
	re := MustCompile(`abc`)
	if re.stringPrefixFilter == nil {
		t.Fatal("expected string prefix filter")
	}
	if _, err := re.FindStringMatchStartingAt("aéabc", 2); err == nil {
		t.Fatal("expected invalid rune boundary error")
	}
}

func TestStringPrefixFilterFindStringMatchCandidate(t *testing.T) {
	re := MustCompile(`abc`)
	if re.stringPrefixFilter == nil {
		t.Fatal("expected string prefix filter")
	}
	m, err := re.FindStringMatch("xxabc")
	if err != nil {
		t.Fatalf("FindStringMatch failed: %v", err)
	}
	if m == nil {
		t.Fatal("expected match")
	}
	if got, want := m.RuneIndex, 2; got != want {
		t.Fatalf("match index = %d, want %d", got, want)
	}
}

func TestFindOptimizationRepeatPrefixNullableFixedDoesNotUseLiteralAfterLoop(t *testing.T) {
	re := MustCompile(`(\d+)(-)?b.c`)
	if re.stringPrefixFilter != nil {
		t.Fatal("did not expect string prefix filter")
	}
	if got, notWant := re.code.FindOptimizations.FindMode, syntax.LiteralAfterLoop_LeftToRight; got == notWant {
		t.Fatalf("FindMode = %v, should not use nullable fixed suffix as literal-after-loop prefix", got)
	}

	m, err := re.FindStringMatch("1-b.c")
	if err != nil {
		t.Fatalf("FindStringMatch failed: %v", err)
	}
	if m == nil {
		t.Fatal("expected match")
	}
	if got, want := m.String(), "1-b.c"; got != want {
		t.Fatalf("match = %q, want %q", got, want)
	}
}

func TestStringPrefixFilterMatchesUnoptimizedResults(t *testing.T) {
	tests := []struct {
		name     string
		pattern  string
		options  []CompileOption
		wantMode syntax.FindNextStartingPositionMode
		inputs   []string
		startAts []int
	}{
		{
			name:     "leading set",
			pattern:  `[a-c]`,
			wantMode: syntax.LeadingSet_LeftToRight,
			inputs: []string{
				"a",
				"zzc",
				"ééb",
				"zzz",
				"",
			},
			startAts: []int{0, 1, 2, 4},
		},
		{
			name:     "leading string",
			pattern:  `abc\d+`,
			wantMode: syntax.LeadingString_LeftToRight,
			inputs: []string{
				"abc123",
				"xxabc123",
				"xxabc",
				"éabc123",
				"ababc123",
			},
			startAts: []int{0, 1, 2},
		},
		{
			name:     "leading string ignore case",
			pattern:  `(?i)abc\d+`,
			wantMode: syntax.LeadingString_OrdinalIgnoreCase_LeftToRight,
			inputs: []string{
				"ABC123",
				"xxAbC123",
				"xxabc",
				"éABC123",
			},
			startAts: []int{0, 1, 2},
		},
		{
			name:     "leading strings",
			pattern:  `(?:apple|tiger)\d+`,
			options:  []CompileOption{OptionIsCodeGen()},
			wantMode: syntax.LeadingStrings_LeftToRight,
			inputs: []string{
				"apple42",
				"xxxtiger7",
				"xxapple",
				"ééapple42",
				"tiger apple42",
			},
			startAts: []int{0, 1, 2, 4},
		},
		{
			name:     "leading strings ignore case",
			pattern:  `(?i:apple|tiger)\d+`,
			options:  []CompileOption{OptionIsCodeGen()},
			wantMode: syntax.LeadingStrings_OrdinalIgnoreCase_LeftToRight,
			inputs: []string{
				"APPLE42",
				"xxxTiGeR7",
				"xxAPPLE",
				"ééApple42",
			},
			startAts: []int{0, 1, 2, 4},
		},
		{
			name:     "fixed distance char",
			pattern:  `.q.`,
			wantMode: syntax.FixedDistanceChar_LeftToRight,
			inputs: []string{
				"xq1",
				"zzxq1",
				"zqz xq1",
				"éq1",
				"qq",
			},
			startAts: []int{0, 1, 2},
		},
		{
			name:     "fixed distance string",
			pattern:  `..abc\d`,
			wantMode: syntax.FixedDistanceString_LeftToRight,
			inputs: []string{
				"xxabc1",
				"zzxxabc1",
				"éxabc1",
				"xxabc",
				"0abc xxabc1",
			},
			startAts: []int{0, 1, 2, 5},
		},
		{
			name:     "literal after loop char",
			pattern:  `\d*@\w+`,
			wantMode: syntax.LiteralAfterLoop_LeftToRight,
			inputs: []string{
				"123@abc",
				"xx123@abc",
				"xxx@abc",
				"123 abc",
				"é123@abc",
			},
			startAts: []int{0, 1, 2},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			optimized := MustCompile(tt.pattern, tt.options...)
			if optimized.stringPrefixFilter == nil {
				t.Fatalf("expected string prefix filter, FindMode = %v", optimized.code.FindOptimizations.FindMode)
			}
			if got := optimized.code.FindOptimizations.FindMode; got != tt.wantMode {
				t.Fatalf("FindMode = %v, want %v", got, tt.wantMode)
			}

			unoptimized := MustCompile(tt.pattern, tt.options...)
			unoptimized.stringPrefixFilter = nil

			for _, input := range tt.inputs {
				assertEquivalentStringMatchAPIs(t, optimized, unoptimized, input)
				for _, startAt := range tt.startAts {
					if startAt <= len(input) && isStringRuneBoundary(input, startAt) {
						assertEquivalentStringMatchStartingAt(t, optimized, unoptimized, input, startAt)
					}
				}
			}
		})
	}
}

func assertEquivalentStringMatchAPIs(t *testing.T, optimized, unoptimized *Regexp, input string) {
	t.Helper()

	gotMatchString, gotErr := optimized.MatchString(input)
	wantMatchString, wantErr := unoptimized.MatchString(input)
	if (gotErr != nil) != (wantErr != nil) || gotMatchString != wantMatchString {
		t.Fatalf("MatchString(%q) = (%v, %v), want (%v, %v)", input, gotMatchString, gotErr, wantMatchString, wantErr)
	}

	gotMatch, gotErr := optimized.FindStringMatch(input)
	wantMatch, wantErr := unoptimized.FindStringMatch(input)
	assertSameMatchResult(t, "FindStringMatch", input, gotMatch, gotErr, wantMatch, wantErr)

	gotIndexes, gotErr := optimized.FindAllStringIndex(input, -1)
	wantIndexes, wantErr := unoptimized.FindAllStringIndex(input, -1)
	if (gotErr != nil) != (wantErr != nil) || !sameStringIndexes(gotIndexes, wantIndexes) {
		t.Fatalf("FindAllStringIndex(%q) = (%v, %v), want (%v, %v)", input, gotIndexes, gotErr, wantIndexes, wantErr)
	}
}

func assertEquivalentStringMatchStartingAt(t *testing.T, optimized, unoptimized *Regexp, input string, startAt int) {
	t.Helper()

	gotMatch, gotErr := optimized.FindStringMatchStartingAt(input, startAt)
	wantMatch, wantErr := unoptimized.FindStringMatchStartingAt(input, startAt)
	assertSameMatchResult(t, "FindStringMatchStartingAt", input, gotMatch, gotErr, wantMatch, wantErr)
}

func assertSameMatchResult(t *testing.T, api, input string, got *Match, gotErr error, want *Match, wantErr error) {
	t.Helper()

	if (gotErr != nil) != (wantErr != nil) {
		t.Fatalf("%s(%q) error = %v, want %v", api, input, gotErr, wantErr)
	}
	if gotErr != nil {
		return
	}
	if (got == nil) != (want == nil) {
		t.Fatalf("%s(%q) match = %v, want %v", api, input, matchSummary(got), matchSummary(want))
	}
	if got == nil {
		return
	}

	gotByteIndex, gotByteLength := got.ByteRange()
	wantByteIndex, wantByteLength := want.ByteRange()
	if got.String() != want.String() ||
		got.RuneIndex != want.RuneIndex ||
		got.RuneLength != want.RuneLength ||
		gotByteIndex != wantByteIndex ||
		gotByteLength != wantByteLength {
		t.Fatalf("%s(%q) match = %v, want %v", api, input, matchSummary(got), matchSummary(want))
	}
}

func matchSummary(m *Match) string {
	if m == nil {
		return "<nil>"
	}
	byteIndex, byteLength := m.ByteRange()
	return m.String() + " runeIndex=" + strconv.Itoa(m.RuneIndex) + " runeLength=" + strconv.Itoa(m.RuneLength) +
		" byteIndex=" + strconv.Itoa(byteIndex) + " byteLength=" + strconv.Itoa(byteLength)
}

func sameStringIndexes(a, b [][]int) bool {
	if len(a) != len(b) {
		return false
	}
	for i := range a {
		if len(a[i]) != len(b[i]) {
			return false
		}
		for j := range a[i] {
			if a[i][j] != b[i][j] {
				return false
			}
		}
	}
	return true
}

func TestNestedQuantifierReduction(t *testing.T) {
	tests := []struct {
		pattern, input, dotnet, want string
	}{
		// greedy
		{`(?:a{2,6}){1,2}`, "aaaaaaa", "aaaaaaa", "aaaaaa"},
		{`(?:a{2,6}){2}`, "aaaaaaa", "aaaaaaa", "aaaaaaa"},
		{`(?:a{2,}){1,2}`, "aaaaaaa", "aaaaaaa", "aaaaaaa"},
		{`(?:a{1,3}){1,2}`, "aaaaaaa", "aaaaaa", "aaaaaa"},
		{`(?:(?:[ab]{2,6}){1,2})+`, "abababa", "abababa", "ababab"},
		{`(?:a{2,6}){1,2}b`, "aaaaaaab", "aaaaaaab", "aaaaaaab"},
		// lazy
		{`^(?:.{2,}?){2,}?a`, "bbbbbaa", "bbbbba", "bbbbbaa"},
		{`^(?:.{2,4}?){1,2}?a`, "bbbaa", "bbba", "bbbaa"},
		{`^(?:.{1,2}?){1,2}?a`, "bbbaa", "bbba", "bbba"},
		// Something optional follows, so the match doesn't have to be the longest.
		{`(?:a{2,4})+b?`, "aaaaab", "aaaaab", "aaaa"},
		{`(?:a{2,4})+(?:b|)`, "aaaaab", "aaaaab", "aaaa"},
		{`(?:a{2,4})+b?c?`, "aaaaab", "aaaaab", "aaaa"},
		{`(?:a{2,4})+b??`, "aaaaab", "aaaaa", "aaaa"},
		{`(?:a{2,4})+b?$`, "aaaaab", "aaaaab", "aaaaab"},
		{`(?:a{2,4})+b?\b`, "aaaaab", "aaaaab", "aaaaab"},
		{`^(?:a{2,4}?)+?b??`, "aaaaab", "aa", "aa"},
		// adjacent loops
		{`(?:a{3,6})+a?`, "aaaaaaaa", "aaaaaaaa", "aaaaaaa"},
		{`a?(?:a{3,6})+`, "aaaaaaaaa", "aaaaaaaaa", "aaaaaaa"},
		{`a+(?:a{3,6})+`, "aaaaaaaa", "aaaaaaaa", "aaaaaaaa"},
		{`(?:a{3,6})+a+`, "aaaaaaaa", "aaaaaaaa", "aaaaaaaa"},
		{`(?:a{2,4})+aab`, "aaaaab", "aaaaab", "aaaaab"},
		{`(?:a{2,4})+(?:a{2,4})+`, "aaaaaaaaa", "aaaaaaaaa", "aaaaaaaaa"},
		{`(?:a{5,10})+(?:a{2,4})+`, "aaaaaaaaaaaaaaa", "aaaaaaaaaaaaaaa", "aaaaaaaaaaaaaa"},
		{`^a+?(?:a{2,4}?)+?(?:ab|b)`, "aaaaaab", "aaaaaab", "aaaaaab"},
		{`a{1,4}(?:a{2,4})+`, "aaaaaaaaa", "aaaaaaaaa", "aaaaaaaa"},
		{`a{0,4}(?:a{2,4})+`, "aaaaaaaaa", "aaaaaaaaa", "aaaaaaaa"},
	}
	for _, tt := range tests {
		for _, opt := range []RegexOptions{None, RE2, ECMAScript} {
			want := tt.want
			if opt == None {
				want = tt.dotnet
			}
			m, err := MustCompile(tt.pattern, opt).FindStringMatch(tt.input)
			if err != nil {
				t.Fatal(err)
			}
			got := ""
			if m != nil {
				got = m.String()
			}
			if got != want {
				t.Errorf("%s (options %d) on %q = %q, want %q", tt.pattern, opt, tt.input, got, want)
			}
		}
	}
}

// Nested quantifiers follow Go in RE2 mode and Node in ECMAScript mode. If those don't support
// something in the pattern, the match is the same as in the default mode.
func TestNestedQuantifierExtensions(t *testing.T) {
	const none, invalid = "no match", "compile error"
	tests := []struct {
		pattern, input, dflt, re2, ecma string
	}{
		{`(?:a{2,4})+`, "aaaaa", "aaaaa", "aaaa", "aaaa"},
		{`^(?>(?:a{2,4})+)$`, "aaaaa", "aaaaa", "aaaaa", "aaaaa"},
		{`^(?:a{2,4})++$`, "aaaaa", "aaaaa", "aaaaa", invalid},
		{`^(?=((?:a{2,4})+))\1$`, "aaaaa", "aaaaa", "aaaaa", none},
		// It doesn't matter where in the pattern the extension is.
		{`(?:a{2,4})+(?!b)`, "aaaaa", "aaaaa", "aaaaa", "aaaa"},
		{`(?<!b)(?:a{2,4})+`, "aaaaa", "aaaaa", "aaaaa", "aaaa"},
		{`(?<=^(?:a{2,4})+)b`, "aaaaab", "b", "b", "b"},
		{`(c?)(?:a{2,4})+\1`, "aaaaa", "aaaaa", "aaaaa", "aaaa"},
		{`(c)?(?:a{2,4})+(?(1)c|b?)`, "aaaaa", "aaaaa", "aaaaa", "aaaaa"},
		{`(?:a{2,4})+(?(?=b)b|c?)`, "aaaaa", "aaaaa", "aaaaa", "aaaaa"},
		{`\G(?:a{2,4})+`, "aaaaa", "aaaaa", "aaaaa", none},         // \G is a G in ECMAScript
		{`(?:a{2,4})+[b-d-[c]]?`, "aaaaa", "aaaaa", "aaaaa", none}, // ECMAScript has no subtraction
		{`(?<x>c)?(?<-x>c)?(?:a{2,4})+`, "aaaaa", "aaaaa", "aaaaa", invalid},
		{`(?<x>(?:a{2,4})+)`, "aaaaa", "aaaaa", "aaaa", "aaaa"},
	}
	// Go and Node can't match from right to left.
	for _, opt := range []RegexOptions{RE2, ECMAScript} {
		m, err := MustCompile(`(?:a{2,4})+`, opt|RightToLeft).FindStringMatch("aaaaa")
		if err != nil || m == nil || m.String() != "aaaaa" {
			t.Errorf("right to left (options %d): got %v, %v", opt, m, err)
		}
	}
	for _, tt := range tests {
		for _, mode := range []struct {
			opt  RegexOptions
			want string
		}{{None, tt.dflt}, {RE2, tt.re2}, {ECMAScript, tt.ecma}} {
			got := none
			if re, err := Compile(tt.pattern, mode.opt); err != nil {
				got = invalid
			} else if m, err := re.FindStringMatch(tt.input); err != nil {
				t.Fatal(err)
			} else if m != nil {
				got = m.String()
			}
			if got != mode.want {
				t.Errorf("%s (options %d) on %q = %q, want %q", tt.pattern, mode.opt, tt.input, got, mode.want)
			}
		}
	}
}

var longPatterns = []struct {
	name  string
	build func(n int) string
}{
	{"a?", func(n int) string { return strings.Repeat("a?", n) }},
	{"[ab]", func(n int) string { return strings.Repeat("[ab]", n) }},
	{"nested loops", func(n int) string { return strings.Repeat("(?:a{2,4})+", n) }},
	{"separate nested loops", func(n int) string { return strings.Repeat("(?:a{2,4})+b", n) }},
	{"nested loop and a?", func(n int) string { return "(?:a{2,4})+" + strings.Repeat("a?", n) }},
	{"nested groups", func(n int) string { return strings.Repeat("(?:", n) + "a{2,4}" + strings.Repeat(")+", n) }},
	{"alternations", func(n int) string { return strings.Repeat("(?:(?:a{2,4})+|bc)", n) }},
}

func TestCompileAllocationsAreLinear(t *testing.T) {
	for _, tt := range longPatterns {
		for _, opt := range []RegexOptions{None, RE2, ECMAScript} {
			allocs := func(n int) float64 {
				return testing.AllocsPerRun(1, func() { MustCompile(tt.build(n), opt) })
			}
			if small, large := allocs(128), allocs(1024); large > 10*small {
				t.Errorf("%s (options %d): %v allocations for 128, %v for 1024", tt.name, opt, small, large)
			}
		}
	}
}

func BenchmarkCompileLongPattern(b *testing.B) {
	for _, tt := range longPatterns {
		for _, opt := range []RegexOptions{None, RE2, ECMAScript} {
			for _, n := range []int{64, 256, 1024, 4096} {
				if tt.name == "nested groups" && n > 1024 {
					continue
				}
				pattern := tt.build(n)
				b.Run(fmt.Sprintf("%s/options=%d/%d", tt.name, opt, n), func(b *testing.B) {
					b.ReportAllocs()
					for b.Loop() {
						MustCompile(pattern, opt)
					}
				})
			}
		}
	}
}

var nestedQuantifierBenchmarks = []struct {
	pattern, suffix string
	want            bool
}{
	{`^(?:a{2,4})+$`, "", true},
	{`^(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`^(?:a{2,4}?)+?(?:a|aa)$`, "x", false},
	{`^(?:[ab]{2,6}){3,5000}(?:a|aa)$`, "x", false},
	{`^(?:(?:a{2,4}){2,4})+(?:a|aa)$`, "x", false},
	{`(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`(?:a{2,4})+b`, "x", false},
	// deeper nesting
	{`^(?:(?:a{2,4}){2,3})+$`, "", true},
	{`^(?:(?:a{2,4}){2,3})+$`, "x", false},
	{`^(?:(?:(?:a{2,4}){2,3}){2,3})+$`, "x", false},
	{`^(?:a?(?:a{2,4})+)+$`, "x", false},
	// adjacent loops
	{`^a+(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`^(?:a{2,4})+a+(?:a|aa)$`, "x", false},
	{`^a+?(?:a{2,4}?)+?(?:a|aa)$`, "x", false},
	{`^(?:a{2,4}){1,20}(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`^(?:a{2,4})+(?:a{3,6})+(?:a|aa)$`, "x", false},
	{`^(?:a{2,4})+aa(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`a??(?:a{4,10}?)+?a*?(?:a|aa)$`, "x", false},
	{`^(?:a{3,6})+a{0,20}(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`^a?(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`^a{0,20}(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`(?:a{2,4})+ab`, "x", false},
	{`a(?:a{2,4})+(?:a|aa)$`, "x", false},
	{`(?:a{2,4})+aab`, "x", false},
}

// These take linear time, and don't run into the backtracking stack limit.
func TestNestedQuantifierLongInput(t *testing.T) {
	for _, tt := range nestedQuantifierBenchmarks {
		for _, opt := range []RegexOptions{None, RE2, ECMAScript, RE2 | RightToLeft} {
			if opt&RightToLeft != 0 && !strings.HasPrefix(tt.pattern, "^") {
				continue
			}
			got, err := MustCompile(tt.pattern, opt).MatchString(strings.Repeat("a", 200000) + tt.suffix)
			if err != nil || got != tt.want {
				t.Errorf("%s (options %d) = %t, %v, want %t", tt.pattern, opt, got, err, tt.want)
			}
		}
	}
}

func BenchmarkNestedQuantifier(b *testing.B) {
	for _, tt := range nestedQuantifierBenchmarks {
		re := MustCompile(tt.pattern, RE2)
		for _, n := range []int{16, 24, 32, 1000} {
			input := strings.Repeat("a", n) + tt.suffix
			b.Run(fmt.Sprintf("%s/%d", tt.pattern, n), func(b *testing.B) {
				for b.Loop() {
					if got, err := re.MatchString(input); err != nil || got != tt.want {
						b.Fatal(got, err)
					}
				}
			})
		}
	}
}
