package compat

import (
	"fmt"
	"reflect"
	"regexp"
	"strings"
	"testing"

	regexp2 "github.com/dlclark/regexp2/v2"
)

func TestRegexpMethodsMatchStdlib(t *testing.T) {
	std := regexp.MustCompile(`a(x*)b`)
	re := MustCompile(`a(x*)b`)
	input := "zzaxb zzaxxxb zzab"

	if got, want := re.MatchString(input), std.MatchString(input); got != want {
		t.Fatalf("MatchString() = %v, want %v", got, want)
	}
	if got, want := re.Match([]byte(input)), std.Match([]byte(input)); got != want {
		t.Fatalf("Match() = %v, want %v", got, want)
	}
	if got, want := re.MatchReader(strings.NewReader(input)), std.MatchReader(strings.NewReader(input)); got != want {
		t.Fatalf("MatchReader() = %v, want %v", got, want)
	}

	assertEqual(t, "Find", re.Find([]byte(input)), std.Find([]byte(input)))
	assertEqual(t, "FindIndex", re.FindIndex([]byte(input)), std.FindIndex([]byte(input)))
	assertEqual(t, "FindString", re.FindString(input), std.FindString(input))
	assertEqual(t, "FindStringIndex", re.FindStringIndex(input), std.FindStringIndex(input))
	assertEqual(t, "FindReaderIndex", re.FindReaderIndex(strings.NewReader(input)), std.FindReaderIndex(strings.NewReader(input)))
	assertEqual(t, "FindSubmatch", re.FindSubmatch([]byte(input)), std.FindSubmatch([]byte(input)))
	assertEqual(t, "FindSubmatchIndex", re.FindSubmatchIndex([]byte(input)), std.FindSubmatchIndex([]byte(input)))
	assertEqual(t, "FindStringSubmatch", re.FindStringSubmatch(input), std.FindStringSubmatch(input))
	assertEqual(t, "FindStringSubmatchIndex", re.FindStringSubmatchIndex(input), std.FindStringSubmatchIndex(input))
	assertEqual(t, "FindReaderSubmatchIndex", re.FindReaderSubmatchIndex(strings.NewReader(input)), std.FindReaderSubmatchIndex(strings.NewReader(input)))
	assertEqual(t, "FindAll", re.FindAll([]byte(input), -1), std.FindAll([]byte(input), -1))
	assertEqual(t, "FindAllIndex", re.FindAllIndex([]byte(input), -1), std.FindAllIndex([]byte(input), -1))
	assertEqual(t, "FindAllString", re.FindAllString(input, -1), std.FindAllString(input, -1))
	assertEqual(t, "FindAllStringIndex", re.FindAllStringIndex(input, -1), std.FindAllStringIndex(input, -1))
	assertEqual(t, "FindAllSubmatch", re.FindAllSubmatch([]byte(input), -1), std.FindAllSubmatch([]byte(input), -1))
	assertEqual(t, "FindAllSubmatchIndex", re.FindAllSubmatchIndex([]byte(input), -1), std.FindAllSubmatchIndex([]byte(input), -1))
	assertEqual(t, "FindAllStringSubmatch", re.FindAllStringSubmatch(input, -1), std.FindAllStringSubmatch(input, -1))
	assertEqual(t, "FindAllStringSubmatchIndex", re.FindAllStringSubmatchIndex(input, -1), std.FindAllStringSubmatchIndex(input, -1))
}

func TestAppendToByteMatchPreservesInput(t *testing.T) {
	const pattern = `(ab)c`
	std := regexp.MustCompile(pattern)
	re := MustCompile(pattern)
	for _, tt := range []struct {
		name string
		find func(Matcher, []byte) []byte
	}{
		{"Find", func(r Matcher, b []byte) []byte { return r.Find(b) }},
		{"FindAll", func(r Matcher, b []byte) []byte { return r.FindAll(b, -1)[0] }},
		{"FindSubmatch", func(r Matcher, b []byte) []byte { return r.FindSubmatch(b)[1] }},
		{"FindAllSubmatch", func(r Matcher, b []byte) []byte { return r.FindAllSubmatch(b, -1)[0][1] }},
	} {
		t.Run(tt.name, func(t *testing.T) {
			input, control := []byte("abcabc"), []byte("abcabc")
			match, want := tt.find(re, input), tt.find(std, control)
			assertEqual(t, tt.name, append(match, '!'), append(want, '!'))
			assertEqual(t, "input after append", string(input), string(control))
		})
	}
}

func TestRegexpMethodsReturnNilWhenNoMatch(t *testing.T) {
	std := regexp.MustCompile(`x+`)
	re := MustCompile(`x+`)
	input := "abc"

	assertEqual(t, "Find", re.Find([]byte(input)), std.Find([]byte(input)))
	assertEqual(t, "FindIndex", re.FindIndex([]byte(input)), std.FindIndex([]byte(input)))
	assertEqual(t, "FindString", re.FindString(input), std.FindString(input))
	assertEqual(t, "FindStringIndex", re.FindStringIndex(input), std.FindStringIndex(input))
	assertEqual(t, "FindSubmatch", re.FindSubmatch([]byte(input)), std.FindSubmatch([]byte(input)))
	assertEqual(t, "FindSubmatchIndex", re.FindSubmatchIndex([]byte(input)), std.FindSubmatchIndex([]byte(input)))
	assertEqual(t, "FindStringSubmatch", re.FindStringSubmatch(input), std.FindStringSubmatch(input))
	assertEqual(t, "FindStringSubmatchIndex", re.FindStringSubmatchIndex(input), std.FindStringSubmatchIndex(input))
	assertEqual(t, "FindAllString", re.FindAllString(input, -1), std.FindAllString(input, -1))
	assertEqual(t, "FindAllString n=0", re.FindAllString("xxx", 0), std.FindAllString("xxx", 0)) //nolint:staticcheck
}

func TestRegexpFindAllMethodsReturnNilWhenNoMatchWithLimit(t *testing.T) {
	// `a\d` gets past the literal prefilter on "abc" but does not match, so
	// the FindAllStringIndex path reaches the match loop too.
	for _, pattern := range []string{`x+`, `a\d`} {
		std := regexp.MustCompile(pattern)
		re := MustCompile(pattern)
		input := "abc"

		for _, n := range []int{1, 2} {
			name := fmt.Sprintf("%s n=%d ", pattern, n)
			assertEqual(t, name+"FindAll", re.FindAll([]byte(input), n), std.FindAll([]byte(input), n))
			assertEqual(t, name+"FindAllIndex", re.FindAllIndex([]byte(input), n), std.FindAllIndex([]byte(input), n))
			assertEqual(t, name+"FindAllString", re.FindAllString(input, n), std.FindAllString(input, n))
			assertEqual(t, name+"FindAllStringIndex", re.FindAllStringIndex(input, n), std.FindAllStringIndex(input, n))
			assertEqual(t, name+"FindAllSubmatch", re.FindAllSubmatch([]byte(input), n), std.FindAllSubmatch([]byte(input), n))
			assertEqual(t, name+"FindAllSubmatchIndex", re.FindAllSubmatchIndex([]byte(input), n), std.FindAllSubmatchIndex([]byte(input), n))
			assertEqual(t, name+"FindAllStringSubmatch", re.FindAllStringSubmatch(input, n), std.FindAllStringSubmatch(input, n))
			assertEqual(t, name+"FindAllStringSubmatchIndex", re.FindAllStringSubmatchIndex(input, n), std.FindAllStringSubmatchIndex(input, n))
		}
	}
}

func TestRegexpMethodsUseByteIndexes(t *testing.T) {
	std := regexp.MustCompile(`é(.)`)
	re := MustCompile(`é(.)`, regexp2.RE2)
	input := "aé𐐷z"

	assertEqual(t, "FindStringIndex", re.FindStringIndex(input), std.FindStringIndex(input))
	assertEqual(t, "FindStringSubmatchIndex", re.FindStringSubmatchIndex(input), std.FindStringSubmatchIndex(input))
	assertEqual(t, "FindAllIndex", re.FindAllIndex([]byte(input), -1), std.FindAllIndex([]byte(input), -1))
	assertEqual(t, "FindAllStringSubmatchIndex", re.FindAllStringSubmatchIndex(input, -1), std.FindAllStringSubmatchIndex(input, -1))
	assertEqual(t, "FindReaderSubmatchIndex", re.FindReaderSubmatchIndex(strings.NewReader(input)), std.FindReaderSubmatchIndex(strings.NewReader(input)))
}

func TestRegexpMethodsHandleInvalidUTF8Bytes(t *testing.T) {
	std := regexp.MustCompile(`.`)
	re := MustCompile(`.`)
	input := []byte{'a', 0xff, 'b'}

	assertEqual(t, "FindAll", re.FindAll(input, -1), std.FindAll(input, -1))
	assertEqual(t, "FindAllIndex", re.FindAllIndex(input, -1), std.FindAllIndex(input, -1))
	assertEqual(t, "FindAllSubmatchIndex", re.FindAllSubmatchIndex(input, -1), std.FindAllSubmatchIndex(input, -1))
}

func TestRegexpMethodsHandleEmptyMatches(t *testing.T) {
	input := "abc"
	for _, pattern := range []string{`a*`, `.*?`, `(|b)`} {
		std := regexp.MustCompile(pattern)
		re := MustCompile(pattern)

		assertEqual(t, pattern+" FindAllString", re.FindAllString(input, -1), std.FindAllString(input, -1))
		assertEqual(t, pattern+" FindAllString limited", re.FindAllString(input, 2), std.FindAllString(input, 2))
		assertEqual(t, pattern+" FindAllStringIndex", re.FindAllStringIndex(input, -1), std.FindAllStringIndex(input, -1))
		assertEqual(t, pattern+" FindAllStringSubmatchIndex", re.FindAllStringSubmatchIndex(input, -1), std.FindAllStringSubmatchIndex(input, -1))
	}
}

func TestWrapAndUnwrap(t *testing.T) {
	base := regexp2.MustCompile(`x`)
	re := Wrap(base)
	if re.Unwrap() != base {
		t.Fatal("Unwrap did not return wrapped regexp")
	}
	if got, want := re.String(), base.String(); got != want {
		t.Fatalf("String() = %q, want %q", got, want)
	}
}

func assertEqual(t *testing.T, name string, got, want any) {
	t.Helper()
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("%s = %#v, want %#v", name, got, want)
	}
}

func TestRegexpNamedCaptureOrderMatchesStdlib(t *testing.T) {
	pattern := `(?<first>a)(b)?`
	std := regexp.MustCompile(pattern)
	re := MustCompile(pattern, regexp2.RE2)
	for _, input := range []string{"a", "ab", "xab"} {
		assertEqual(t, "FindStringSubmatch", re.FindStringSubmatch(input), std.FindStringSubmatch(input))
		assertEqual(t, "FindStringSubmatchIndex", re.FindStringSubmatchIndex(input), std.FindStringSubmatchIndex(input))
		assertEqual(t, "FindAllStringSubmatch", re.FindAllStringSubmatch(input, -1), std.FindAllStringSubmatch(input, -1))
		assertEqual(t, "FindAllStringSubmatchIndex", re.FindAllStringSubmatchIndex(input, -1), std.FindAllStringSubmatchIndex(input, -1))
	}
}
