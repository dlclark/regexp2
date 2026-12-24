package regexp2

import (
	"slices"
	"testing"
)

// The lengths have to come in the order in which plain backtracking first reaches them.
func TestNestedRepsOrder(t *testing.T) {
	// backtrack appends every new length that (X{m,n}){p,q} tries on limit characters.
	var backtrack func(l nestedReps, lazy bool, limit, count, length int64, got []int64) []int64
	backtrack = func(l nestedReps, lazy bool, limit, count, length int64, got []int64) []int64 {
		stop := func() {
			if count >= l.p && !slices.Contains(got, length) {
				got = append(got, length)
			}
		}
		if lazy {
			stop()
		}
		if count < l.q {
			longest := min(l.n, limit-length)
			for i := l.m; i <= longest; i++ {
				taken := i
				if !lazy {
					taken = longest - (i - l.m)
				}
				got = backtrack(l, lazy, limit, count+1, length+taken, got)
			}
		}
		if !lazy {
			stop()
		}
		return got
	}

	for _, lazy := range []bool{false, true} {
		for m := int64(2); m <= 4; m++ {
			for _, n := range []int64{4, 5, 6, 7, 8, 9, 10, noLimit} {
				if n < 2*m || !lazy && n == noLimit {
					continue
				}
				for p := int64(0); p <= 4; p++ {
					for _, q := range []int64{1, 2, 3, 4, 5, 6, noLimit} {
						if q < p {
							continue
						}
						l := nestedReps{m: m, n: n, p: p, q: q}
						for limit := int64(0); limit <= 17; limit++ {
							want := backtrack(l, lazy, limit, 0, 0, nil)
							var got []int64
							length := p * m
							if !lazy {
								length = l.greedyFirst(limit)
							} else if length > limit {
								length = -1
							}
							for length >= 0 && len(got) <= len(want) {
								got = append(got, length)
								if lazy {
									length = l.lazyNext(length, limit)
								} else {
									length = l.greedyNext(length, limit)
								}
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
