package regexp2

import (
	"math"

	"github.com/dlclark/regexp2/v2/syntax"
)

// nestedReps describes (X{m,n}){p,q} where X matches one character.
//
// Nothing inside the loop captures, so the rest of the pattern only sees how many characters the
// loop took. Many ways of splitting them into iterations give the same length, and if the rest
// failed after a length once, it fails again. So it's enough to try each length once, in the order
// in which backtracking would first reach it. That order isn't always descending or ascending:
// (?:a{2,4})+ on 7 a's tries 7, 6, 4, 5, 3, 2.
//
// The first split to reach a length is the one that comes first in backtracking order, so the
// length alone is enough to work out that split and then the next length.
//
// Greedy and lazy loops need m >= 2 and n >= 2*m, which leaves no gaps between the lengths that
// j and j+1 iterations can take. A max of math.MaxInt32 means no limit.
type nestedReps struct {
	m, n, p, q int64
}

const noLimit = math.MaxInt32

// Greedy loops (n is finite)
//
// The first split of a length starts with as many full iterations as possible, u of them. It goes
// on in one of these ways, where m <= c < n:
//
//	nothing                       if u >= p
//	c                             if u >= p-1
//	c, m                          if u >= p-1, where c+m > n
//	c, m, m, ... (p iterations)   if u < p-1
//
// Splits with a larger u come first, then those with a larger c, then those with more iterations.

// greedyFirst returns the first length to try out of those up to limit, or -1.
func (l nestedReps) greedyFirst(limit int64) int64 {
	if limit < l.p*l.m {
		return -1
	}
	u := limit / l.n
	if u < l.p {
		u = (limit - l.p*l.m) / (l.n - l.m)
	}
	return l.greedyBlock(min(u, l.q), limit)
}

// greedyBlock returns the first length up to limit whose split has u full iterations or fewer.
func (l nestedReps) greedyBlock(u, limit int64) int64 {
	if u < 0 {
		return -1
	}
	if u < l.q {
		c := min(l.n-1, limit-u*l.n-max(l.p-u-1, 0)*l.m)
		if c >= l.m {
			return l.greedyPartial(u, c, limit)
		}
	}
	// Only possible with u >= p: with fewer, the limit always leaves room for a partial iteration.
	return u * l.n
}

// greedyPartial returns the first length up to limit for u full iterations and then c.
func (l nestedReps) greedyPartial(u, c, limit int64) int64 {
	length := u*l.n + c
	if u < l.p-1 {
		return length + (l.p-u-1)*l.m
	}
	if u+2 <= l.q && c+l.m > l.n && length+l.m <= limit {
		return length + l.m
	}
	return length
}

// greedyNext returns the length to try after length, or -1.
func (l nestedReps) greedyNext(length, limit int64) int64 {
	var c int64
	u := length / l.n
	if u >= l.p {
		c = length - u*l.n
		if c == 0 {
			return l.greedyBlock(u-1, limit)
		}
		if c < l.m {
			// Too short for an iteration, so the split is u-1 full ones, c+n-m, m.
			return length - l.m
		}
	} else {
		extra := length - l.p*l.m
		u = extra / (l.n - l.m)
		c = l.m + extra%(l.n-l.m)
	}
	if c > l.m {
		return l.greedyPartial(u, c-1, limit)
	}
	if u >= l.p {
		return u * l.n
	}
	return l.greedyBlock(u-1, limit)
}

// Lazy loops
//
// These first add iterations of m, up to t of them. Then they make the last of the t iterations
// longer (c, where m < c <= n), and add iterations again. Most of the lengths that gives were
// already reached with more iterations of m. What's left for each t and c is
//
//	t-1 times m, c                  if t >= p, and c < 2*m or t == q
//	t-1 times m, c, q-t times n     if t < q
//
// in that order. Splits with a larger t come first, then those with a smaller c.

// lazyNext returns the length to try after length, or -1. The first length is p*m.
func (l nestedReps) lazyNext(length, limit int64) int64 {
	var t, c int64
	if l.q != noLimit && length > l.q*l.m {
		extra := length - l.q*l.m - 1
		t = l.q - extra/(l.n-l.m)
		c = l.m + 1 + extra%(l.n-l.m)
	} else {
		t = length / l.m
		c = l.m + length%l.m
		if c == l.m {
			if t < l.q && length+l.m <= limit {
				return length + l.m
			}
		} else if next, ok := l.lazyFull(t, c, limit); ok {
			return next
		}
	}

	for c++; t > 0; t, c = t-1, l.m+1 {
		if c <= l.n {
			next := (t-1)*l.m + c
			if t >= l.p && (c < 2*l.m || t == l.q) && next <= limit {
				return next
			}
			if next, ok := l.lazyFull(t, c, limit); ok {
				return next
			}
		}
		if t < l.p && c == l.m+1 {
			break // a smaller t only gives greater lengths
		}
	}
	return -1
}

// lazyFull returns the length of t-1 iterations of m, one of c, and the rest of n.
func (l nestedReps) lazyFull(t, c, limit int64) (int64, bool) {
	if t >= l.q || l.q == noLimit || l.n == noLimit {
		return 0, false
	}
	length := (t-1)*l.m + c + (l.q-t)*l.n
	return length, length <= limit
}

func (r *Runner) nestedReps() nestedReps {
	return nestedReps{m: int64(r.operand(2)), n: int64(r.operand(3)), p: int64(r.operand(4)), q: int64(r.operand(5))}
}

func (r *Runner) nestedloopIsLazy() bool {
	op := syntax.InstOp(r.operand(0))
	return op == syntax.Onelazy || op == syntax.Notonelazy || op == syntax.Setlazy
}

// nestedloopScan moves over at most count characters that match the body, and returns how many it found.
func (r *Runner) nestedloopScan(count int64) int64 {
	count = min(count, int64(r.forwardchars()))
	found := int64(0)
	switch syntax.InstOp(r.operand(0)) {
	case syntax.Oneloop, syntax.Onelazy:
		for ch := rune(r.operand(1)); found < count && r.forwardcharnext() == ch; {
			found++
		}
	case syntax.Notoneloop, syntax.Notonelazy:
		for ch := rune(r.operand(1)); found < count && r.forwardcharnext() != ch; {
			found++
		}
	default:
		for set := r.code.Sets[r.operand(1)]; found < count && set.Contains(r.forwardcharnext()); {
			found++
		}
	}
	return found
}

// nestedloopMatch moves to the end of the given length and saves what's needed to go on from there:
//
//	0: the start position
//	1: for lazy loops, the number of characters known to match, or its complement if the next one
//	   doesn't match. For greedy loops, the number of characters that match.
//	2: the length
func (r *Runner) nestedloopMatch(start int, known, length int64) bool {
	if length < 0 {
		return false
	}
	r.trackPush3(start, int(known), int(length))
	r.textto(start + int(length)*r.bump())
	return true
}

func (r *Runner) nestedloop() bool {
	l := r.nestedReps()
	start := r.textPos()
	if r.nestedloopIsLazy() {
		length := l.p * l.m
		return r.nestedloopScan(length) == length && r.nestedloopMatch(start, length, length)
	}

	limit := r.nestedloopScan(l.n * l.q)
	return r.nestedloopMatch(start, limit, l.greedyFirst(limit))
}

func (r *Runner) nestedloopBack() bool {
	r.trackPopN(3)
	start, known, length := r.trackPeek(), int64(r.trackPeekN(1)), int64(r.trackPeekN(2))
	l := r.nestedReps()
	if !r.nestedloopIsLazy() {
		return r.nestedloopMatch(start, known, l.greedyNext(length, known))
	}

	if known < 0 {
		return r.nestedloopMatch(start, known, l.lazyNext(length, ^known))
	}
	next := l.lazyNext(length, math.MaxInt64)
	if next > known {
		// Only read as far as needed, like other lazy loops.
		r.textto(start + int(known)*r.bump())
		known += r.nestedloopScan(next - known)
		if known < next {
			next = l.lazyNext(length, known)
			known = ^known
		}
	}
	return r.nestedloopMatch(start, known, next)
}
