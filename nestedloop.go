package regexp2

import "github.com/dlclark/regexp2/v2/syntax"

// NestedLoop enumerates distinct match lengths for (X{m,n}){p,q} in
// backtracking order. It is shared by the interpreter and generated engines.
// Use Init before reading the first length.
// Pass the same lazy value to Init, Next and Length throughout iteration.
//
// Nothing in the loop captures, so what follows only sees how many characters it took. If that failed
// after some length, it fails again after any other way to split the same length into iterations.
// So Next only goes through the splits that can be the first one for their length:
//
//	greedy: first iterations of n, one of part, last iterations of m
//	lazy:   first iterations of m, one of part, last iterations of n
//
// in backtracking order. A part of 0 means that there is no such iteration.
type NestedLoop struct {
	m, n, p, q        int64
	limit             int64 // how many characters match X
	first, part, last int64
}

// Init resets the iterator and reports whether there is a first match.
// X matches one rune, limit is the matching run length in runes, and both
// quantifiers must have the same greediness. The bounds must come from
// syntax.NtNestedloop (m >= 2, n >= 2*m and 0 <= p < q).
func (l *NestedLoop) Init(m, n, p, q, limit int, lazy bool) bool {
	*l = NestedLoop{m: int64(m), n: int64(n), p: int64(p), q: int64(q), limit: int64(limit)}
	return l.start(lazy)
}

// Save pushes the start position and iterator progress onto the generated
// engine's backtracking stack. It returns ErrBacktrackingStackLimit without
// changing the stack if the configured limit would be exceeded.
func (l *NestedLoop) Save(r *Runner, start int) error {
	if limit := r.re.optimizations.MaxBacktrackingStackSize; limit >= 0 && r.StackDepth() > limit-5 {
		return ErrBacktrackingStackLimit
	}
	r.StackPush5(start, int(l.limit), int(l.first), int(l.part), int(l.last))
	return nil
}

// Restore pops the progress saved by Save and returns the start position.
// The iterator must still have the same bounds and greediness.
func (l *NestedLoop) Restore(r *Runner) int {
	l.last = int64(r.StackPop())
	l.part = int64(r.StackPop())
	l.first = int64(r.StackPop())
	l.limit = int64(r.StackPop())
	return r.StackPop()
}

// Length returns the current match length in runes after Init or Next succeeds.
func (l *NestedLoop) Length(lazy bool) int64 {
	if lazy {
		return l.first*l.m + l.part + l.last*l.n
	}
	return l.first*l.n + l.part + l.last*l.m
}

// fits reports whether the split is allowed by p, q and limit.
func (l *NestedLoop) fits(lazy bool) bool {
	count := l.first + l.last
	if l.part > 0 {
		count++
	}
	return l.p <= count && count <= l.q && l.Length(lazy) <= l.limit
}

func (l *NestedLoop) start(lazy bool) bool {
	if l.limit < l.p*l.m {
		return false
	}
	if lazy {
		l.first = l.p
		return true
	}
	l.first = min(l.limit/l.n, l.q) + 1 // just before the first split
	return l.nextGreedy()
}

// Next advances to the next distinct match length and reports whether one exists.
// Call it only after Init or Next succeeds.
func (l *NestedLoop) Next(lazy bool) bool {
	if lazy {
		return l.nextLazy()
	}
	return l.nextGreedy()
}

func (l *NestedLoop) nextGreedy() bool {
	for {
		switch {
		case l.last > 0 && l.first+1 >= l.p:
			l.last = 0 // it was optional
		case l.part > 0:
			l.setGreedyPart(l.part - 1)
		case l.first > 0:
			l.first--
			l.setGreedyPart(min(l.n-1, l.limit-l.first*l.n))
		default:
			return false
		}
		if l.fits(false) {
			return true
		}
	}
}

func (l *NestedLoop) setGreedyPart(part int64) {
	l.part, l.last = part, 0
	if part < l.m {
		l.part = 0
	} else if l.first+1 < l.p {
		l.last = l.p - l.first - 1
	} else if part+l.m > l.n {
		l.last = 1 // a shorter part and nothing after it doesn't give this length
	}
}

func (l *NestedLoop) nextLazy() bool {
	if l.part == 0 {
		l.first++
		if l.fits(true) {
			return true
		}
		l.first--
	}
	for {
		rest := l.q - l.first - 1
		switch {
		case l.part > 0 && l.last == 0 && rest > 0:
			l.last = rest
		case l.part > 0 && l.part < l.n && (l.part < 2*l.m || l.Length(true) <= l.limit):
			l.part, l.last = l.part+1, 0
		case l.first > 0:
			l.first, l.part, l.last = l.first-1, l.m+1, 0
		default:
			return false
		}
		// More iterations of m already gave this length, unless there can't be any more.
		seen := l.last == 0 && l.first+1 < l.q && l.part >= 2*l.m
		if !seen && l.fits(true) {
			return true
		}
	}
}

// runNestedLoop executes a Nestedloop instruction, or goes on to the next length after backtracking into it.
func (r *Runner) runNestedLoop(backtracking bool) bool {
	op := syntax.InstOp(r.operand(0))
	lazy := op == syntax.Onelazy || op == syntax.Notonelazy || op == syntax.Setlazy
	l := NestedLoop{m: int64(r.operand(2)), n: int64(r.operand(3)), p: int64(r.operand(4)), q: int64(r.operand(5))}
	start := r.textPos()
	if backtracking {
		r.trackPopN(5)
		start, l.limit = r.trackPeek(), int64(r.trackPeekN(1))
		l.first, l.part, l.last = int64(r.trackPeekN(2)), int64(r.trackPeekN(3)), int64(r.trackPeekN(4))
		if !l.Next(lazy) {
			return false
		}
	} else {
		l.limit = r.countMatching(op, r.operand(1), min(l.n*l.q, int64(r.forwardchars())))
		if !l.start(lazy) {
			return false
		}
	}
	r.trackPush5(start, int(l.limit), int(l.first), int(l.part), int(l.last))
	r.textto(start + int(l.Length(lazy))*r.bump())
	return true
}

// countMatching returns how many of the next max characters match the body of a single character loop.
func (r *Runner) countMatching(op syntax.InstOp, chOrSet int, max int64) int64 {
	for i := range max {
		ch, matches := r.forwardcharnext(), false
		switch op {
		case syntax.Oneloop, syntax.Onelazy:
			matches = ch == rune(chOrSet)
		case syntax.Notoneloop, syntax.Notonelazy:
			matches = ch != rune(chOrSet)
		default:
			matches = r.code.Sets[chOrSet].Contains(ch)
		}
		if !matches {
			return i
		}
	}
	return max
}
