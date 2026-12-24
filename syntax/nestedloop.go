package syntax

import (
	"math"
	"slices"
)

// Nested loops over a single character or set
//
// reduceRep turns (?:a{2,4})+ into a{2,}, as .NET does. That can change which match is found: on
// "aaaaa" the first iteration takes 4 and leaves too few for a second one, but a{2,} takes all 5.
// Go and ECMAScript don't merge the loops. So in RE2 and ECMAScript modes the parser marks such a loop
// as an NtNestedloop, which no reduction changes, and the runner tries the lengths in the right order.
//
// Once the whole pattern is parsed, the parser knows whether the target engine supports it. If it
// doesn't, there's nothing to be compatible with, and mergeNestedLoops goes back to merging.

// keepNestedLoop marks n, which was just parsed, if reduceRep would change the match by merging it with its child.
func (n *RegexNode) keepNestedLoop() {
	if n.T != NtLoop && n.T != NtLazyloop {
		return
	}
	// Three levels would take exponential time.
	child := n.Children[0]
	if child.T == NtNestedloop && child.loopType() == n.T && n.isOneLoopWith(child) {
		n.M *= child.M
		if n.N = multiplyMaxLength(n.N, child.N); n.N < 0 {
			n.N = math.MaxInt32
		}
		n.ReplaceChild(0, child.Children[0])
	} else if n.N > 1 {
		// Merge the inner two, although that can change the match of (?:(?:a{2,3}){2,3})+.
		if merged := child.asMergedLoop(); merged != nil {
			n.ReplaceChild(0, merged)
		}
	}

	// A loop that can take any length from its minimum on is the same as nested or merged.
	child = n.Children[0]
	if n.M == n.N || child.M < 2 || maxLessThanTwiceMin(child.N, child.M) {
		return
	}
	switch child.T {
	case NtOneloop, NtNotoneloop, NtSetloop:
		if n.T == NtLoop && child.N != math.MaxInt32 {
			n.T = NtNestedloop
		}
	case NtOnelazy, NtNotonelazy, NtSetlazy:
		if n.T == NtLazyloop {
			n.T = NtNestedloop
		}
	}
}

// isOneLoopWith reports whether n and the loop inside it can be multiplied, like (?:(?:a{2,4})+)+ into (?:a{2,4})+.
func (n *RegexNode) isOneLoopWith(child *RegexNode) bool {
	if child.M == 0 {
		return true // reduceRep multiplies these too
	}
	// Either way, every a{2,4} can be the last one. But of two lazy loops with a limit, the inner one runs
	// out first: (?:(?:a{2,4}?){1,2}?){1,2}? tries 2, 4, 6 and 7 characters, (?:a{2,4}?){1,4}? 2, 4, 6 and 8.
	return child.M == 1 && n.M == 1 && (n.T == NtLoop || n.N == math.MaxInt32 || child.N == math.MaxInt32)
}

// asMergedLoop returns what n would be if its nested loops were merged, provided that this is a loop
// over one character or set. Otherwise it returns nil. It doesn't change n.
func (n *RegexNode) asMergedLoop() *RegexNode {
	if n.T != NtNestedloop && n.T != NtConcatenate || slices.ContainsFunc(n.Children, func(child *RegexNode) bool {
		return child.T != NtNestedloop && len(child.Children) > 0
	}) {
		return nil
	}
	merged := n.clone()
	if !merged.mergeNestedLoops() {
		return nil
	}
	merged = merged.reduce()
	merged.Parent = n.Parent
	switch merged.T {
	case NtOneloop, NtNotoneloop, NtSetloop, NtOnelazy, NtNotonelazy, NtSetlazy:
		return merged
	}
	return nil
}

func (n *RegexNode) clone() *RegexNode {
	result := *n
	result.Children = nil
	for _, child := range n.Children {
		child = child.clone()
		child.Parent = &result
		result.Children = append(result.Children, child)
	}
	return &result
}

// mergeNestedLoops goes back to ordinary loops in the whole tree and reduces them, along with everything
// around them. The caller has to reduce n itself. It returns whether there were any.
func (n *RegexNode) mergeNestedLoops() bool {
	found := false
	for i, child := range n.Children {
		if child.mergeNestedLoops() {
			n.ReplaceChild(i, child)
			found = true
		}
	}
	if n.T == NtNestedloop {
		n.T = n.loopType()
		found = true
	}
	return found
}

// loopType returns what the type of a nested loop was before it was marked.
func (n *RegexNode) loopType() NodeType {
	switch n.Children[0].T {
	case NtOnelazy, NtNotonelazy, NtSetlazy:
		return NtLazyloop
	}
	return NtLoop
}

// mergeNextTo merges the loops of n if it's a nested loop next to a greedy loop without a limit over the
// same character, like a+(?:a{2,4})+. Backtracking then gives up one character at a time, whether they're
// merged or not, but would try the same lengths again and again.
func (n *RegexNode) mergeNextTo(neighbor *RegexNode) {
	if n.T != NtNestedloop || neighbor.N != math.MaxInt32 {
		return
	}
	switch neighbor.T {
	case NtOneloop, NtNotoneloop, NtSetloop:
		child := n.Children[0]
		if child.T == neighbor.T && child.Ch == neighbor.Ch && (child.Set == nil || child.Set.Equals(neighbor.Set)) {
			if merged := n.asMergedLoop(); merged != nil {
				*n = *merged
			}
		}
	}
}
