# Week 12 Day 1: Heap

Run `racket main.rkt` to execute sections 1–13. Run
`raco test tagged-values-tests.rkt heap-tests.rkt` for the regression suite.

This keeps the Week 11 tagged interpreter and adds the Week 12 heap test tail
from the [course starter](https://github.com/freindst/CSC3210_language_theory_fall_2026/tree/4c4d3525d670dc580eef465c34c061e09a6ca2ab/week12d1).
The heap is independent of variable scopes. Its ids increase monotonically,
new entries go first, and deletion leaves a `#empty` marker under the old id.

With Racket 9.3, sections 1–8 matched the prior run byte for byte and all 15
heap output lines matched the starter comments. RackUnit reported 42 passing
tests. ChatGPT/Codex helped implement, test and document the work; the separate
report contains the full disclosure.
