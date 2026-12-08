# Week 13 Day 1: Classes and Fibonacci

Run with Racket 9.3: `racket main.rkt` for the demo and `raco test tests.rkt` for regression checks. No extra packages.

Classes: `(cls Name (prop ...) ((func method (param ...) (...)) ...))`.
Constructors: `(new Name value ...)`, e.g. `(new FibEntry 0 0 None)`.
Read: `(object -> prop)`; write: `((object -> prop) = value)`.
Call: `(call (object --> method) (argument ...))`. `this` refers to the receiver.
`None` is an empty reference, distinct from any heap ID.

The Math class and its FibEntry nodes live in the interpreted language
(`math-program.rkt`), not in Racket's list primitives. Use nonnegative integer indices.
The first cached call seeds F(0) and F(1). Older entries are read by following links;
a hit can still do lookup work, but it creates zero new entries.

Course starter: https://github.com/freindst/CSC3210_language_theory_fall_2026/tree/c4154bcf8df3300f4369c4aa80691625b1dab452/week13d1

AI usage: ChatGPT assisted with examining the starter, implementing classes and
the linked cache, and drafting and running test cases. See the report for details.
