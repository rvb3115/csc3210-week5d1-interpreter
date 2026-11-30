CSC3210 - Week 11 Day 2: Tagged Values
Brady Ramthun | November 29, 2026

SUBMISSION FOLDER
https://github.com/rvb3115/csc3210-week5d1-interpreter/tree/main/week11d2

RUN
From this folder, run: racket main.rkt
Regression tests: raco test tests.rkt
Or open main.rkt in DrRacket and click Run. Open tests.rkt and click Run to
execute its test submodule in DrRacket.

RESULTS
Sections 1-7 print the 24 expected output lines in console-output.txt.
Section 8 prints the complete environment, including tagged function values.
All 16 regression test groups pass. The first group includes 162 independent
GCD comparisons with Racket's gcd, including zero arguments.

SCREENSHOTS (unaltered captures from an actual DrRacket 9.3 run)
01-sections-1-7.png: all 24 expected values, then start of the environment.
02-section-8-functions.png: tagged GCD definitions and function environment.
03-section-8-variables.png: remaining functions and all final scalar bindings.
04-regression-tests.png: 16 successful test groups, zero failures/errors.
The first three screenshots overlap and together cover all program output.

REPORT
Tagged-Values-Fix-Report.pdf explains each fix, verification, source provenance,
and AI assistance. Its final section is the required AI disclosure.

SOURCE AND BEHAVIOR NOTES
Started from the instructor's week11d2 folder. The existing scope-stack model,
parser forms, operators, and for-to-while translation remain in use.
Recovered the student's actual week10d2/main.rkt from this same repository.
Renamed gcd_recursive to gcd_rec, including its self-call; retained both GCD
algorithms. As in week 10, their supported input domain is nonnegative integers.
== requires equal type tags and compares payloads by content; a mismatched
type raises an error. === compares the complete pair and returns False for
different tags. Boolean operators evaluate both operands and require bools.
Void is represented as (void void). Function values are (func <parsed-definition>).
The private pending-return marker is (sym #none), distinct from returned void.
Racket's raw void is used only for host lookup/AST metadata and to suppress
top-level display in main.rkt; successful process calls return tagged pairs.

The initial classroom demonstration above section 1 was removed. Existing
section 1-6 test expressions and their expected values were retained. Section 7
was enabled. Section 8 uses pretty-display for readable complete output.
changes.patch records the four changed source files against the starter.
provenance.json records original file and repository revisions.

AI DISCLOSURE
ChatGPT/Codex retrieved sources, implemented the changes, authored tests and
the report, ran Racket and DrRacket, and captured the screenshots. Verification
was performed by the agent; no claim is made that the student independently
performed those checks. See the report for the complete disclosure.
