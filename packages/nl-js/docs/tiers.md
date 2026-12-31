# Tiering per function (design, not implemented)

Today the unit of compilation is the whole program chunk: a small one is
compiled before it runs, and any slow or busy one is compiled by a child
process for its next load. A single run of a large program that was never
loaded before stays evaluated.

## Problem

A closure shares its variables with other closures. The evaluated closure of
NeLisp does not expose them: the environment shown by `aref` is a copy, and
writing to it has no effect. A hot function can therefore not be compiled
from the closure object. The variables have to be shared through objects the
generator creates.

## Design

1. The generator marks each binding that a function captures and that is
   assigned after the closure may exist (`var`, `let`, hoisted functions,
   parameters). Never-assigned captures are passed by value.
2. A marked binding lives in a cons cell: reads are `(car v)`, writes
   `(setcar v x)`. A `let` loop makes a new cell each turn.
3. Each candidate lambda is emitted as a template `(lambda (CELLS...)
   (lambda (this &rest args) BODY))` plus its instantiation. When a counter
   of the template passes a threshold, the template is compiled once and
   later instances come from the compiled one; existing instances forward to
   a compiled instance built with their own cells.
4. Candidates are chosen statically (functions with loops, or recursive);
   other functions keep plain variables.
5. Nothing is compiled during a frame or timer.

## Measurements (NeLisp, loaded machine, best of three)

| case | seconds |
|---|---|
| 200000 turns, plain variables | 0.015 |
| the same through cons cells | 0.081 |
| 100000 calls | 0.013 |
| 100000 calls that increment a captured counter | 0.377 |

Cells are about five times slower for pure variable access in the evaluator,
so they cannot be applied to all captured variables. A counter in a captured
variable is far too expensive; counting must be cheaper (for example by
extending the existing step tick at loop back edges) and has to be measured
against the 2 % limit before this is built.
