# The commands of exact-fr in detail

`exact-fr --help` lists the commands, and `exact-fr COMMAND --help` the options of each. This page says what
they do beyond that. W, R, the steps and the claims are those of [formats.md](formats.md).

## reduce: interruptions and failures

**After an interruption,** `reduce --resume` goes on after the last step in OUT. The certificate there is tested
exactly before it is used. If it fails, or belongs to another problem, it is renamed to `OUT.other`, or to `OUT.other.2`
and so on, never over an earlier one. If a finished reduction is set aside like this, a warning says so, since it can be
hours of work. When the two problems differ only in the text of their files, `replay` (below) carries the steps over
without solving anything.

**On SIGTERM, SIGHUP and Ctrl-C** the program stops the running solver with all its processes, and ends after at most
15 seconds. After SIGKILL a solver can go on, and the folder stays in use until it ends.

**The exit code** is 0 if the reduction is finished (`Minimal` or `DualInfeasible`), 4 if its end is `Unresolved`, 1 if a
solver does not work or a computation cannot be done, and 2 for wrong usage or a file that cannot be used. Note that
`exact-fr-check` accepts a certificate that ends with `Unresolved` if its steps are right.

**When a solve gives no step,** the next precision is tried. After the last one the end is `Unresolved`, with the last
error and the steps so far.

**When SDPB does not work,** because it is not installed properly or there is too little memory, say, the next precision is
tried too. But if SDPB gave no solution at any precision, and never named a numerical reason, this says nothing about the
problem: the program ends with exit code 1, SDPB's error and the path of its log. OUT holds the steps taken before, if any.
Remove the cause and use `--resume`. `certify` does the same, and writes no OUT then.

- **A complete solution is used,** whatever the exit code of `mpirun`: `out.txt` with a reason other than SIGTERM,
  `x.txt`, and `Y_matrix` for every block, each to its last line end. A later run in the same folder uses it again.
- **SDPB's checkpoint is kept** after a failed solve, so that the next run continues from it. It is deleted only if
  it is of no use: SDPB cannot read it, or a matrix has lost positivity.
- **A precision is recorded as failed,** and skipped by `--resume`, only if a matrix lost positivity in SDPB, or if SDPB
  solved the program and no direction passed the exact test. `--retry-failed` solves recorded ones again.

**Exit code 70.** The exact computations in C and C++ cannot return after a failure, for example when the memory is
exhausted. The process then ends at once with a message and this exit code. OUT holds the steps taken before.

## replay

    exact-fr replay PROBLEM CERT [OUT]

tests a certificate on a problem.

- **On its own problem** everything that CERT states must be true: the steps as they are stated, the final W and R
  entry by entry, the hashes, the witness, a bound and points. Otherwise it is refused.
- **On another problem** with the same variables and rows, the directions of the steps are tried, and the kernels are
  computed again. The witness is moved exactly onto the equations of this problem and tested. If that fails, or if a
  common kernel is left, OUT ends with `Unresolved`; its steps are proved all the same. The end `DualInfeasible` stays only if
  the last step has c·d < 0 here. Bounds and points are not taken over.

`replay PROBLEM CERT OUT --parent PARENT` is for a CERT that starts from a supplied subspace. PARENT must start from the
whole space and end with exactly the span from which CERT starts, block by block. The two together then prove the
reduction from the whole space. Look for all three: exit code 0, `parent: verified` and `replay: accepted`. OUT is
the replayed CERT, still with its supplied start, so a further replay needs PARENT again.

## certify

    exact-fr certify PROBLEM CERT OUT

is for a problem without an objective. It asks whether there is an x at all, on the subspace that CERT keeps. With
F̃_k = Wᵀ F_k W, the solver minimizes s subject to F̃_0 + Σ_k x_k F̃_k + s·1 ⪰ 0.

- If the minimum is positive, there is no x. The solver's Y is rounded, moved exactly onto the equations
  ⟨F̃_k, Y⟩ = 0, and tested: Y must be positive definite with ⟨F̃_0, Y⟩ < 0. This is claim C of the certificate, a
  positive lower bound where the objective is zero.
- If the minimum is negative, x is rounded, and Wᵀ M(x) W must be positive definite, with M(x) = F_0 + Σ_k x_k F_k. This
  is claim D, a point on the kept subspace.

To stay away from the boundary, the program is written for Y = Y′ + ε·1 with a small reserve ε, which
`--reserve-factor` sets. Where the reserve makes the program unbounded, the same precision is solved again without it.

The last line of the output is one of

| `certify:` | Meaning |
|---|---|
| `infeasible` | proved: no x |
| `feasible` | proved: there is an x for the whole problem. It is the point on W plus large multiples of the exposing directions |
| `feasible_on_kept_subspace` | proved: there is an x for the problem restricted to W. More is not known, since CERT starts from a supplied subspace, or takes a quotient step after an exposing step |
| `undecided` | nothing is proved (exit code 4) |

CERT is tested first, as by `replay`. If something in it is false, nothing is solved or written (exit code 2). With
`--solution DIR` nothing is solved either: x is read from `DIR/x.txt`, SDPB's solution of the program that `solver-file` writes
for the same certificate.

## prove-minimal

    exact-fr prove-minimal PROBLEM CERT OUT --dual DIR

ends CERT with `Minimal`, if the matrices `DIR/Y_matrix_*.txt` of a finished solve on the kept subspace give a witness.
They are moved exactly onto the equations and tested. Nothing is written if they fail, if CERT states something
false, or if a common kernel is left. (A point x never proves that a reduction is finished.)

## solver-file

    exact-fr solver-file PROBLEM CERT OUT.dat-s [--objective FILE:NAME]

writes a program on the kept subspace for a solver, in SDPA's sparse format: the one of `certify`, or with `--objective` the
one that minimizes or maximizes an objective from an [objective file](formats.md#objective-files). The optimum that a
solver finds is a number, and not proved.

## Symmetries

A line `sym` of a problem file states a signed permutation of rows, inside a block or between two blocks, under which the
problem does not change. `certify` and `solver-file` use it to split the solver's blocks into even and odd parts, to
keep one of two equal blocks, and to separate parts that do not touch. The action on the variables is solved for exactly,
and a line that is not a symmetry is an error. If W is not invariant, the blocks are not split, and the log says so. No
proof depends on a symmetry. `--symmetry off` ignores the lines.
