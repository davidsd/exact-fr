# The files of exact-fr

This page describes the problem file `.qsdp` and the certificate `.qcert`, what each claim of a
certificate means, and what a checker has to test. It is enough to write a checker of your own.
`exact-fr-check` is one; it shares no code with `exact-fr`.

## The problem

Given are symmetric matrices F_0, F_1, ..., F_m with rational entries, all block diagonal with the
same blocks, and rational numbers c_0, ..., c_m. The program and its dual are

    minimize  c_0 + Σ_k c_k x_k    such that  M(x) = F_0 + Σ_k x_k F_k ⪰ 0
    maximize  c_0 − ⟨F_0, Y⟩       such that  ⟨F_k, Y⟩ = c_k for k = 1, ..., m,  Y ⪰ 0

with ⟨A, B⟩ = Σ_ij A_ij B_ij. If c_0 and all c_k are zero, the question is only whether an x with M(x) ⪰ 0
exists (a *feasibility problem*). In the files the variables are counted from 0, and
the index −1 stands for F_0.

## Text

Both files are bytes, divided into lines. Every line ends with a newline, the last one too. An empty
line or a carriage return anywhere is an error. The fields of a line are separated by `|`, so names
and labels cannot contain it; they are otherwise arbitrary bytes. Rows of matrices are the exception:
their numbers are separated by single spaces.

- A **natural number** has decimal digits only, without leading zeros; an **integer** may have a
  minus sign in front, but `-0` is an error.
- A **rational** is an integer, or `p/q` with q > 1 and p, q without a common factor: `3`, `-1/2`,
  but not `3/1`, `2/4`, `+3`, `1/-2`. There is one way to write each rational.

A file that breaks a rule is refused as a whole; nothing is repaired. Values with a `;` are reserved for
polynomials in the parameter and are not supported.

## Problem files (`.qsdp`)

    format|exact-fr-problem|1      the first line
    sense|S                        feasibility or minimize; minimise is read too
    param|NAME                     the problem depends on a parameter t (optional)
    nfree|m                        the number of variables
    free|k|NAME                    one line per variable, k = 0, 1, ..., m-1 in order
    c|k|VALUE                      c_k; variables without a line have c_k = 0
    c0|VALUE                       c_0; without the line, 0
    block|b|NAME|n                 a block with n rows; b = 0, 1, ... in order
    label|b|i|TEXT                 the name of row i (from 0) of block b
    sym|b|...                      a symmetry, which only helps the solver (below)
    F|b|i|j|k|VALUE                the entry (i, j) and (j, i), with i ≤ j, of block b of F_k
    P|b|i|j|k|e|VALUE              the coefficient of t^e, e ≥ 1, in this entry

- `nfree`, `sense` and the other lines that stand once may not be repeated. `nfree` stands before the
  `free`, `c`, `F` and `P` lines; the `block` line before the lines of the block; `param` before the
  first `P` line.
- There are exactly m `free` lines. The names of the variables differ from each other, and so do the
  names of the blocks, and the labels of the rows of one block. Every row has exactly one label.
- With `sense|feasibility`, every c_k and c_0 must be zero.
- In the `F` and `P` lines k runs from −1 (for F_0) to m − 1. The lines are sorted by (b, i, j, k, e)
  as numbers, where an `F` line has e = 0, strictly increasing: an entry given twice is an error and
  never a sum. An entry without a line is zero; a
  line with the value 0 is allowed. An off-diagonal entry is given once, for i < j.
- `format` may only be the first line. A line with any other first field, such as `name|...`, is a
  remark: it means nothing for the mathematics, but it is part of the file and of its hash.

A file without a `format` line is of **version 0**. Its rules are the same, except that `sense` may be
missing, which means feasibility, and that rationals with the denominator 1, such as `1/1`, are allowed.
In version 1 a `sense` line is required.

`exact-fr` itself refuses problems with a parameter. `exact-fr-check` accepts them, with a certificate about one
value of the parameter.

`sym|b|b'|p_0 ... p_{n-1}|s_0 ... s_{n-1}` says that the problem does not change if row i of block b
goes to row p_i of block b', with the sign s_i = ±1. The signs may be left out if all are 1. With only
`sym|b|p_0 ... p_{n-1}` it is a permutation inside block b. A checker needs only to skip these lines.

The **problem's hash** is the SHA-256 of the bytes of the uncompressed file, in 64 lowercase
hexadecimal digits.

## What a reduction does

Every step replaces the problem by one with fewer rows. For every block b with n_b rows there is a
matrix W_b with n_b rows and linearly independent columns, at first the identity; let
F̃_k = W^T F_k W, block by block. There is also a matrix R_b of vectors that were set aside, at first
without columns.

An **exposing step** takes a vector d with Z = W^T (Σ_{k≥1} d_k F_k) W ⪰ 0 and c·d = Σ_k c_k d_k ≤ 0.
If Y = W Y' W^T solves the dual, ⟨Z, Y'⟩ = c·d ≤ 0, and both matrices are positive semidefinite, so
Z Y' = 0. So the range of Y' is in the kernel of Z, and with K a basis of this kernel, W is replaced
by W K. If c·d < 0, the dual has no solution.

A **quotient step** takes vectors on which all matrices vanish: F̃_k v = 0 for every k ≥ 1 and also for
F_0. The equations of the dual then say nothing about the part of Y along v. W v is appended to R, and
W is restricted to a complement of the v. This does not say that Y vanishes there.

## Certificates (`.qcert`)

The parts come in this order. `[ ]` marks what can be missing, and `...` what can be repeated.

    format|exact-fr-certificate|1
    problem|HASH|NAME              the hash of the problem file; NAME is only for the reader. With
                                   any other text in place of HASH it is a certificate of no problem
    [provenance|KEY|TEXT ...]      how the certificate was made; proves nothing
    scope|none                     or scope|point|t0
    start|whole                    or start|support, followed by W0 matrices
    [step ...]                     the steps, below
    support|b|n_b|k  + matrix      W_b at the end, one for every block in order
    setaside|b|n_b|r  + matrix     R_b at the end, one for every block in order
    facehash|HASH                  or facehash|none
    kernelhash|HASH                or kernelhash|none
    [witness|y0  + Y matrices]     claim B
    [bound|VALUE  + Y matrices]    claim C
    [infeasible  + Y matrices]     claim N
    [point|support|VALUE  + x]     claim D
    [point|full|VALUE  + x]        claim E
    end|...                        the last line

- A **matrix** follows its header as one line per row, with the entries separated by one space. If it has no
  rows or no columns, no lines follow.
- **Y matrices** are, for every block b in order, `Y|b|k` and a k × k matrix, with k the number of
  columns of the final W_b.
- **x** is a list of lines `x|NAME|VALUE`; variables that are not named are zero, and none is named twice.
- **The scope** is `none` for a problem without a parameter. For a problem with one it is `point|t0`: every
  statement is about the problem at t = t0. Intervals (`scope|interval|a|b`) are reserved.
- **The start** `whole` means W = 1. After `start|support` come `W0|b|n_b|k` and a matrix for every block in
  order, whose columns must be linearly independent. (`start|certificate|HASH` is reserved.)

An exposing step is

    step|N|expose                  N = 1, 2, ... counts all steps
    d|NAME|VALUE ...               the d_k that are not zero, each name once
    kernel|b|same                  Z_b = 0; W_b does not change
    kernel|b|r|c|P  + matrix       or: the kernel K_b, an r × c matrix

with one `kernel` line for every block for which W_b still has columns, in order. r is the present number of
columns of W_b. P lists the *pivot rows*, increasing, counted from 0 and separated by spaces (empty if there
are none), and c = r − |P|.

A quotient step is

    step|N|quotient|all            for every t (and for problems without a parameter)
    step|N|quotient|point|t0       or only at the scope's point
    common|b|r|c|Q  + matrix ...   the common kernel in block b

with `common` for the blocks concerned, at least one, in increasing order. The c columns of the matrix (c ≥ 1) are the vectors v,
and its r rows belong to the r columns of W_b. Q lists the c columns of W_b that are deleted, increasing, counted from 0.

The end is one of `end|Minimal`, `end|DualInfeasible`, `end|Unresolved|REASON` and `end|NotReduced`
(with no step). There is a `witness` if and only if the end is `Minimal`.

## The hashes of a face

`facehash` and `kernelhash` identify subspaces independently of the basis. For a tuple of subspaces, one of
Q^{n_b} for every block, the *canonical form* is the following text, for the blocks in order:

    block|b|NAME|n_b|k             k is the dimension of the subspace
    label|i|TEXT                   for i = 0, ..., n_b - 1
    ...                            n_b rows of k rationals, separated by spaces; nothing if k = 0

The rows are those of the n_b × k matrix E whose columns span the subspace and whose transpose is in
reduced row echelon form: that is unique. Every line ends with a newline. The hash is the SHA-256 of this text.

- `facehash`: the span of the columns of W_b and R_b together. Two reductions of one problem that find the same
  face have the same hash, whatever their steps.
- `kernelhash`: the span of the columns of R_b. It may only be stated if no common kernel is left in the final
  W, that is, no vector v ≠ 0 with F̃_k v = 0 in a block for all k and F_0. Otherwise write `none`.

## The claims, and how to check them

A checker computes W and R from the start and the steps. It must not take them from the certificate. All tests are exact.

**problem.** The hash is the one of the problem file.

**A, the chain.** For every exposing step, with Z = W^T (Σ d_k F_k) W:

1. c·d ≤ 0. If c·d < 0, this is the last step.
2. For `kernel|b|same`, Z_b = 0.
3. Otherwise K_b has as many rows as W_b has columns, and c = r − |P|. The rows of K_b that are not in P,
   in order, are the identity matrix.
4. Z_b K_b = 0.
5. The part of Z_b in the rows and columns P is positive definite. By 3 to 5, Z_b is positive semidefinite, and the
   columns of K_b are a basis of its kernel.
6. At least one block has a pivot row, or c·d < 0: the step removes something.

Then W_b becomes W_b K_b. For every quotient step and every block it names, with R' the stated matrix:

1. The rows Q of R' are the identity matrix.
2. F̃_k R' = 0 for every k and for F_0; for `all` in a problem with a parameter this holds for the coefficient of every
   power of t. For `point|t0`, t0 is the point of the scope.

Then W_b R' is appended to the columns of R_b, and the columns Q of W_b are deleted. At the end the stated `support` and
`setaside` equal W and R, entry by entry. With `end|Unresolved` or `end|Minimal`, no step has c·d < 0. The columns of W0 are
linearly independent.

*What it proves:* every solution Y of the dual has its range in the span of W and R, that is, Y = [W, R] Y' [W, R]^T with
Y' ⪰ 0; and the duals of the problems before and after have the same optimal value.

**B, the witness** (`end|Minimal`). Every Y_b is symmetric and positive definite, and Σ_b ⟨F̃_{k,b}, Y_b⟩ = y0 c_k for every
k ≥ 1 with y0 > 0. If all c_k are zero, y0 must be 1.
*What it proves:* no further exposing step exists, because ⟨Z, Y⟩ = y0 c·d ≤ 0 with Z ⪰ 0 and Y ≻ 0 leaves only Z = 0.
A quotient step can still be possible. Only a stated `kernelhash` shows that there is none; with `kernelhash|none`, common null
vectors may be left.

**C, a bound.** Every Y_b is symmetric and positive definite, ⟨F_k, W Y W^T⟩ = c_k for every k ≥ 1, and the value is
c_0 − ⟨F_0, W Y W^T⟩. For a feasibility problem, where c_0 = 0, the value must be positive.
*What it proves:* the minimum is at least the value. For a feasibility problem: there is no x with M(x) ⪰ 0.

**N, no x.** Every Y_b is symmetric and positive definite, ⟨F_k, W Y W^T⟩ = 0 for every k ≥ 1, and
⟨F_0, W Y W^T⟩ < 0. *What it proves:* there is no x with M(x) ⪰ 0, whatever the c_k.

**D, a point on the support.** W^T M(x) W is positive definite, and the value is c_0 + c·x.
*What it proves:* the problem restricted to W has a solution in its interior. This x need not satisfy M(x) ⪰ 0.

**E, a point.** M(x) is positive definite, and the value is c_0 + c·x. *What it proves:* M(x) ⪰ 0 has a solution, and the minimum is at
most the value.

**I, no solution of the dual** (`end|DualInfeasible`). The last step has c·d < 0.
*What it proves:* no Y ⪰ 0 satisfies ⟨F_k, Y⟩ = c_k for all k.

Test that Y is symmetric before anything else. Elimination reads one triangle of a matrix, while ⟨F, Y⟩ sees both, so
an unsymmetric Y could pass otherwise.

**Supplied rows.** With `start|support`, nothing shows that the rows outside W0 can be removed. The claims A, B, D and I are
then about the problem restricted to W0. C, N and E hold for the original problem all the same.

**Parts that are not there claim nothing.** A certificate without a witness can be correct: it proves that the rows it
removes are not needed, and leaves open whether more can be removed.

## What exact-fr-check prints

The first line is `exact-fr-check|1`. Then there is one line for each of the claims `problem`, `A`, `facehash`, `kernelhash`, `B`,
`C`, `N`, `D`, `E`, `I`: `CLAIM|holds|...`, `CLAIM|fails|REASON` or `CLAIM|not claimed`. After a line `end` come

    proved|...                     what is proved about the reduction: minimal (and whether common null vectors
                                   may be left), infeasible (the dual has no solution), not finished, or
                                   nothing (if a claim fails)
    verdict|...                    accepted, rejected or refused

A file that breaks the format gives `refused|REASON` instead of the claims. The exit code is 0 if every claim made holds, 1 if one
fails, 2 if a file is refused or cannot be read, and 3 if the checker fails the test of itself that it makes at every start.

## Two more files that exact-fr reads

They are not needed to check anything.

### Prediction files

The file of `reduce --prediction` says which subspace is expected to be kept in the end:

    format|exact-fr-prediction|1   the first line (exact-fr-target is an older name for the same)
    source|TEXT                    where the prediction comes from; for the log
    rows|b|n_b|i_1 i_2 ...         block b keeps the unit vectors of these rows, increasing, counted from 0
    span|b|n_b|k  + matrix         or: block b keeps the span of the k columns of this n_b × k matrix

with a `rows` or a `span` line for every block, in order. A certificate can stand in place of such a file: its final W and R together are
the prediction.

### Objective files

The file of `solver-file --objective FILE:NAME` has one line for each objective,

    objective|NAME|c_0|k:c_k k:c_k ...

for c_0 + Σ_k c_k x_k, where k counts the variables from 0 and the terms are separated by spaces. Other lines are
ignored.
