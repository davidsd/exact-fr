# exact-fr-check

An independent checker of the certificates that [`exact-fr`](../exact-fr) writes. It shares no code with
it: it has its own readers of the two files, uses only Haskell's rational numbers for exact computations, and needs
neither FLINT nor a solver.

    exact-fr-check PROBLEM.qsdp CERTIFICATE.qcert

`-` in place of the certificate stands for the standard input. [docs/formats.md](../docs/formats.md) describes the files, the
claims of a certificate, how each one is checked, and what the program prints.

Nothing in the certificate is trusted. The matrices W and R, the hash of the problem and the hashes of the face are
computed from the problem and the steps. There is one line for each claim, for example

    B|holds|y0 = 1
    C|not claimed

and at the end one line `proved|…` and one `verdict|…`.

**An accepted certificate need not be that of a finished reduction.** A certificate that stops early makes fewer
claims, and they hold. The line `proved|…` says which it is: `minimal`, `infeasible`, or `not finished`, when only the
removal of the rows left out is proved.

**The reduced problem is not checked.** The program sees the original problem and the certificate. It does not see the
reduced problem that `exact-fr` makes from them.

| Exit code | |
|---|---|
| 0 | every claim that is made holds |
| 1 | a claim fails |
| 2 | a file cannot be read, breaks the format, or uses a part of it that is reserved |
| 3 | the program failed its test of itself: at every start, a built-in certificate must pass and three damaged copies must fail (`--self-test` does only this) |

## Positive definite matrices

This test takes most of the time. The program first computes L D Lᵀ in interval arithmetic, with endpoints that are
rounded outward. If all pivots are positive, the matrix is positive definite. If one is negative and all before it are
positive, it is not. If the interval of a pivot contains zero, the precision is doubled, from 128 bits to at most
4096. If that does not decide, the exact elimination of Bareiss does, whose time grows like the fifth power of the size:
hours for about 1,000 rows.

With the garbage collector's options `+RTS -c -F1.3` the program needs 5 to 8 times as much memory as the problem file is
large, and without them 12 to 13 times. It uses one core.

## Build and test

    stack build
    stack test
    stack build --copy-bins --local-bin-path ../bin        # the program, to the folder bin beside the packages

The tests read the certificates in `../test-fixtures/certificates`. The file `MANIFEST` there says for each whether it must hold,
which claims must fail, or that it must be refused. Two others compare the interval arithmetic with rational numbers on random
inputs, and the decision on definiteness with an exact elimination that is written separately.
