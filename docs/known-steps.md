# When the steps are partly known

Most of the time of a reduction is spent looking for steps. Two options of `exact-fr reduce` shorten
the search when something is known in advance. Neither has to be trusted: every step passes the same
exact test as always.

`W` is the matrix whose columns span the subspace that is kept, and `D(d) = Σ_k d_k F_k`, as in
[formats.md](formats.md).

## A prediction of the end

    exact-fr reduce PROBLEM OUT --prediction FILE

FILE says which subspace N will be kept in the end. It is either a certificate, whose final subspace
is the prediction, or a [prediction file](formats.md#prediction-files).

- **The steps.** If N is contained in what is kept in the end, every exposing direction d has
  D(d) N = 0. These linear equations are solved exactly, and usually leave few directions. The solver's
  program is then written only on the rows that are still to be removed.
- **The end.** Once W is contained in N, one ordinary solve over all directions gives the proof that no
  further step exists.
- **A wrong prediction costs time and nothing else.** If N is too large, the last solve finds the
  remaining steps. If N is too small, a step finds no direction. The log then names the step and the rows
  outside the prediction that stay, and the reduction goes on without the prediction.

With `--resume` the prediction is read again.

## Steps of other problems

    exact-fr reduce PROBLEM OUT --steps-of CERT:PROBLEM[:OFFSET],...

If the blocks of another problem are among those of this one, and its variables satisfy the same
equations, an exposing direction found there can also expose here. The directions of the certificates are
tried first, in the order given, and then the reduction goes on as usual. A direction with c·d < 0 ends it: the
dual has no solution.

**Variables are matched by name.** A name of the form `M[a; m; n; s t]` has two indices s and t, and
`M[a; m; n]` stands for s = t = 0. OFFSET is added to both indices. So a problem that is a direct sum of
others, with the indices of each part counted on, finds the variables of its parts.

**A variable that is dependent here.** This problem can have more relations among the variables than the
other one, so that a variable of the direction has been eliminated here. Its expression in the other variables
is read off an entry that the two problems share, and the components on variables that the other problem does
not have are solved for exactly.

**Variables that the other problems lack.** The direction has no component along them, and can fail to
expose for that reason. It is then completed: one ordinary step is computed for the problem whose variables are a
factor t in front of the direction, with the matrix D(d), and the missing variables, with their own matrices. A
solution gives t d + Σ_j d_j e_j, which is tested on this problem. If t = 0, this is a step along the missing
variables alone. It is taken, and d is tried again, at most 8 times. A direction that cannot be completed is
dropped. After two in a row the rest of that certificate is not tried. The solver's files are in
`WORK/completionN`, with N the number of the step.

After an interruption, `--resume` goes on with ordinary steps.
