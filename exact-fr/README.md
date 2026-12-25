# exact-fr

Exact facial reduction of semidefinite programs with rational data: a Haskell library and a program. The
problems are

    minimize  c_0 + Σ_k c_k x_k    such that  F_0 + Σ_k x_k F_k ⪰ 0

with symmetric, block diagonal matrices F_k. The dual asks for a matrix Y ⪰ 0 with ⟨F_k, Y⟩ = c_k for every k. Sometimes
these equations force a null vector on every such Y. The dual then has no positive definite solution, and
interior-point solvers have trouble. `exact-fr` finds these null vectors, removes them, and proves that no more can be
removed.

A small example is

    minimize  y    such that  [ x  1 ]
                              [ 1  y ]  ⪰ 0

The minimum over y is approached for x → ∞ and never reached. The dual shows why: the equation for x is Y_11 = 0, so
the first row of Y vanishes. Without this row, the problem is to minimize y with y ≥ 0.

Two numerical solvers, SDPB and HiGHS, only suggest the steps. Every step is tested in exact arithmetic and written to a
certificate, which the separate program [`exact-fr-check`](../exact-fr-check) can check.

## Build and test

To build, one needs [Stack](https://docs.haskellstack.org), which fetches the compiler GHC and the Haskell packages, a
C++17 compiler, and FLINT 3.5 with GMP. If the compiler does not find FLINT and GMP by itself, set `FLINT_PREFIX` to
their folder (the one with `include` and `lib`).

    ./build.sh build
    ./build.sh test
    ./build.sh install ../bin        # the program, to the folder bin beside the packages

The tests need neither SDPB nor HiGHS: they have recorded solutions. To reduce a problem of your own, one needs

- the program `highs` of [HiGHS](https://highs.dev) 1.11;
- MPI (`mpirun`) and the program `sdpb` of [SDPB](https://github.com/davidsd/sdpb), built from its branch `master`. The
  releases up to 3.1.0 do not work: their option `-s` cannot read a problem in SDPA's sparse format. `sdpb` must also accept
  a limit on shared memory (`--maxSharedMemory`), and its `out.txt` must state `terminateReason`.

## The program

With `exact-fr`, `exact-fr-check` (see [its README](../exact-fr-check/README.md)), `highs`, `mpirun` and `sdpb` on the PATH,
this reduces the example above, which is the file `example.qsdp`:

    exact-fr reduce example.qsdp example.qcert
    exact-fr-check example.qsdp example.qcert

The last line of the second command is `verdict|accepted: every claim made holds`. `reduce` ends with the exit code 0
only if the reduction is finished, and with 4 if it stopped before (the certificate then ends with `Unresolved`). The
solvers' files are in the folder `example.qcert.work`. [docs/formats.md](../docs/formats.md) describes the two files, so
that you can write a problem, and what a certificate proves.

| Command | What |
|---|---|
| `reduce` | reduces a problem. The certificate is written after every step, and `--resume` continues from it |
| `status` | says whether a certificate is that of a finished reduction |
| `replay` | tests a certificate again, or its steps on another problem |
| `certify` | for a problem without an objective: proves that there is no x, or finds one |
| `prove-minimal` | ends a certificate with a witness from a solve that was made elsewhere |
| `solver-file` | writes a program on the kept subspace for a solver |
| `face-hash`, `convert-problem`, `solver-error`, `shared-memory-limit` | small tools: see `--help` |

`exact-fr COMMAND --help` lists the options. The most useful ones of `reduce` are `--cores N` for SDPB; `--sdpb DIR` for the folder
that holds `sdpb`; and `--sdpb-environment FILE` for a file that `bash` sources before it starts SDPB, for example to set
`LD_LIBRARY_PATH`. [docs/commands.md](../docs/commands.md) has the details, such as what happens after an interruption or a
failed solve. [docs/known-steps.md](../docs/known-steps.md) is about reductions of which something is known in advance.

The format allows problems that depend on a parameter (a `param` line). `exact-fr` refuses them: put in the value of the
parameter first.

## The library

Its interface is the module `ExactFR`, which is documented there. The same example:

```haskell
{-# LANGUAGE GHC2024, OverloadedLists, OverloadedRecordDot, OverloadedStrings #-}

import Control.Exception (throwIO)
import Data.Text.IO qualified as Text
import ExactFR
import System.OsPath (encodeFS)

main :: IO ()
main = do
  -- The entries of F_0, then those of F_k for each variable k, with row <= column, counted from 0.
  block <- orThrow $ mkBlock "B" ["first", "second"]
    [MkEntry 0 1 1] [(0, [MkEntry 0 0 1]), (1, [MkEntry 1 1 1])]
  problem <- orThrow $ mkProblem ["x", "y"] 0 [(1, 1)] [block]   -- c_0 = 0, c_1 = 1
  highs <- command <$> encodeFS "highs"
  mpirun <- encodeFS "mpirun"
  sdpbArguments <- mapM encodeFS ["-n", "1", "sdpb"]
  folder <- encodeFS "example-folder"
  let solvers = MkSolvers { highs = highs, sdpb = (command mpirun) { arguments = sdpbArguments } }
  reduce solvers Text.putStrLn folder problem >>= \case
    Reduced reduction   -> print reduction.keptSubspace
    DualInfeasible _    -> putStrLn "the dual has no solution"
    Unresolved reason _ -> Text.putStrLn reason
  where
    orThrow = either throwIO pure
```

The result has the reduced problem and the matrices W that lead back: a solution Z of the reduced dual gives the solution
Y = W Z Wᵀ of the original one. The folder keeps the certificate, and an interrupted reduction continues when `reduce` is
called with it again.

## The code

The library's modules, from the outside in. The package's own modules are in `internal`, the interface in `src`, and the
program in `app`.

| Modules `ExactFR.…` | What |
|---|---|
| `Types`, `Problem`, `Sparse` | problems, steps and certificates; making a problem; sparse matrices |
| `Format.*` | reading and writing the files, every rule enforced |
| `Reduce` | the reduction, step by step. Its header describes the method |
| `Restrict`, `DirectionMatrix` | the matrices Wᵀ F_k W, their common null vectors, and a set of independent ones |
| `Propagate`, `LinearProgram` | linear equations that every step satisfies, partly found with HiGHS |
| `ExposingProgram`, `Sdpa`, `Solver`, `Sdpb`, `SdpbLog`, `FailureMarker` | the semidefinite program that looks for a step, and running SDPB on it |
| `CandidateDirections`, `Rounding`, `Float` | from the solver's numbers to rational directions |
| `Replay`, `Witness`, `Outcome`, `Verify` | the exact tests: of a step, of the end, of bounds and points, of a whole certificate |
| `Checkpoint`, `ReplayCertificate`, `Canonical` | the folder of a reduction; a certificate on another problem; hashes |
| `Certify`, `FeasibilityProgram`, `ObjectiveProgram`, `Symmetry` | what follows a reduction: is there an x, and programs for a solver |
| `Prediction`, `OtherProblems`, `CompleteDirection` | reductions of which something is known in advance |
| `LinearAlgebra`, `LinearAlgebra.Encode`, `cbits/efr_kernel.cpp` | exact linear algebra with FLINT and GMP |
| `Spawn`, `Parallel`, `MemoryLimit`, `Failure`, `Path`, `Time` | processes, threads and other tools |
