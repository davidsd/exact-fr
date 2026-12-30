# exact-fr

Exact facial reduction of semidefinite programs with rational data. Some semidefinite programs have a
dual without a positive definite solution, and interior-point solvers have trouble with them. Facial
reduction replaces such a program by a smaller one without this defect. Here every step is proved in
exact arithmetic.

Note/Disclaimer: This library was entirely vibe-coded using Claude Opus 5.5, Fable 5.2, and GPT-6.3 Astra.

| Folder | What |
|---|---|
| [`exact-fr`](exact-fr) | the Haskell library and the program that reduce a problem and write a certificate. Start with its README |
| [`exact-fr-check`](exact-fr-check) | a separate program that checks certificates. It shares no code with `exact-fr` |
| [`docs`](docs) | the [file formats and claims](docs/formats.md), more about the [commands](docs/commands.md), and [reductions with known steps](docs/known-steps.md) |
| `test-fixtures` | files that the tests of both packages read |

The license is BSD-3-Clause ([LICENSE](LICENSE)).
