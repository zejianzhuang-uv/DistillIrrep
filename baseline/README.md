# Baseline from OpTion

`make_baseline.wl` runs the reference OpTion on the cases of `inputs.wl` and stores the
results in `data/`. DistillIrrep's tests compare against these files; OpTion itself is never
loaded by the package or the tests.

- Reference OpTion: wittscien/OpTion commit `ee3fb7f` (2026-12-07, Haobo Yan), cloned to
  `baseline/OpTion_ref/` (not committed). It bundles NCAlgebra, whose licence differs.
- Run: `wolframscript -code 'Get["/path/baseline/make_baseline.wl", CharacterEncoding -> "UTF8"]'`
  (set `onlyFiles = {...}` before `Get` to run a subset).
- Machine: Apple M4 Max (14 cores), Wolfram 15.0.1, 14 subkernels, `ParallelMap` with
  `Method -> "FinestGrained"`.

## Data files

| File | Content |
|---|---|
| `two_rest.wl` | `TwoHadronOperatorAll` at P = 0 (H+, G2+, G1+ for N P; A1+, T1- for P P; T1+ for V P) |
| `two_moving.wl` | `TwoHadronOperatorAll` in moving frames (0,0,1), (0,1,1), (1,1,1), (1,2,0), (1,1,2), (1,2,3), MaxMom 2 |
| `n_hadron.wl` | `NHadronOperatorAll` for P P P and N P P |
| `single.wl` | 20 random `NHadronOperator` calls (`SeedRandom[2026]`) |
| `partial_wave.wl` | `PartialWaveOperatorProjected` at P = 0 (N P, P P, V P; 11 cases) |
| `one_hadron.wl` | `OneHadronOperatorAll`, raw OpTion output only (converted in Task 6) |
| `rows_two.wl`, `rows_three.wl`, `rows_one.wl`, `rows_partial_wave.wl` | the calls that complete every row of every irrep (180 cases, 2026-12-27) |
| `groupdata.wl` | `Oh`, `OhD`, `Gele`, every `Representation` matrix, `MyD` and `MyDD` for j <= 4, `subduction` |

Each record: `<|"Name", "Function", "Args", "Seconds", "Raw", "Terms"|>`. `"Terms"` is the term
table (key: one `{momentum, spin component}` per hadron; spin component `0` for scalars, the
number m for spin 1/2, `"x"`, `"y"`, `"z"` for vectors), or a list of them.

## Timing (wall time per case)

| Case | Seconds |
|---|---|
| H+, N P, P = 0, MaxMom 4 (42 operators) | 783 |
| G2+ / G1+, N P, P = 0, MaxMom 3 | 176 / 175 |
| each one-hadron irrep at P = 0, up to 2 derivatives | 58–65 |
| T1+, V P, P = 0, MaxMom 2 | 38 |
| G1+, N P P, P = 0, MaxMom 1 | 34 |
| all other cases | < 30 each |

Total wall time 783 s: the single H+ case sets it, the other 65 cases finish in parallel
beside it. The rows cases (`rows_*.wl`) were run later: 231 calls (51 of them already in the
other files, not stored twice) in 315 s on 12 subkernels.

## DistillIrrep compared with OpTion

MaxMom below is OpTion's bound on |p|; in DistillIrrep the same cases use `MaxMomSq` = MaxMom²
(DistillIrrep bounds |p|²).

Same machine, same 42 operators, identical term by term (`AllOperators`, compatibility mode):

| H+, N P, P = 0, MaxMom 4 | Seconds |
|---|---|
| OpTion `TwoHadronOperatorAll` | 783 |
| DistillIrrep, `"Parallel" -> False` | 114 |
| DistillIrrep, `"Parallel" -> True` (14 subkernels) | 14 |
| DistillIrrep, `"Mode" -> "Fast"`, `"Parallel" -> False` | 5.5 |
| DistillIrrep, `"Mode" -> "Fast"`, `"Parallel" -> True` | 2.7 |

Fast mode gives the same span and the same number of operators per momentum shell
(checked for all 175 two- and N-hadron baseline cases), but a different basis.

The first 28 `...All` baseline cases together take about 40 s with DistillIrrep in parallel.

| One hadron, T1+, P = 0, MaxND 2 (8 operators) | Seconds |
|---|---|
| OpTion `OneHadronOperatorAll` | 64 |
| DistillIrrep `OneHadronOperators`, `"Parallel" -> False` | 25 |
| DistillIrrep `OneHadronOperators`, `"Parallel" -> True` | 3 |

## mhi data

`mhi_pidelta_p1.wl`, `mhi_piN_moving.wl` and `mhi_rows.wl` (every row) are not OpTion output:
they hold operators made once with mhi (Detmold et al.) for the independent checks, changed to our spin basis.
How they were made is in `../CLAUDE.md` ("Independent checks with mhi"). Do not edit them.
