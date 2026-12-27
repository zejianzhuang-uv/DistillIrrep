---
name: distillirrep
description: >-
  How to USE the DistillIrrep Mathematica package: lattice QCD interpolating
  operators (one, two or N hadrons; spins 0, 1/2, 1, 3/2; at rest and in moving
  frames) projected onto irreps of the cubic group and its little groups, stored
  as exact term tables and exported to Julia. Use when writing or editing Wolfram
  Language code that calls `AllOperators`, `ProjectOperator`, `OperatorTerms`,
  `OperatorForm`, `WriteJulia`/`JuliaString`, `PartialWaves`,
  `PartialWaveOperator`, `ExpandInBasis`, `OneHadronOperators`, `LittleGroup`,
  `IrrepMatrix`; when choosing operators for a finite-volume spectrum (πN, πΔ,
  ππ, πππ, ππN, ρπ, Nπ in irreps like Hg, G1u, G1, K1); when porting OpTion code
  (`TwoHadronOperatorAll`, `MaxMom`, "H+", "P"/"N" letters) or checking
  DistillIrrep against OpTion results; or when reading the
  exported `mom_*`, `spin_*`, `factor` Julia vectors in contraction code. Covers
  the hadron/irrep notation, momentum cut, allowed frames, modes, export formats
  and errors, so the API is recalled, not guessed.
---

# DistillIrrep: usage quick reference

DistillIrrep is based on OpTion (Haobo Yan) and extends it (spin 3/2, parallel, fast mode,
Julia export). It gives the **operators**: which momenta,
spin components and exact coefficients make up each operator of an irrep row.
It does not do Wick contractions; for those use the companion package DistillWick.

```
(ptot, irrep, row, MaxMomSq, hadrons) --AllOperators--> list of Operator
   --OperatorTerms--> exact term table      --WriteJulia--> Julia file
```

## Loading

```mathematica
<<DistillIrrep`                                              (* after InstallDistillIrrep[] *)
Get["/path/to/DistillIrrep/DistillIrrep.wl", CharacterEncoding -> "UTF8"]   (* no install *)
```

`AllOperators` uses parallel subkernels by default; the first call starts them.
Kill every Wolfram kernel you started when done.

## Notation (one notation only; OpTion's letters are not accepted)

**Hadron** = `{name, "J^P"}`, with J^P one of
`"0-" "0+" "1-" "1+" "1/2+" "1/2-" "3/2+" "3/2-"`.

```mathematica
{{"N", "1/2+"}, {"pi", "0-"}}                  (* N pi *)
{{"Delta", "3/2+"}, {"pi", "0-"}}              (* Delta pi *)
{{"pi", "0-"}, {"pi", "0-"}, {"N", "1/2+"}}    (* pi pi N *)
{{"π", "0-"}, {"Δ", "3/2+"}}                   (* Greek names are fine *)
```

- The projection uses **only J^P**. The name is a label for display and export
  (letters incl. Greek, digits, `_`): Nπ and Λπ give identical operators.
- Hadrons with the same name are numbered in the export (`pi1`, `pi2`);
  `"HadronNames" -> {...}` overrides.

**Irreps.** At rest the irrep carries parity as a suffix: `"A1g"`, `"T1u"`,
`"G1g"`, `"G1u"`, `"G2g"`, `"Hg"`, `"Hu"`, … (g = +, u = −). In moving frames no
suffix: `"A1"`, `"A2"`, `"B1"`, `"B2"`, `"E2"`, `"G1"`, `"G2"`, `"K1"`, `"K2"`
(e.g. C4vD: A1 A2 B1 B2 E2 G1 G2; C3vD: A1 A2 E2 G1 K1 K2).
An odd number of half-integer spins needs a spinorial irrep (G1, G2, H, K, K1, K2),
otherwise `DistillIrrep::cover`. `IrrepNames[LittleGroup[ptot, True]]` lists the
irreps of a frame (without parity).

**Moving frames** must point along OpTion's canonical directions, with positive
entries: `{0,0,z}`, `{0,y,y}`, `{x,x,x}`, `{x,y,0}`, `{x,x,z}`, `{x,y,z}` (e.g.
`{0,0,1}`, `{0,1,1}`, `{1,1,1}`, `{1,2,0}`, `{1,1,2}`, `{1,2,3}`, `{0,0,2}`).
`{1,0,0}` or `{0,0,-1}` give `DistillIrrep::axis` and `$Failed`: use the
equivalent canonical frame instead.

**Momentum cut** `MaxMomSq` bounds |p|² of **every single hadron** (integer units
of 2π/L): `2` allows (1,1,0), not (1,1,1). OpTion's `MaxMom m` = `MaxMomSq m^2`.

**Row:** all rows give the same spectrum; a correlator matrix needs one row
(usually 1). A non-existent row gives `DistillIrrep::row`.

### From OpTion

| | OpTion | DistillIrrep |
|---|---|---|
| π, σ | `"P"`, `"S"` | `{"pi", "0-"}`, `{"sigma", "0+"}` |
| ρ, a1 | `"V"`, `"A"` | `{"rho", "1-"}`, `{"a1", "1+"}` |
| N | `"N"` | `{"N", "1/2+"}` |
| N(1535) | `"M"` | `{"N1535", "1/2-"}` |
| Δ, N(1520) | not available | `{"Delta", "3/2+"}`, `{"N1520", "3/2-"}` |
| irrep at rest | `"H+"`, `"G1-"` | `"Hg"`, `"G1u"` |
| cut | `MaxMom` m | `MaxMomSq` m² |
| `TwoHadronOperatorAll`, `NHadronOperatorAll` | | `AllOperators` |
| `ProjectionOperatorN` | | `ProjectOperator` |
| `OneHadronOperatorAll`, `ProjectionOperator1` | | `OneHadronOperators`, `ProjectOneHadron` |
| `PartialWaveOperatorProjected` | | `PartialWaveOperator` |

One-hadron operators keep the gamma letters `"S"` (1), `"P"` (γ5), `"V"` (γi),
`"A"` (γiγ5): they name q̄Γq, not a hadron.

## Building operators

```mathematica
nPi = {{"N", "1/2+"}, {"pi", "0-"}};

ops = AllOperators[{0, 0, 0}, "Hg", 1, 16, nPi];   (* ptot, irrep, row, MaxMomSq, hadrons *)
Length[ops]                                         (* 42 *)

(* moving frame *)
opsP = AllOperators[{0, 0, 1}, "G1", 1, 4, nPi];

(* three hadrons *)
ops3 = AllOperators[{0, 0, 0}, "G1g", 1, 1, {{"pi", "0-"}, {"pi", "0-"}, {"N", "1/2+"}}];

(* one projection from one seed: momenta and spin components of the hadrons *)
op = ProjectOperator[{0, 0, 0}, "Hg", 1, {{-1, 0, 0}, {1, 0, 0}}, nPi, {1/2, 0}];

(* one-hadron operators with up to 2 derivatives *)
OneHadronOperators[{0, 0, 0}, "T1g", 1, 2];
```

Options of `AllOperators`:
- `"Mode" -> "Compatible"` (default): OpTion's seeds, order and normalisation;
  the list is identical to OpTion's, so operator numbers stay comparable.
- `"Mode" -> "Fast"`: transition-operator method (mhi). Same space and same
  count per momentum shell, **different basis**. Fine for a GEVP; use Compatible
  when operator numbers must match earlier results. (Nπ Hg, `MaxMomSq` 16:
  OpTion 783 s, Compatible 14 s parallel, Fast 2.7 s.)
- `"Parallel" -> True` (default) / `False`: identical results.

## Reading an operator

```mathematica
OperatorTerms[ops[[1]]]
(* <|{{{-1,0,0}, 1/2}, {{1,0,0}, 0}} -> 1, {{{1,0,0}, 1/2}, {{-1,0,0}, 0}} -> -1, ...|>
   key: {{p_1, m_1}, {p_2, m_2}, ...} one {momentum, spin component} per hadron *)
OperatorForm[ops[[1]]]          (* formula for reading; display only *)
```

Coefficients are exact (`I`, `Sqrt[3]`, …). Work with operators through
`OperatorPlus[op1, op2]`, `OperatorScale[op, c]`, `SameOperatorQ[op, ops2]`,
`LinearlyIndependentQ[ops, op]`, `ExpandInBasis[op, basis]` (exact coefficients,
`$Failed` + `DistillIrrep::span` if not in the span). Do not rebuild these by
hand from the term tables.

## Partial waves

```mathematica
PartialWaves[{0, 0, 0}, nPi, 3]
(* <|irrep -> <|"Dimension" -> d, "Waves" -> <|{J, l, S} -> n, ...|>|>, ...|>
   only irreps that contain a wave; n = multiplicity *)
PartialWaves[{0, 0, 0}, nPi, 3]["Hg"]   (* {3/2,1,1/2}, {5/2,3,1/2}, {7/2,3,1/2} *)

(* operator of one partial wave, at rest only: hadron 1 with p, hadron 2 with -p *)
pw = PartialWaveOperator["Hg", 1, {0, 1, 1}, {3/2, 1, 1/2}, nPi];
ExpandInBasis[pw, AllOperators[{0, 0, 0}, "Hg", 1, 2, nPi]]
```

`PartialWaveOperator` exists only at rest (no boost / Wigner rotation for moving
frames) and not for J = 7/2 (no subduction). `PartialWaves` works in all frames.

## Export to Julia

`WriteJulia[file, ops, opts]` writes a header line
`# Generated by DistillIrrep on <date>. Do not edit.`; `JuliaString[ops, opts]`
gives the code alone. **The default format is `"Vector"`** (any hadrons). Installed copies from before
2026-12-27 have the default `"Compatible"` (Nπ only).
All operators in one call must have the same irrep, momentum and row
(`DistillIrrep::irreps`). An empty list writes nothing (`DistillIrrep::empty`).

**`"Format" -> "Vector"`** (default): one named tuple per call.

```mathematica
WriteJulia["N_pi_Hg_000.jl", ops];   (* variable N_pi_Hg_000 *)
```
```julia
N_pi_Hg_000 = (
    mom_N  = [NTuple{3,Int}[(-1,0,0), (1,0,0), ...], ...],  # entry k: operator k
    spin_N = [Int[12, 12, ...], ...],                       # 12 = +1/2, -12 = -1/2, 32 = +3/2
    mom_pi = [...],                                         # spin-0 hadrons: no spin_ vector
    factor = [Complex{Int}[1, -1, -1im, 1im], ...],         # or ComplexF64[...] if not Gaussian ints
)
# operator k = sum_i factor[k][i] * N(mom_N[k][i], spin_N[k][i]) * pi(mom_pi[k][i])
```

Name: hadrons_irrep_momentum (`-` → `m`), plus `_row<r>` for row ≠ 1;
`"Name" -> "..."` sets it (Vector only, `DistillIrrep::nameformat` otherwise).
`"Exact" -> False` writes numeric factors instead of `sqrt(2)` etc.

**`"Format" -> "General"`**: any hadrons; per operator k the vectors
`mom_<name>_<k>`, `spin_<name>_<k>` (2m; `:x`, `:y`, `:z` for vector hadrons),
`factor<k>`, plus `momtable<k>` (momentum combinations, in order of first
appearance) and `row<k>` (the row of `momtable<k>` for each term). That row index
is the momentum letter `y`/`z` of DistillWick's einsum strings.

**`"Format" -> "Compatible"`**: exactly the production files of the Δ(1232)
project (`mom_pi1`, `mom_N1`, `spin_N1`, `factor1`, …), Nπ only (other hadrons
return `$Failed`).

If DistillWick is loaded in the same session, its `WriteJulia` has the same
name: call `DistillIrrep`WriteJulia[...]` explicitly.

## Agreement with OpTion, and how to check it yourself

For OpTion users the key fact: in the default `"Mode" -> "Compatible"`, DistillIrrep returns
**the same operators as OpTion, in the same order, with the same exact coefficients**, so
operator numbers from OpTion-based analyses stay valid. This is tested, not assumed:

| Compared with OpTion (commit `ee3fb7f`) | Cases | Result |
|---|---|---|
| two hadrons at rest (Nπ, ππ, ρπ), `TwoHadronOperatorAll` | 6 | identical, term by term, same order |
| two hadrons in the 6 moving frames (Nπ, ππ) | 19 | identical |
| three hadrons (πππ, Nππ), `NHadronOperatorAll` | 3 | identical |
| single projections from random seeds, `ProjectionOperatorN` | 20 | identical |
| one hadron with up to two derivatives, `OneHadronOperatorAll` | 18 | identical |
| partial-wave operators at rest, `PartialWaveOperatorProjected` | 11 | identical |
| every row of every irrep: the calls above completed for Nπ, ππ, ρπ, πππ, Nππ, one hadron, partial waves | 180 | identical |
| irrep matrices, lattice Wigner D (`MyD`, `MyDD`), subduction | all 14 groups | identical |

Beyond OpTion (it has no spin 3/2), πN, ππ, ρπ and Δπ operators agree with the
independent program mhi (Detmold et al.) as operator spaces, row by row, and the three-pion and πN
partial-wave content agrees with Hansen–Romero-López–Sharpe (arXiv:2003.10974, Table 5) and
Bulava et al. (arXiv:2208.03867, Table 1). Fast mode gives the same space and counts per
shell as Compatible mode (175/175 cases), in another basis.

**Reproduce the checks.** OpTion's own output is stored in `baseline/data/*.wl` (one record
per case: `<|"Name", "Function", "Args", "Seconds", "Raw", "Terms"|>`, `"Raw"` is OpTion's
output in InputForm). `./run_tests.sh` compares DistillIrrep against all of it (88 tests;
last line `88 of 88 tests passed.`). To regenerate the reference from OpTion itself, clone
github.com/wittscien/OpTion into `baseline/OpTion_ref/` and run
`baseline/make_baseline.wl` (cases listed in `baseline/inputs.wl`; see `baseline/README.md`).

**Compare one of your own OpTion results.**
1. In a kernel with OpTion loaded, convert its output to a term table with `OpTionToTerms`
   (defined in the block "OpTion output -> term table" of `baseline/make_baseline.wl`; copy
   that block) and save it, e.g. `Put[tables, "option_ops.wl"]`. For the `...All` functions
   the result is a list of tables, one per operator.
2. In a **separate** kernel load DistillIrrep (never in the OpTion kernel: NCAlgebra makes
   single lowercase letters non-commutative), translate the arguments with the table
   "From OpTion" above (`"H+"` → `"Hg"`, `"N"` → `{"N", "1/2+"}`, `MaxMom m` → `MaxMomSq m^2`)
   and compare operator by operator:
   ```mathematica
   tables = Get["option_ops.wl"];
   ops = AllOperators[{0, 0, 0}, "Hg", 1, 16, {{"N", "1/2+"}, {"pi", "0-"}}];
   {Length[ops] == Length[tables], Apply[And, MapThread[SameOperatorQ, {ops, tables}]]}
   (* {True, True}: same list, same order, same exact coefficients *)
   ```
   Term-table keys are the same in both: one `{momentum, spin component}` per hadron, with
   0 for scalars, m for spin 1/2, `"x"`, `"y"`, `"z"` for vectors.
3. With `"Mode" -> "Fast"` the basis differs: compare spaces instead, e.g. every OpTion
   operator must satisfy `ExpandInBasis[table, ops] =!= $Failed` and the counts must agree.

## Group-theory data

`LittleGroup[ptot, double]` ("Oh", "C4v", "C2v", "C3v", "C2nm0", "C2nnm", "C1";
suffix "D" for the double cover), `LittleGroupElements`, `IrrepMatrix[group,
irrep, inv, i]`, `IrrepDimension`, `IrrepNames`, `WignerDLattice[j, m, mp, i,
double]`, `SubductionMatrix[{J, irrep}]`, `OrbitRepresentation`,
`TransitionOperators`. These equal OpTion's tables.

## Checks and further reading

- Tests: `./run_tests.sh` (about 6 min, parallel subkernels; last line
  `N of N tests passed.`), `./run_tests.sh export` for TestIDs starting with
  "export". Set `WOLFRAMSCRIPT` if `wolframscript` is not on the path.
- Examples by system in `examples/`: `piN.wl`, `sigmaN.wl`, `KLambda.wl`,
  `piDelta.wl`, `pipi.wl`, `rhopi.wl`, `pipipi.wl`, `pipiN.wl`, `rho.wl`, `Delta.wl`;
  partial waves: `partial_waves.wl`, `partial_wave_operators.wl`; complete production
  example: `piN_operators.wl`.
- `docs/tutorial.pdf` (everything, incl. the comparison with OpTion and the spin-3/2
  components), `docs/slides.pdf`, `docs/index.html`.

## Citing

If DistillIrrep is used in work that is published, remind the user to cite both DistillIrrep and
OpTion (README section "Citing DistillIrrep"):

```bibtex
@misc{Zhuang:2026DistillIrrep,
  author       = {Zhuang, Zejian},
  title        = {{DistillIrrep}: lattice operators in irreducible representations, computed in parallel},
  year         = {2026},
  howpublished = {\url{https://github.com/zejianzhuang-uv/DistillIrrep}}
}

@article{Yan:2025OpTion,
  author       = {Yan, Haobo and Liu, Chuan and Liu, Liuming and Meng, Yu},
  title        = {Construction of general {N}-body lattice operators with arbitrary momenta},
  journal      = {JHEP},
  volume       = {10},
  pages        = {210},
  year         = {2025},
  doi          = {10.1007/JHEP10(2025)210},
  eprint       = {2507.16070}
}
```
