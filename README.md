# DistillIrrep

Lattice QCD interpolating operators projected onto irreducible representations of the
cubic group and its little groups, written as **data**: every operator is a table of
terms (coefficient, and the momentum and spin component of each hadron). The tables are
exported to Julia and to the momentum indices used by
[DistillWick](https://github.com/zejianzhuang-uv/DistillWick).

DistillIrrep is a rewrite of **OpTion** by Haobo Yan
([github.com/wittscien/OpTion](https://github.com/wittscien/OpTion), MIT license). The
group-theory tables, the phase conventions and the construction of the operators are
OpTion's. In compatibility mode (the default), DistillIrrep gives OpTion's operators term
by term, in the same order. If you use it, please cite the OpTion paper:

> Haobo Yan, Chuan Liu, Liuming Liu, and Yu Meng, JHEP 10 (2025) 210
> [arXiv:2507.16070](https://arxiv.org/abs/2507.16070)

(citation as given in OpTion's README).

The fast mode uses the transition-operator method of **mhi** (Multi-Hadron Interpolators,
W. Detmold et al., [github.com/LatticeQCDTools/mhi](https://github.com/LatticeQCDTools/mhi),
MIT license).

What is different from OpTion:
- Operators are term tables, not display expressions, so they can be exported directly.
- No NCAlgebra: derivatives are ordered pairs. OpTion and NCAlgebra are never loaded, so
  the package can be used together with other packages (NCAlgebra makes every
  single lowercase letter non-commutative).
- Parallel subkernels where the work is independent; a fast mode.
- Automatic tests against OpTion's own output.

A tutorial with a comparison to OpTion (speed, form of the output) is in
`docs/tutorial.pdf`.

## Requirements

Mathematica / Wolfram (tested with 13.3 and 15.0) or `wolframscript`. No other packages.

## Quick start

```wolfram
Get["/path/to/DistillIrrep/DistillIrrep.wl", CharacterEncoding -> "UTF8"];

(* all N pi operators in H+ (row 1) at P = 0, hadron momenta with |p|^2 <= 16 *)
ops = AllOperators[{0, 0, 0}, "H+", 1, 16, {"N", "P"}];
Length[ops]                     (* 42, as OpTion's TwoHadronOperatorAll with MaxMom 4 *)
OperatorTerms[ops[[1]]]
(* <|{{{-1,0,0}, 1/2}, {{1,0,0}, 0}} -> 1, {{{1,0,0}, 1/2}, {{-1,0,0}, 0}} -> -1, ...|> *)
OperatorForm[ops[[1]]]          (* the same operator as a formula (display only) *)
OperatorTable[ops[[1]]]         (* one row per term, in export order *)
OperatorPlot[ops[[1]]]          (* momentum space, colour = phase *)

(* the Julia file the production code reads *)
WriteJulia["piN_operators.jl", Take[ops, 5]];
```

## Functions

| Function | What it does |
|---|---|
| `AllOperators[ptot, irrep, row, MaxMomSq, hadrons]` | all independent operators (OpTion's `TwoHadronOperatorAll`, `NHadronOperatorAll`) |
| `ProjectOperator[ptot, irrep, row, moms, hadrons, spins]` | one projection from one seed (OpTion's `ProjectionOperatorN`) |
| `OneHadronOperators[ptot, irrep, row, maxND]` | one-hadron operators with up to two derivatives (`OneHadronOperatorAll`) |
| `ProjectOneHadron[ptot, irrep, row, J, M, JD, gamma, ND]` | one one-hadron projection (`ProjectionOperator1`) |
| `JuliaString[ops]`, `WriteJulia[file, ops]` | export (formats below) |
| `OperatorTerms`, `OperatorPlus`, `OperatorScale`, `SameOperatorQ`, `LinearlyIndependentQ` | work with operators |
| `OperatorForm[op]`, `OperatorTable[op]`, `OperatorPlot[op]` | display only (formula, table, 3D picture; native Mathematica output); the operator is not changed |
| `OrbitRepresentation`, `TransitionOperators` | the matrices of the fast mode |
| `LittleGroup`, `LittleGroupElements`, `IrrepMatrix`, `IrrepNames`, `WignerDLattice`, `SubductionMatrix`, ... | group-theory data |

`MaxMomSq` bounds the squared momentum |p|² of every hadron (so `2` allows (1,1,0) but not
(1,1,1)). OpTion's `MaxMom` bounds |p| instead: OpTion's `MaxMom` m is `MaxMomSq` = m².

Hadrons: `"P"` (pseudoscalar), `"S"`, `"V"`, `"A"`, `"N"` (spin 1/2, positive parity),
`"M"` (spin 1/2, negative parity), `"D"` (spin 3/2, positive parity), `"E"` (spin 3/2,
negative parity), or `{spin, parity}` such as `{3/2, "+"}`. A letter stands for J^P only:
`"N"` is any 1/2+ baryon, `"D"` any 3/2+ one (Delta, Sigma*, Xi*, Omega). Give the particle
names at the export with `"HadronNames"`. Spin 3/2 is not in OpTion (see the tutorial,
section "Spin 3/2").

Irreps: at rest with parity (`"A1+"`, `"G1-"`, `"H+"`, ...); in moving frames without
(`"A1"`, `"E2"`, `"G1"`, `"K1"`, ...). Total momenta in a moving frame must point along
OpTion's axes, e.g. `{0,0,1}`, `{0,1,1}`, `{1,1,1}`, `{1,2,0}`, `{1,1,2}`, `{1,2,3}`
(other directions give the message `DistillIrrep::axis`).

## Modes

- `"Mode" -> "Compatible"` (default): OpTion's seeds, order and normalisation. The operator
  list is identical to OpTion's, so existing operator numbers stay valid.
- `"Mode" -> "Fast"`: one exact linear-algebra problem per momentum orbit. Same span and
  the same number of operators per momentum shell, but a different basis.
- `"Parallel" -> True` (default) uses subkernels; the result is identical to the serial one.

Timing (Apple M4 Max, 14 subkernels), N pi, H+, P = 0, MaxMomSq 16, 42 operators:
OpTion 783 s; compatible 114 s serial, 14 s parallel; fast 5.5 s serial, 2.7 s parallel.
Details in `baseline/README.md`.

## Export formats

`"Format" -> "Compatible"` (N pi only) writes exactly the files the production code
reads now, e.g.

```julia
mom_pi1 = NTuple{3,Int}[(1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0)]
mom_N1 = NTuple{3,Int}[(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0)]
spin_N1 = Int[12, 12, 12, 12]
factor1 = [complex(1, 0), complex(-1, 0), complex(0, -1), complex(0, 1)]
```

(`12` means m = +1/2, `-12` means m = -1/2.) `"Format" -> "General"` works for any hadrons:
`mom_<name>_<k>` and `spin_<name>_<k>` per hadron (spin as 2m, or `:x`, `:y`, `:z` for
vectors), `factor<k>`, the table of momentum combinations `momtable<k>` and the row
`row<k>` of each term in it (DistillWick's momentum index). Coefficients are exact
(`sqrt(2)`, ...) unless `"Exact" -> False`.

`"Format" -> "Vector"` gives one named tuple per irrep with one vector per field (entry k
for operator k), so files of different irreps can be loaded together:

```julia
N_pi_Hg_000 = (
    mom_N = [
        NTuple{3,Int}[(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0)],
        ...
    ],
    spin_N = [
        Int[12, 12, 12, 12],
        ...
    ],
    mom_pi = [...],
    factor = [...],
)
```

Use it as `N_pi_Hg_000.mom_N[2]`. It has the momenta of every hadron, the spins of every
hadron with spin, coded as in the production files (`12` = +1/2, `-12` = -1/2, `32` = +3/2;
never confused with an integer m), and the factors as Julia literals
(`Complex{Int}[1, -1im, 1 - 1im]`, or `ComplexF64[...]` when a coefficient is not a Gaussian
integer); no `momtable` and `row`. The name is made of the hadron names, the irrep (`+` →
`g`, `-` → `u`), the total momentum (`-` → `m`, e.g. `00m1`) and `_row<r>` when the row is
not 1; `"Name" -> "piN_Hg_000"` sets it by hand. All operators of one call must have the
same irrep, momentum and row.

`WriteJulia` starts every file with `# Generated by DistillIrrep on <date>. Do not edit.`
and an empty line; `JuliaString` gives the code alone.

## Tests

```sh
./run_tests.sh            # all tests
./run_tests.sh export     # only TestIDs starting with "export"
```

The last line must be `N of N tests passed.` (set `WOLFRAMSCRIPT` if `wolframscript` is
not on the path). The tests compare with OpTion's own output stored in `baseline/data/`
(66 cases, made from OpTion commit `ee3fb7f`; see `baseline/README.md`), with the
production files `../MMA_Delta1232/piN_operators*.jl`, and with the three-pion table of
Hansen, Romero-López and Sharpe (arXiv:2003.10974, Table 5).

## License

MIT, see `LICENSE` (copyright of OpTion and of DistillIrrep).
