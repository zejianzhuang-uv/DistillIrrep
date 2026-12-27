<p align="center"><img src="docs/logo-name.svg" alt="DistillIrrep" width="440"></p>
<p align="center"><a href="https://zejianzhuang-uv.github.io/DistillIrrep/docs/"><b>Documentation website</b></a></p>

# DistillIrrep

Lattice QCD interpolating operators projected onto irreducible representations (irreps) of
the cubic group and its little groups, in Mathematica, exported to Julia.

You give the total momentum, the irrep and its row, a momentum cut and the hadrons.
DistillIrrep

1. builds all linearly independent one-, two- or N-hadron operators of that irrep
   (hadron spins 0, 1/2, 1 and 3/2; at rest and in moving frames);
2. stores every operator as **data**: a table of terms, each term the momentum and spin
   component of every hadron and an exact coefficient;
3. writes the tables as Julia files that a contraction code can `include` directly, in the
   format of our production code or in a general one that matches the momentum indices of
   [DistillWick](https://github.com/zejianzhuang-uv/DistillWick).

DistillIrrep is based on **OpTion** by Haobo Yan
([github.com/wittscien/OpTion](https://github.com/wittscien/OpTion), MIT license), and most
of it follows Yan's code: the group-theory tables, the phase conventions and the
construction of the operators are OpTion's, and in the default mode the operators are
OpTion's, term by term and in the same order. On this basis we added hadrons of spin 3/2,
parallel computing, a fast mode, operators stored as data, and the export to Julia.

**If you use DistillIrrep, please cite both DistillIrrep and OpTion:** see
[Citing DistillIrrep](#citing-distillirrep).

The fast mode uses the transition-operator method of **mhi** (W. Detmold et al.,
[github.com/LatticeQCDTools/mhi](https://github.com/LatticeQCDTools/mhi), MIT license).

### Why DistillIrrep

> [!TIP]
> **Parallel computing: 56 times faster than OpTion, with identical operators.**
> OpTion runs serially. DistillIrrep projects the operators in parallel on all your CPU cores:
> the 42 N π operators of Hg at rest take **14 s instead of 783 s (13 minutes)**. The fast mode
> needs only **2.7 s** for the same operator space, **290 times faster**.

<p align="center"><img src="docs/speed.svg" width="760" alt="Time for the 42 N π operators of Hg at rest: OpTion 783 s; DistillIrrep 114 s serial, 14 s parallel, 2.7 s parallel in fast mode"></p>

Speed was one reason for DistillIrrep; the output was the other. OpTion returns display
expressions, and turning them into input for a contraction code needed a separate 262-line
conversion script. It also loads NCAlgebra, which makes every single lowercase letter
non-commutative. DistillIrrep keeps OpTion's physics and extends the rest:

| | OpTion | DistillIrrep |
|---|---|---|
| **Parallel computing** | no, serial only | **yes**, same result as serial |
| **Time**: N π, Hg, P = 0, 42 operators | 783 s | **14 s** (same operators), **2.7 s** (fast mode) |
| Output | display expressions | term tables (data) |
| Export to Julia | separate script | `WriteJulia`, three formats |
| Side effects | NCAlgebra (`a`, `b`, … non-commutative) | none |
| Hadron spins | 0, 1/2, 1 | 0, 1/2, 1, 3/2 |
| Tests | — | 82 automatic tests |

Times: Apple M4 Max, 14 parallel subkernels; serially, DistillIrrep needs 114 s (fast mode 5.5 s).

## Highlights

- **Fast, with parallel computing.** All 42 N π operators of Hg at rest (|p|² ≤ 16) take
  783 s with OpTion; DistillIrrep gives the identical operators in 114 s serially and in
  14 s on 14 parallel subkernels (56 times faster). The fast mode (mhi's method) needs
  2.7 s for the same operator space.
- **Scattering operators checked against other programs and papers.**
  - Two hadrons at rest and in 6 moving frames, N hadrons, one hadron: identical to
    OpTion's own output, term by term, in all 257 reference cases, in every
    row of every irrep.
  - π N, π π, ρ π and Δ π (spin 3/2), at rest and in moving frames: the same operator space
    as the independent program mhi (Detmold et al.), row by row.
  - π π π: the same content as Hansen, Romero-López and Sharpe
    ([arXiv:2003.10974](https://arxiv.org/abs/2003.10974), Table 5) for all 8 momentum sets.
  - π N partial waves per irrep in the moving frames: identical to Bulava et al.
    ([arXiv:2208.03867](https://arxiv.org/abs/2208.03867), Table 1).
  - Partial-wave operators: identical to OpTion's, term by term (11 cases).
- **Beyond OpTion.** Spin-3/2 hadrons (π Δ), exact term tables as data, and direct export
  to Julia files that the contraction code reads, byte for byte equal to our production
  files.

Details of each check are in [Validation](#validation).

The tutorial `docs/tutorial.pdf` explains everything below in detail, with the comparison
to OpTion; `docs/slides.pdf` is a short talk.

## Requirements

Mathematica / Wolfram or `wolframscript`; no other packages. Tested with Wolfram 15.0
(earlier versions also with Mathematica 13.3).

## Installation

```wolfram
Import["https://raw.githubusercontent.com/zejianzhuang-uv/DistillIrrep/main/install.m"];
InstallDistillIrrep[]
```

This copies the package to `$UserBaseDirectory/Applications/DistillIrrep`. Running it
again installs the latest version and deletes the old one first. Then load the package in
any session with

```wolfram
<<DistillIrrep`                (* or: Needs["DistillIrrep`"] *)
```

(start a new kernel session if an older version was already loaded). Without installing,
load the file directly:
`Get["/path/to/DistillIrrep/DistillIrrep.wl", CharacterEncoding -> "UTF8"]`.

Both can be evaluated again in the same kernel: `<<` reads the package again, `Needs` skips a package that is
already loaded. Results computed before are kept.

Loading prints a short message with the documentation link and the citation. To turn it off, set
`$DistillIrrepStartupMessages = False` before loading.

## Quick start

```wolfram
<<DistillIrrep`

(* all N pi operators in Hg (row 1) at P = 0, hadron momenta with |p|^2 <= 16 *)
ops = AllOperators[{0, 0, 0}, "Hg", 1, 16, {{"N", "1/2+"}, {"pi", "0-"}}];
Length[ops]                    (* 42, as OpTion's TwoHadronOperatorAll with MaxMom 4 *)

OperatorTerms[ops[[1]]]        (* the data: {{p_N, m_N}, {p_pi, 0}} -> coefficient *)
(* <|{{{-1,0,0}, 1/2}, {{1,0,0}, 0}} -> 1, {{{1,0,0}, 1/2}, {{-1,0,0}, 0}} -> -1, ...|> *)

OperatorForm[ops[[1]]]         (* the same operator as a formula, for reading *)

(* the first 5 operators, as one Julia variable N_pi_Hg_000 *)
WriteJulia["N_pi_Hg_000.jl", Take[ops, 5]];

(* three hadrons: pi pi N in G1g; the names number themselves: pi1, pi2, N3 *)
ops3 = AllOperators[{0, 0, 0}, "G1g", 1, 1,
  {{"pi", "0-"}, {"pi", "0-"}, {"N", "1/2+"}}];
WriteJulia["pi1_pi2_N3_G1g_000.jl", ops3];
```

## Examples

One file per system; open the one you need in Mathematica and evaluate it cell by cell. Where a reference
exists, the expected number of operators is printed next to the result.

| File in `examples/` | Content |
|---|---|
| [`piN.wl`](examples/piN.wl) | πN: at rest and in moving frames |
| [`piN_operators.wl`](examples/piN_operators.wl) | πN: the operators of our Δ(1232) production run, compared with the production files |
| [`sigmaN.wl`](examples/sigmaN.wl) | σN at rest |
| [`KLambda.wl`](examples/KLambda.wl) | KΛ at rest |
| [`piDelta.wl`](examples/piDelta.wl) | πΔ (spin 3/2): at rest and in a moving frame |
| [`pipi.wl`](examples/pipi.wl) | ππ: at rest and in moving frames |
| [`rhopi.wl`](examples/rhopi.wl) | ρπ at rest |
| [`pipipi.wl`](examples/pipipi.wl) | πππ at rest |
| [`pipiN.wl`](examples/pipiN.wl) | ππN: at rest and in a moving frame |
| [`rho.wl`](examples/rho.wl) | ρ channel: quark bilinears, also with derivatives |
| [`Delta.wl`](examples/Delta.wl) | one Δ: which irreps contain it |
| [`partial_waves.wl`](examples/partial_waves.wl) | which partial waves (J, l, S) are in which irrep |
| [`partial_wave_operators.wl`](examples/partial_wave_operators.wl) | operators of one partial wave: P and F wave of πN, D wave of ππ |

## Functions

| Function | What it does |
|---|---|
| `AllOperators[ptot, irrep, row, MaxMomSq, hadrons]` | all independent operators (OpTion's `TwoHadronOperatorAll`, `NHadronOperatorAll`) |
| `ProjectOperator[ptot, irrep, row, moms, hadrons, spins]` | one projection from one seed (OpTion's `ProjectionOperatorN`) |
| `OneHadronOperators[ptot, irrep, row, maxND]` | one-hadron operators with up to two derivatives (`OneHadronOperatorAll`) |
| `ProjectOneHadron[ptot, irrep, row, J, M, JD, gamma, ND]` | one one-hadron projection (`ProjectionOperator1`) |
| `WriteJulia[file, ops]`, `JuliaString[ops]` | Julia export, as a file or as a string |
| `OperatorTerms`, `OperatorPlus`, `OperatorScale`, `SameOperatorQ`, `LinearlyIndependentQ` | work with operators |
| `OperatorForm[op]` | the operator as a formula (display only) |
| `PartialWaves[ptot, {h1, h2}, lmax]` | which partial waves (J, ℓ, S) occur in each irrep, and how often |
| `PartialWaveOperator[irrep, row, p, {J, ℓ, S}, {h1, h2}]` | the operator of one partial wave at rest (OpTion's `PartialWaveOperatorProjected`) |
| `ExpandInBasis[op, basis]` | exact coefficients of an operator in a basis, e.g. a partial wave in the operators of `AllOperators` |
| `OrbitRepresentation`, `TransitionOperators` | the matrices of the fast mode |
| `LittleGroup`, `LittleGroupElements`, `IrrepMatrix`, `IrrepNames`, `WignerDLattice`, `SubductionMatrix`, … | group-theory data |

**Momentum cut.** `MaxMomSq` bounds |p|² of every hadron: `2` allows (1,1,0) but not
(1,1,1). OpTion's `MaxMom` bounds |p| instead; OpTion's `MaxMom` m is `MaxMomSq` m².

**Moving frames.** A moving frame must point along OpTion's axes:
`{0,0,1}`, `{0,1,1}`, `{1,1,1}`, `{1,2,0}`, `{1,1,2}`, `{1,2,3}`
(otherwise the message `DistillIrrep::axis`).

## Notation

**Hadrons.** Each hadron is a pair `{name, "J^P"}`:

```wolfram
{{"N", "1/2+"}, {"pi", "0-"}}                     (* N pi *)
{{"Lambda", "1/2+"}, {"pi", "0-"}}                (* Lambda pi *)
{{"Delta", "3/2+"}, {"pi", "0-"}}                 (* Delta pi *)
{{"pi", "0-"}, {"pi", "0-"}, {"pi", "0-"}}        (* three pions *)
```

- `"J^P"` is the spin and the intrinsic parity: `"0-"`, `"0+"`, `"1-"`, `"1+"`, `"1/2+"`,
  `"1/2-"`, `"3/2+"`, `"3/2-"`. The projection uses only J^P.
- `name` is a label for `OperatorForm` and the export (variable and field names), so use
  letters (Greek too: `"π"`, `"Δ"`, valid in Julia), digits and `_`. It has no physical meaning in the package: N π and Λ π give the
  same operators. Hadrons with the same name are numbered in the export (`pi1`, `pi2`);
  `"HadronNames" -> {...}` in `WriteJulia` / `JuliaString` overrides the names.

**Spin components.** The labels in the term table and in the exported files:

| Hadron | Component | Term table | `"Vector"` (default), `"Compatible"` | `"General"` |
|---|---|---|---|---|
| spin 0 (π, σ) | – | `0` | no `spin_` vector | `0` |
| spin 1/2 (N, Λ) | m = +1/2, −1/2 | `1/2`, `-1/2` | `12`, `-12` | `1`, `-1` |
| spin 1 (ρ, a1) | direction x, y, z | `"x"`, `"y"`, `"z"` | `:x`, `:y`, `:z` | `:x`, `:y`, `:z` |
| spin 3/2 (Δ) | m = +3/2, +1/2, −1/2, −3/2 | `3/2`, `1/2`, `-1/2`, `-3/2` | `32`, `12`, `-12`, `-32` | `3`, `1`, `-1`, `-3` |

`32` means m = +3/2, not thirty-two; m is the spin component along z, not the helicity. `:x`, `:y`, `:z` are
the polarization directions, for ρ_i = q̄ γ_i q simply γ1, γ2, γ3. In terms of m (convention of the package):
ρ(±1) = ∓(ρ_x ∓ iρ_y)/√2, ρ(0) = ρ_z, as in [OpTion](https://arxiv.org/abs/2507.16070), eq. (3.2). Most textbooks
use the opposite sign of i, ρ(±1) = ∓(ρ_x ± iρ_y)/√2; both are in Varshalovich et al.,
[*Quantum Theory of Angular Momentum*](https://doi.org/10.1142/0270), section 1.2, eq. (11). More in the [tutorial](docs/tutorial.pdf), section 3.5.

**Irreps.** At rest the irrep carries its parity: `g` = + (gerade), `u` = − (ungerade), as
in the lattice literature: `"A1g"`, `"T1u"`, `"G1g"`, `"Hg"`, `"G2u"`, …. In moving frames
there is no parity: `"A1"`, `"E2"`, `"G1"`, `"K1"`, …. The names are valid variable names,
so the export uses them unchanged (`N_pi_Hg_000`).

**Compared with OpTion.** DistillIrrep gives the same operators as OpTion; only the input
is written differently:

| | OpTion | DistillIrrep |
|---|---|---|
| 0−, 0+ (π, σ) | `"P"`, `"S"` | `{"π", "0-"}`, `{"σ", "0+"}` |
| 1−, 1+ (ρ, a1) | `"V"`, `"A"` | `{"ρ", "1-"}`, `{"a1", "1+"}` |
| 1/2+ (N, Λ) | `"N"` | `{"N", "1/2+"}`, `{"Λ", "1/2+"}` |
| 1/2− (N(1535)) | `"M"` | `{"N1535", "1/2-"}` |
| 3/2+ (Δ) | not available | `{"Δ", "3/2+"}` |
| 3/2− (N(1520)) | not available | `{"N1520", "3/2-"}` |
| irrep at rest | `"H+"`, `"G1-"` | `"Hg"`, `"G1u"` |
| irrep in a moving frame | `"G1"` | `"G1"` |
| momentum cut | `MaxMom` m (bounds \|p\|) | `MaxMomSq` m² (bounds \|p\|²) |

One-hadron operators (`OneHadronOperators`, `ProjectOneHadron`) keep the names of the
gamma structure in q̄ Γ q: `"S"` (Γ = 1), `"P"` (γ5), `"V"` (γi), `"A"` (γi γ5).

## Modes

- `"Mode" -> "Compatible"` (default): OpTion's seeds, order and normalisation. The list is
  identical to OpTion's, so operator numbers in existing analyses stay valid.
- `"Mode" -> "Fast"`: one exact linear-algebra problem per momentum orbit. The same space
  and the same number of operators per momentum shell, in a different basis.
- `"Parallel" -> True` (default) uses subkernels; the result is identical to the serial one.

Timing on an Apple M4 Max with 14 subkernels (N π, Hg, P = 0, `MaxMomSq` 16, 42 operators):
OpTion 783 s; compatible mode 114 s serial, 14 s parallel; fast mode 5.5 s serial, 2.7 s
parallel. Details in `baseline/README.md`.

## Export formats

Three formats, shown for the operators `ops` of the [quick start](#quick-start).

**`"Format" -> "Vector"`** (default): one named tuple per irrep, one vector per field (entry k for
operator k). Files of different irreps can be loaded together.

```mathematica
WriteJulia["N_pi_Hg_000.jl", Take[ops, 5]];
```

```julia
# Generated by DistillIrrep on 2026-12-12. Do not edit.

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
    factor = [
        Complex{Int}[1, -1, -1im, 1im],
        ...
    ],
)
```

Use it as `N_pi_Hg_000.mom_N[2]`. Spins are coded as in the production files: `12` = +1/2,
`-12` = −1/2, `32` = +3/2, so they are never confused with an integer m. Hadrons with spin
0 have no `spin_` vector. Coefficients are Julia literals: `Complex{Int}[...]` if all are
Gaussian integers, else `ComplexF64[...]` (`sqrt(2)`, … exact unless `"Exact" -> False`).
The name is built from the hadron names, the irrep, the total
momentum (`-` → `m`) and `_row<r>` for rows other than 1; `"Name" -> "..."` sets it by
hand. All operators of one call must have the same irrep, momentum and row.

**`"Format" -> "General"`**: any hadrons, one variable per field and operator (the last number is the operator):

```mathematica
WriteJulia["N_pi_Hg_general.jl", Take[ops, 5], "Format" -> "General"];
```

```julia
mom_N_1 = NTuple{3,Int}[(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0)]
spin_N_1 = Int[1, 1, 1, 1]
mom_pi_1 = NTuple{3,Int}[(1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0)]
spin_pi_1 = Int[0, 0, 0, 0]
factor1 = [complex(1, 0), complex(-1, 0), complex(0, -1), complex(0, 1)]
momtable1 = NTuple{2,NTuple{3,Int}}[((-1, 0, 0), (1, 0, 0)), ((1, 0, 0), (-1, 0, 0)), ...]
row1 = Int[1, 2, 3, 4]
```

Spins are written as 2m (`1` = +1/2), those of vector hadrons as `:x`, `:y`, `:z`. `momtable<k>` lists the
momentum combinations and `row<k>` gives the row of each term in it (DistillWick's momentum index).

**`"Format" -> "Compatible"`** (N π only): exactly the files our production code reads now:

```mathematica
WriteJulia["piN_operators.jl", Take[ops, 5], "Format" -> "Compatible"];
```

```julia
mom_pi1 = NTuple{3,Int}[(1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0)]
mom_N1 = NTuple{3,Int}[(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0)]
spin_N1 = Int[12, 12, 12, 12]
factor1 = [complex(1, 0), complex(-1, 0), complex(0, -1), complex(0, 1)]
```

Spins are coded as in the vector format. The variables are numbered 1, 2, … in every file, so the files of
two irreps cannot be loaded together.

`WriteJulia` starts every file with `# Generated by DistillIrrep on <date>. Do not edit.`;
`JuliaString` gives the code alone.

## Validation

**Short answer: yes, DistillIrrep reproduces OpTion exactly and agrees with mhi and the papers below**, at the
level given in the column "Compared".

| Reference | Operators | Compared | Result |
|---|---|---|---|
| OpTion (its own output) | two hadrons at rest (N π, π π, ρ π) | every operator, term by term, in OpTion's order | 6/6 cases identical |
| OpTion | two hadrons in the 6 moving frames (N π, π π) | the same | 19/19 identical |
| OpTion | three hadrons (π π π, N π π) | the same | 3/3 identical |
| OpTion | single projections from random seeds | the same | 20/20 identical |
| OpTion | one hadron with up to two derivatives | the same | 18/18 identical |
| OpTion | partial-wave operators at rest (N π, π π, ρ π; ℓ ≤ 4) | the same | 11/11 identical |
| OpTion | irrep matrices, lattice Wigner D, subduction | every matrix | identical (all 14 groups) |
| mhi (Detmold et al.) | π N in the 6 moving frames, \|p\|² ≤ 4 | operator space of every irrep | same space for every irrep |
| mhi | π Δ (spin 3/2) at rest, \|p\|² = 1, 2 | operator space of every irrep and row | same space |
| mhi, character formula | π Δ at rest and at P = (0,0,1) | number of operators per momentum shell | same numbers |
| Hansen, Romero-López, Sharpe ([arXiv:2003.10974](https://arxiv.org/abs/2003.10974), Table 5) | π π π, trivial S₃ | irreps in each momentum set | 8/8 sets identical |
| Bulava et al. ([arXiv:2208.03867](https://arxiv.org/abs/2208.03867), Table 1) | π N partial waves per irrep, ℓ ≤ 2 | which (J, ℓ) in which irrep | moving frames identical; at rest see below |
| our production files | exported π N operators (Hg, G2g) | the Julia files | byte for byte identical |

- **Identical** means the same list of operators in the same order with the same exact coefficients, so
  operator numbers in analyses made with OpTion stay valid.
- **Same space** means the same operators up to a change of basis: mhi uses another algorithm and chooses its
  own basis, so the rank of our operators, of mhi's, and of both together is compared (all three equal).
  Before the comparison mhi's spin-3/2 basis is mapped to ours.
- Bulava et al. at rest: the paper lists (5/2, 2) in H_g and G_2g. These are box-matrix labels that ignore the
  intrinsic parities (Morningstar et al. 2017); with the parities of N and π the irreps are H_u and G_2u, which
  is what `PartialWaves` gives.
- Also checked internally: the fast mode spans the same space with the same counts per shell as the
  compatibility mode (28/28 cases).
- Not yet checked against any reference: π Δ operators in moving frames beyond the counts; partial-wave
  operators exist only at rest.

## Tests

```sh
./run_tests.sh            # all tests (about 6 minutes; starts parallel subkernels)
./run_tests.sh export     # only TestIDs starting with "export"
```

The last line must be `N of N tests passed.` Set `WOLFRAMSCRIPT` if `wolframscript` is not
on the path. The reference data are in `baseline/`: OpTion's output (`baseline/data/`, made
from OpTion commit `ee3fb7f`, see `baseline/README.md`), mhi's operators
(`baseline/mhi_*.wl`) and copies of the production files (`baseline/production/`).

## Using DistillIrrep with an AI assistant

The file [`skills/distillirrep/SKILL.md`](skills/distillirrep/SKILL.md) is a short usage guide written for AI
coding assistants: the input rules, the functions and options, the export formats and the common
errors. With it, an assistant writes DistillIrrep code from the actual API instead of guessing.

- **Claude Code**: copy the folder to your skills folder; Claude then loads it whenever a task
  uses DistillIrrep.
  ```sh
  mkdir -p ~/.claude/skills/distillirrep
  curl -L -o ~/.claude/skills/distillirrep/SKILL.md \
    https://raw.githubusercontent.com/zejianzhuang-uv/DistillIrrep/main/skills/distillirrep/SKILL.md
  ```
  For a single project, use `.claude/skills/distillirrep/` inside the project instead of `~/.claude/skills/`.
- **Other assistants** (Codex, Cursor, Copilot, ChatGPT, …): add the file to the conversation or
  the project context, or point to it from your `AGENTS.md` or rules file, e.g.
  "Before writing DistillIrrep code, read `skills/distillirrep/SKILL.md`."

## Repository layout

| Path | Content |
|---|---|
| `DistillIrrep.wl`, `Kernel/` | the package (loader and one file per part) |
| `tests.wl`, `run_tests.sh` | automatic tests |
| `baseline/` | reference data for the tests and the script that made OpTion's |
| `examples/` | one file per system (see [Examples](#examples)); Julia output of the π N example |
| `skills/distillirrep/` | usage guide for AI assistants (see above) |
| `docs/` | `tutorial.pdf`, `slides.pdf` |
| `tutorial/` | LaTeX sources of the tutorial and the slides |

## Citing DistillIrrep

If DistillIrrep helps your work, for example **because the parallel version saves you time**, please
cite both:

- **DistillIrrep** (this package), for the parallel and fast computation, the spin-3/2 hadrons
  and the export to Julia;
- **OpTion** (H. Yan, C. Liu, L. Liu and Y. Meng, JHEP 10 (2025) 210,
  [arXiv:2507.16070](https://arxiv.org/abs/2507.16070)), for the group theory and the
  construction of the operators.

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

GitHub's "Cite this repository" button (from [`CITATION.cff`](CITATION.cff)) gives the
DistillIrrep entry in other formats.

## Contact

If you have any questions or problems with DistillIrrep, please contact me:
[zejian.zhuang@ific.uv.es](mailto:zejian.zhuang@ific.uv.es) or
[zejian.zhuang@uv.es](mailto:zejian.zhuang@uv.es).

<p><img src="docs/contact-card.svg" width="583" alt="Zejian Zhuang (庄泽坚), PhD student, Institut de Física Corpuscular (IFIC), CSIC – Universitat de València, C/ Catedrático José Beltrán, 2, 46980 Paterna (Valencia), Spain"></p>

## License

MIT, see `LICENSE` (copyright of OpTion and of DistillIrrep).
