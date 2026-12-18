(* ::Package:: *)

(* ========================================================================== *)
(*  One-hadron operators with up to two derivatives (OpTion's                 *)
(*  ProjectionOperator1 and OneHadronOperatorAll).                            *)
(*                                                                            *)
(*  Term-table key: {ptot, {gamma, d1, ..., dND}}                             *)
(*    gamma = {"S", 0}, {"P", 0}, {"V", c} or {"A", c}, c = "x" | "y" | "z"   *)
(*    d1, d2 = derivative components "x" | "y" | "z", in operator order       *)
(*  Example (T1-, ND = 1):  {{0,0,0}, {{"A","z"}, "y"}} -> 1                  *)
(*                                                                            *)
(*  The derivatives do not commute, so a product of two derivatives is kept   *)
(*  as an ordered pair; no non-commutative algebra package is needed.         *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

ProjectOneHadron::usage = "ProjectOneHadron[ptot, irrep, row, J, M, JD, gamma, ND] " <>
  "projects the continuum operator |J, M> built from gamma (\"S\", \"P\", \"V\" or " <>
  "\"A\") and ND derivatives (coupled to JD for ND = 2) onto row of irrep.";
OneHadronOperators::usage = "OneHadronOperators[ptot, irrep, row, maxND] gives all " <>
  "linearly independent one-hadron operators with at most maxND derivatives " <>
  "(OpTion's OneHadronOperatorAll). Option \"Parallel\" -> True.";

DistillIrrep::nd = "At most two derivatives are implemented (ND = `1`).";
DistillIrrep::gamma = "Unknown gamma type `1`; use \"S\", \"P\", \"V\" or \"A\".";

Options[OneHadronOperators] = {"Parallel" -> True};

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Symbols                                                                   *)
(* -------------------------------------------------------------------------- *)
(* Factor chooses the overall sign by the canonical order of the symbols, so   *)
(* the symbols must carry OpTion's names: S, P, V, A and D.                    *)

oneSymbol = <|
  "S" -> Symbol["DistillIrrep`OneHadron`S"],
  "P" -> Symbol["DistillIrrep`OneHadron`P"],
  "V" -> Symbol["DistillIrrep`OneHadron`V"],
  "A" -> Symbol["DistillIrrep`OneHadron`A"]|>;
(* The derivative is a private symbol named D. In OpTion, NCAlgebra gives D  *)
(* an UpValue (CommutativeQ[D] = False), and an UpValue on D changes which   *)
(* of two equally simple forms Simplify returns, hence the overall sign of   *)
(* some operators. The same kind of UpValue is set here; any name works.     *)
derivative = Symbol["DistillIrrep`OneHadron`D"];
DistillIrrep`OneHadron`nonCommutativeQ[derivative] ^= True;

(* spherical component m -> Cartesian, OpTion's waverulesOne:                  *)
(*   X_1 -> -(i/Sqrt2)(X_x - i X_y),  X_-1 -> (i/Sqrt2)(X_x + i X_y),  X_0 -> i X_z *)
cartesianOne = <|
  1 -> {{"x", -I/Sqrt[2]}, {"y", -1/Sqrt[2]}},
  -1 -> {{"x", I/Sqrt[2]}, {"y", -1/Sqrt[2]}},
  0 -> {{"z", I}}|>;

(* product of two derivatives in OpTion's form: D_a ** D_b, or D_a^2 *)
twoDerivatives[a_, b_] := If[a === b, Subscript[derivative, a]^2,
  NonCommutativeMultiply[Subscript[derivative, a], Subscript[derivative, b]]];


(* -------------------------------------------------------------------------- *)
(*  Continuum operator O^{J M} (OpTion's OJM)                                 *)
(* -------------------------------------------------------------------------- *)

clebsch[{j1_, m1_}, {j2_, m2_}, {j_, m_}] :=
  If[m1 + m2 === m && Abs[j1 - j2] <= j <= j1 + j2,
    ClebschGordan[{j1, m1}, {j2, m2}, {j, m}], 0];

continuumOperator[J_, M_, JD_, gamma_String, nd_Integer] := Module[{ope, m2, m3, x},
  ope = 0;
  x = oneSymbol[gamma];
  If[gamma === "V" || gamma === "A",
    If[nd === 0 && J === 1, ope = Subscript[x, M]];
    If[nd === 1,
      Do[
        m2 = M - m1;
        If[-1 <= m2 <= 1,
          ope += clebsch[{1, m1}, {1, m2}, {J, M}] *
            Subscript[x, m1] Subscript[derivative, m2]],
        {m1, -1, 1}]];
    If[nd === 2,
      Do[
        m3 = M - mD;
        m2 = mD - m1;
        If[-1 <= m2 <= 1 && -1 <= m3 <= 1,
          ope += clebsch[{1, m3}, {JD, mD}, {J, M}] clebsch[{1, m1}, {1, m2}, {JD, mD}] *
            Subscript[x, m3] twoDerivatives[m1, m2]],
        {mD, -JD, JD}, {m1, -1, 1}]]];
  If[gamma === "S" || gamma === "P",
    If[nd === 0 && J === 0, ope = x];
    If[nd === 1 && J === 1, ope = x Subscript[derivative, M]];
    If[nd === 2,
      Do[
        m2 = M - m1;
        If[-1 <= m2 <= 1,
          ope += clebsch[{1, m1}, {1, m2}, {J, M}] x twoDerivatives[m1, m2]],
        {m1, -1, 1}]]];
  ope
];


(* -------------------------------------------------------------------------- *)
(*  Projection (OpTion's ProjectionOperator1)                                 *)
(* -------------------------------------------------------------------------- *)

(* group, irrep without parity, and the parity sign of the irrep; $Failed with *)
(* a message for an unknown irrep (also a spinorial one: one-hadron operators *)
(* here are bosonic, single cover) or a row outside the irrep                 *)
oneHadronGroup[ptot_, irrep_String, row_] := Module[
  {group, last, base, parity, dimension},
  group = LittleGroup[ptot, False];
  If[group === $Failed, Return[$Failed]];
  If[group === "Oh",
    last = StringTake[irrep, -1];
    If[! MemberQ[{"g", "u"}, last],
      Message[DistillIrrep::irrep, irrep, group]; Return[$Failed]];
    base = StringDrop[irrep, -1];
    parity = If[last === "g", 1, -1],
    base = irrep;
    parity = 1];
  If[! MemberQ[IrrepNames[group], base],
    Message[DistillIrrep::irrep, irrep, group]; Return[$Failed]];
  dimension = IrrepDimension[group, base];
  If[row < 1 || row > dimension,
    Message[DistillIrrep::row, row, irrep, dimension]; Return[$Failed]];
  {group, base, parity}
];

rawOneHadron[ptot_, irrep_, row_, J_, M_, JD_, gamma_, nd_] := Module[
  {groupData, group, base, parity, elements, intrinsic, sumM, ope},
  groupData = oneHadronGroup[ptot, irrep, row];
  If[groupData === $Failed, Return[$Failed]];
  {group, base, parity} = groupData;
  elements = LittleGroupElements[group];
  (* parity of the operator: +1 for S, A; -1 for P, V; times (-1)^ND *)
  intrinsic = If[gamma === "S" || gamma === "A", 1, -1] (-1)^nd;
  sumM[i_] := Sum[continuumOperator[J, mp, JD, gamma, nd] *
    Conjugate[WignerDLattice[J, mp, M, i, True]], {mp, -J, J}];
  ope = 0;
  Do[ope += IrrepMatrix[group, base, 0, i][[row, row]] sumM[i], {i, elements["+"]}];
  Do[ope += parity IrrepMatrix[group, base, 1, i][[row, row]] intrinsic sumM[i],
    {i, elements["-"]}];
  ope
];


(* -------------------------------------------------------------------------- *)
(*  Normalisation as OpTion (OSimplify, then NCDSimplify)                     *)
(* -------------------------------------------------------------------------- *)

(* OpTion's ONormalize: divide a product by its numeric factors *)
dropNumbers[ex_] := Module[{constants},
  If[Head[ex] =!= Times, Return[ex]];
  constants = Cases[ex, _?NumericQ, 1];
  If[Simplify[Apply[Times, constants]] =!= 0, ex / Apply[Times, constants], 0]
];

(* spherical components -> Cartesian, expanding products of two derivatives  *)
(* in their order (what NCSimplifyRational does for these polynomials)       *)
toCartesianOne[ex_] := Module[{pairs, out},
  (* mark the ordered derivative pairs, then the single derivatives *)
  out = ex /. {Power[Subscript[derivative, a_Integer], 2] :> pair[a, a],
    NonCommutativeMultiply[Subscript[derivative, a_Integer],
      Subscript[derivative, b_Integer]] :> pair[a, b]};
  out = out /. {
    pair[a_, b_] :> Sum[ca[[2]] cb[[2]] twoDerivatives[ca[[1]], cb[[1]]],
      {ca, cartesianOne[a]}, {cb, cartesianOne[b]}],
    Subscript[derivative, a_Integer] :>
      Sum[c[[2]] Subscript[derivative, c[[1]]], {c, cartesianOne[a]}],
    Subscript[x : Apply[Alternatives, Values[oneSymbol]], m_Integer] :>
      Sum[c[[2]] Subscript[x, c[[1]]], {c, cartesianOne[m]}]};
  Expand[out]
];

(* symbols -> OpTion's final strings (varToStringOne) *)
toOptionStrings[ex_] := ex /. Append[Table[oneSymbol[k] -> k, {k, Keys[oneSymbol]}],
  derivative -> System`D];

normalizeOneHadron[ope_] := Module[{f, reim},
  (* OSimplify *)
  f = dropNumbers[Factor[ope]];
  reim = ComplexExpand[ReIm[f]];
  f = Expand[reim[[1]]] + I Expand[reim[[2]]];
  f = Expand[dropNumbers[Factor[f]]];
  (* NCDSimplify *)
  f = Simplify[toCartesianOne[f]];
  f = Factor[dropNumbers[f]];
  toOptionStrings[f]
];


(* -------------------------------------------------------------------------- *)
(*  OpTion form -> term table                                                 *)
(* -------------------------------------------------------------------------- *)

(* one factor -> {"gamma", value} or {"d", list of components} *)
oneFactor[s : ("S" | "P")] := {"gamma", {s, 0}};
oneFactor[Subscript[s : ("V" | "A"), c_String]] := {"gamma", {s, c}};
oneFactor[Subscript[System`D, c_String]] := {"d", {c}};
oneFactor[Power[Subscript[System`D, c_String], 2]] := {"d", {c, c}};
oneFactor[NonCommutativeMultiply[Subscript[System`D, a_String],
  Subscript[System`D, b_String]]] := {"d", {a, b}};
oneFactor[x_] := {"number", x};

(* a monomial -> {key part, coefficient} *)
oneMonomial[term_] := Module[{factors, parts, gamma, ds, number},
  factors = If[Head[term] === Times, Apply[List, term], {term}];
  parts = Table[oneFactor[f], {f, factors}];
  gamma = Cases[parts, {"gamma", g_} :> g];
  ds = Flatten[Cases[parts, {"d", d_} :> d]];
  number = Apply[Times, Cases[parts, {"number", c_} :> c]];
  {Prepend[ds, First[gamma]], number}
];

optionOneTerms[expression_, ptot_] := Module[{expanded, terms, table},
  expanded = Expand[expression];
  If[expanded === 0, Return[<||>]];
  terms = If[Head[expanded] === Plus, Apply[List, expanded], {expanded}];
  table = <||>;
  Do[
    With[{monomial = oneMonomial[t]},
      table[{ptot, monomial[[1]]}] = Lookup[table, Key[{ptot, monomial[[1]]}], 0] +
        monomial[[2]]],
    {t, terms}];
  table
];


(* -------------------------------------------------------------------------- *)
(*  Public functions                                                          *)
(* -------------------------------------------------------------------------- *)

oneHadronTerms[ptot_, irrep_, row_, J_, M_, JD_, gamma_, nd_] := Module[{raw},
  raw = rawOneHadron[ptot, irrep, row, J, M, JD, gamma, nd];
  If[raw === $Failed, Return[$Failed]];
  optionOneTerms[normalizeOneHadron[raw], ptot]
];

ProjectOneHadron[ptot_List, irrep_String, row_Integer, J_Integer, M_Integer,
  JD_Integer, gamma_String, nd_Integer] := Module[{terms},
  If[nd > 2, Message[DistillIrrep::nd, nd]; Return[$Failed]];
  If[! KeyExistsQ[oneSymbol, gamma],
    Message[DistillIrrep::gamma, gamma]; Return[$Failed]];
  If[oneHadronGroup[ptot, irrep, row] === $Failed, Return[$Failed]];
  terms = oneHadronTerms[ptot, irrep, row, J, M, JD, gamma, nd];
  If[terms === $Failed, Return[$Failed]];
  Operator[<|"Hadrons" -> {{gamma, J, nd}}, "Irrep" -> {ptot, irrep, row},
    "Terms" -> terms|>]
];

(* seeds in OpTion's loop order: ND, gamma, J, JD, M *)
oneHadronSeeds[maxND_] := Module[{seeds, jGamma},
  seeds = {};
  Do[
    jGamma = If[gamma === "S" || gamma === "P", 0, 1];
    Do[AppendTo[seeds, {nd, gamma, J, JD, M}],
      {J, 0, jGamma + nd}, {JD, 0, If[nd >= 2, 2, 0]}, {M, -J, J}],
    {nd, 0, maxND}, {gamma, {"S", "P", "V", "A"}}];
  seeds
];

OneHadronOperators[ptot_List, irrep_String, row_Integer, maxND_Integer,
  opts : OptionsPattern[]] := Module[{seeds, project, candidates, kept},
  If[maxND > 2, Message[DistillIrrep::nd, maxND]; Return[$Failed]];
  If[oneHadronGroup[ptot, irrep, row] === $Failed, Return[$Failed]];
  seeds = oneHadronSeeds[maxND];
  project = With[{p = ptot, ir = irrep, r = row},
    Function[seed, oneHadronTerms[p, ir, r, seed[[3]], seed[[5]], seed[[4]], seed[[2]],
      seed[[1]]]]];
  candidates = If[TrueQ[OptionValue["Parallel"]],
    prepareSubkernels[];
    ParallelMap[project, seeds, Method -> "FinestGrained"],
    Map[project, seeds]];
  (* first come, first served, in seed order *)
  kept = {};
  Do[
    If[LinearlyIndependentQ[Table[k[[2]], {k, kept}], candidates[[n]]],
      AppendTo[kept, {seeds[[n]], candidates[[n]]}]],
    {n, Length[seeds]}];
  Table[
    Operator[<|"Hadrons" -> {{k[[1, 2]], k[[1, 3]], k[[1, 1]]}},
      "Irrep" -> {ptot, irrep, row}, "Terms" -> k[[2]]|>],
    {k, kept}]
];


End[];
EndPackage[];
