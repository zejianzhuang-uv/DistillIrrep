(* ::Package:: *)

(* ========================================================================== *)
(*  Search: all independent operators of a channel.                           *)
(*                                                                            *)
(*  Compatibility mode (default) reproduces OpTion's TwoHadronOperatorAll     *)
(*  (two hadrons) and NHadronOperatorAll (three or more): the same seeds in   *)
(*  the same order, kept first come first served if they are non-zero and     *)
(*  linearly independent of the operators kept before.                        *)
(*  The projections of all seeds are independent and run in parallel; the   *)
(*  filtering runs afterwards, serially, in the fixed order, so the result    *)
(*  does not depend on "Parallel".                                            *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

AllOperators::usage = "AllOperators[ptot, irrep, row, maxmom, hadrons] gives " <>
  "all " <>
  "linearly independent operators of the hadrons in row `row` of the irrep, with " <>
  "single-hadron momenta |p|^2 <= maxmom (OpTion's MaxMom m is maxmom = m^2). " <>
  "Options: \"Mode\" -> \"Compatible\" " <>
  "(OpTion's seeds and order) or \"Fast\"; \"Parallel\" -> True | False.";
LinearlyIndependentQ::usage = "LinearlyIndependentQ[ops, op] gives True if op " <>
  "(operator or term table) is non-zero and not a linear combination of ops " <>
  "(exact rank).";

DistillIrrep::mode = "Unknown mode `1`. Use \"Compatible\" or \"Fast\".";

Options[AllOperators] = {"Mode" -> "Compatible", "Parallel" -> True};

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Seeds in OpTion's order                                                   *)
(* -------------------------------------------------------------------------- *)

(* momenta with |p|^2 <= n2, sorted by |p| (ties: canonical order). OpTion's  *)
(* GenerateMomVectors[m] (|p| <= m) is momentaUpTo[m^2], in the same order.  *)
momentaUpTo[n2_Integer] := Module[{n},
  n = Floor[Sqrt[n2]];
  SortBy[
    Select[Tuples[Range[-n, n], 3], Function[p, p . p <= n2]],
    Function[p, Norm[p]]]
];

(* TwoHadronOperatorAll: momentum of hadron 1, sorted by |p1|^2 + |p2|^2 *)
twoHadronMomenta[ptot_, maxmom_] := SortBy[
  Select[momentaUpTo[maxmom], Function[p, (ptot - p) . (ptot - p) <= maxmom]],
  Function[p, Norm[p]^2 + Norm[ptot - p]^2]];

(* GenerateMomVectorsM: tuples adding up to ptot, sorted by distance from ptot/n *)
nHadronMomenta[ptot_, maxmom_, n_Integer] := SortBy[
  Select[Tuples[momentaUpTo[maxmom], n], Function[tuple, Total[tuple] === ptot]],
  Function[tuple, Total[Table[Norm[p - ptot/n]^2, {p, tuple}]]]];

(* list of {moms, spins}; momenta outside, spin components inside *)
seedList[ptot_, maxmom_, specs_List] := Module[{n, spinRanges},
  n = Length[specs];
  spinRanges = Table[Range[-spec[[2]], spec[[2]]], {spec, specs}];
  If[n === 2,
    Flatten[Table[
      {{p, ptot - p}, {m1, m2}},
      {p, twoHadronMomenta[ptot, maxmom]}, {m1, spinRanges[[1]]},
      {m2, spinRanges[[2]]}], 2],
    Flatten[Table[
      {tuple, spins},
      {tuple, nHadronMomenta[ptot, maxmom, n]}, {spins, Tuples[spinRanges]}], 1]]
];


(* -------------------------------------------------------------------------- *)
(*  Linear independence                                                       *)
(* -------------------------------------------------------------------------- *)

LinearlyIndependentQ[ops_List, op_] := Module[{tables, new, keys, matrix, vector},
  tables = Table[dropZeros[termsOf[x]], {x, ops}];
  new = dropZeros[termsOf[op]];
  If[Length[new] === 0, Return[False]];
  If[tables === {}, Return[True]];
  keys = Union[Flatten[Table[Keys[t], {t, Append[tables, new]}], 1]];
  matrix = Table[Lookup[t, Key[key], 0], {t, tables}, {key, keys}];
  vector = Table[Lookup[new, Key[key], 0], {key, keys}];
  MatrixRank[Append[matrix, vector], ZeroTest -> Function[x, PossibleZeroQ[x]]] >
    MatrixRank[matrix, ZeroTest -> Function[x, PossibleZeroQ[x]]]
];


(* -------------------------------------------------------------------------- *)
(*  Parallel evaluation                                                       *)
(* -------------------------------------------------------------------------- *)

(* load the package in every subkernel that does not have it yet *)
prepareSubkernels[] := Module[{},
  If[$KernelCount === 0, LaunchKernels[]];
  (* the file name must be inserted before the expression is sent *)
  With[{file = $DistillIrrepFile},
    ParallelEvaluate[
      If[Length[DownValues[DistillIrrep`ProjectOperator]] === 0,
        Get[file, CharacterEncoding -> "UTF8"]]]];
];

(* term table of one seed *)
seedTerms[ptot_, irrep_, row_, hadrons_, seed_, wignerDouble_] := Module[{setup},
  setup = projectionSetup[ptot, irrep, row, seed[[1]], hadrons, seed[[2]], wignerDouble];
  compatibleNormalize[rawProjection[setup, row, seed[[1]], seed[[2]]]]
];


(* -------------------------------------------------------------------------- *)
(*  AllOperators                                                              *)
(* -------------------------------------------------------------------------- *)

AllOperators[ptot_List, irrep_String, row_, maxmom_Integer, hadrons_List,
  opts : OptionsPattern[]] := Module[
  {mode, specs, seeds, check, wignerDouble, project, candidates, kept},
  mode = OptionValue["Mode"];
  If[! MemberQ[{"Compatible", "Fast"}, mode], Message[DistillIrrep::mode, mode];
    Return[$Failed]];
  specs = Table[HadronSpec[h], {h, hadrons}];
  If[MemberQ[specs, $Failed], Return[$Failed]];
  If[mode === "Fast",
    Return[fastAllOperators[ptot, irrep, row, maxmom, hadrons, OptionValue["Parallel"]]]];
  seeds = seedList[ptot, maxmom, specs];
  If[seeds === {}, Return[{}]];
  (* check the irrep, cover and row once, on the first seed *)
  check = projectionSetup[ptot, irrep, row, seeds[[1, 1]], hadrons, seeds[[1, 2]]];
  If[check === $Failed, Return[$Failed]];
  (* OpTion's two-hadron functions use MyD for single covers, MyDD otherwise *)
  wignerDouble = Length[hadrons] =!= 2 || check["Double"];
  (* insert the values: subkernels do not know the local variables of this Module *)
  project = With[{p = ptot, ir = irrep, r = row, h = hadrons, w = wignerDouble},
    Function[seed, seedTerms[p, ir, r, h, seed, w]]];
  candidates = If[TrueQ[OptionValue["Parallel"]],
    prepareSubkernels[];
    ParallelMap[project, seeds, Method -> "FinestGrained"],
    Map[project, seeds]];
  (* first come, first served *)
  kept = {};
  Do[
    If[LinearlyIndependentQ[kept, terms], AppendTo[kept, terms]],
    {terms, candidates}];
  Table[
    Operator[<|"Hadrons" -> check["Specs"], "Irrep" -> {ptot, irrep, row},
      "Terms" -> terms|>],
    {terms, kept}]
];


End[];
EndPackage[];
