(* ::Package:: *)

(* ========================================================================== *)
(*  PartialWaves: which two-hadron partial waves (J, l, S) occur in which     *)
(*  irrep of the little group of the total momentum, and how often.           *)
(*  Method: characters on the double cover, then character orthogonality.     *)
(*  A wave (J, l, S) has character chi_J(R_i) on the elements that act as     *)
(*  R_i, and eta1 eta2 (-1)^l chi_J(R_i) on those that act as -R_i.           *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

PartialWaves::usage = "PartialWaves[ptot, {h1, h2}, lmax] gives the partial waves " <>
  "of two hadrons in the irreps of the little group of ptot, for l <= lmax. " <>
  "Hadrons as in AllOperators (\"P\", \"N\", \"D\", ... or {s, parity}). " <>
  "Result: <|irrep -> <|\"Dimension\" -> d, \"Waves\" -> <|{J, l, S} -> n, ...|>|>, " <>
  "...|>, only irreps that contain a wave. n is the number of times (J, l, S) " <>
  "occurs in the irrep. Irrep names as in AllOperators (at rest with parity, " <>
  "e.g. \"H+\"). Symmetry of identical hadrons is not imposed. " <>
  "Box-matrix papers (Morningstar et al. 2017) label blocks by irreps that " <>
  "ignore the intrinsic parities; for eta1 eta2 = -1 these differ: at rest + <-> -, " <>
  "in C4v and C2v A1 <-> A2 and B1 <-> B2, in C3v A1 <-> A2 and K1 <-> K2.";

DistillIrrep::lmax = "lmax must be a non-negative integer.";
DistillIrrep::twohadrons = "PartialWaves needs exactly two hadrons.";

Begin["`Private`"];


(* trace of the spin-J matrix of element i of O^D *)
spinCharacter[j_, i_] := Sum[WignerDLattice[j, m, m, i, True], {m, -j, j}];

(* all waves {J, l, S} for spins s1, s2 and l <= lmax *)
twoHadronWaves[s1_, s2_, lmax_] := Flatten[
  Table[
    Table[{j, l, s}, {j, Abs[l - s], l + s}],
    {s, Abs[s1 - s2], s1 + s2}, {l, 0, lmax}],
  2];

(* irreps with their characters: list of {name, dimension, chiPlus, chiMinus},     *)
(* where chiPlus[[k]] belongs to element plus[[k]] and chiMinus[[k]] to minus[[k]] *)
irrepCharacters[group_, plus_, minus_] := Module[{trace},
  trace = Function[{irrep, inv, i}, Tr[IrrepMatrix[group, irrep, inv, i]]];
  If[group === "OhD",
    (* at rest: the irrep without parity, times the parity on the "-" elements *)
    Flatten[
      Table[
        {base <> If[p === 1, "+", "-"], IrrepDimension[group, base],
          Map[Function[i, trace[base, 0, i]], plus],
          Map[Function[i, p trace[base, 0, i]], minus]},
        {base, IrrepNames[group]}, {p, {1, -1}}],
      1],
    Table[
      {irrep, IrrepDimension[group, irrep],
        Map[Function[i, trace[irrep, 0, i]], plus],
        Map[Function[i, trace[irrep, 1, i]], minus]},
      {irrep, IrrepNames[group]}]]
];


PartialWaves[ptot : {_Integer, _Integer, _Integer}, hadrons_List, lmax_] :=
  Module[{specs, group, elements, plus, minus, order, eta, waves, irreps,
      waveChars, result},
    If[! (IntegerQ[lmax] && lmax >= 0), Message[DistillIrrep::lmax]; Return[$Failed]];
    If[Length[hadrons] =!= 2, Message[DistillIrrep::twohadrons]; Return[$Failed]];
    specs = Map[HadronSpec, hadrons];                       (* {letter, s, eta} *)
    If[MemberQ[specs, $Failed], Return[$Failed]];
    group = LittleGroup[ptot, True];
    If[group === $Failed, Return[$Failed]];
    elements = LittleGroupElements[group];
    plus = elements["+"];
    minus = elements["-"];
    order = Length[plus] + Length[minus];
    eta = specs[[1, 3]] specs[[2, 3]];                      (* product of parities *)
    waves = twoHadronWaves[specs[[1, 2]], specs[[2, 2]], lmax];

    (* characters of every wave on the "+" and on the "-" elements *)
    waveChars = Association[Map[
      Function[w, w -> {
        Map[Function[i, spinCharacter[w[[1]], i]], plus],
        Map[Function[i, eta (-1)^w[[2]] spinCharacter[w[[1]], i]], minus]}],
      waves]];

    irreps = irrepCharacters[group, plus, minus];
    result = Association[Map[
      Function[irrep, Module[{name, dim, chiPlus, chiMinus, counts},
        {name, dim, chiPlus, chiMinus} = irrep;
        counts = Association[Map[
          Function[w, w -> Round[Chop[N[
            (Conjugate[chiPlus] . waveChars[w][[1]] +
              Conjugate[chiMinus] . waveChars[w][[2]]) / order]]]],
          waves]];
        counts = Select[counts, Function[n, n > 0]];
        name -> <|"Dimension" -> dim, "Waves" -> counts|>]],
      irreps]];
    Select[result, Function[entry, Length[entry["Waves"]] > 0]]
  ];


End[];
EndPackage[];
