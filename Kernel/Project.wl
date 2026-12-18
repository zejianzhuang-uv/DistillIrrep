(* ::Package:: *)

(* ========================================================================== *)
(*  Project: the projection of a product of hadrons onto one row of an irrep. *)
(*                                                                            *)
(*  O = Sum_{g in G+} Gamma_rr(g) Prod_i Sum_m' H_i[s_i, m'](R_g p_i)         *)
(*                                   conj(D^{s_i}_{m' m_i}(g))                *)
(*    + eta_Gamma Sum_{g in G-} Gamma_rr(g, inv) Prod_i eta_i Sum_m'          *)
(*                                   H_i[s_i, m'](-R_g p_i) conj(D(g))        *)
(*                                                                            *)
(*  Same as OpTion's ProjectionOperatorN: the rotations and Wigner D of O^D   *)
(*  are used for every little group (elements 1-24 for single covers).        *)
(*  The result is normalised exactly as OpTion's OSimplify does, so that the  *)
(*  coefficients agree with OpTion term by term (see compatibleNormalize).    *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

ProjectOperator::usage = "ProjectOperator[ptot, irrep, row, moms, hadrons, spins] " <>
  "projects the product of hadrons with momenta moms and spin components spins onto " <>
  "row `row` of the irrep of the little group of ptot. hadrons: {name, J^P} pairs " <>
  "such as {\"N\", \"1/2+\"} or {\"pi\", \"0-\"}; the name is only a label. At " <>
  "ptot = {0,0,0} the irrep carries its parity, g = + and u = - (\"Hg\"). Gives an Operator, normalised as OpTion.";
HadronSpec::usage = "HadronSpec[{name, jp}] gives {name, s, eta} for a hadron such as " <>
  "{\"Lambda\", \"1/2+\"} or {\"pi\", \"0-\"}.";

DistillIrrep::cover = "Irrep `1` does not match the spins `2`: an odd number of " <>
  "half-integer spins needs a spinorial irrep (G1, G2, H, K, K1, K2), otherwise a " <>
  "single-valued one.";
DistillIrrep::ptot = "The momenta `1` do not add up to the total momentum `2`.";
DistillIrrep::length = "moms, hadrons and spins must have the same length.";
DistillIrrep::hadron = "Unknown hadron `1`. Use {name, J^P} with J^P one of " <>
  "\"0-\", \"0+\", \"1-\", \"1+\", \"1/2+\", \"1/2-\", \"3/2+\", \"3/2-\".";
DistillIrrep::spin = "Spin component `1` is not allowed for spin `2`.";
DistillIrrep::row = "Row `1` does not exist in the irrep `2` (dimension `3`).";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Hadrons                                                                   *)
(* -------------------------------------------------------------------------- *)

(* A hadron is {name, "J^P"}, e.g. {"Lambda", "1/2+"} or {"pi", "0-"}. The name is  *)
(* only a label for display and export; the projection uses J and P alone, so     *)
(* N pi and Lambda pi give the same operators.                                    *)
spinParityTable = <|"0-" -> {0, -1}, "0+" -> {0, 1}, "1-" -> {1, -1}, "1+" -> {1, 1},
  "1/2+" -> {1/2, 1}, "1/2-" -> {1/2, -1}, "3/2+" -> {3/2, 1}, "3/2-" -> {3/2, -1}|>;

(* OpTion's letter for each J^P, used only inside the projection: in compatibility  *)
(* mode OpTion's display symbols are rebuilt (Factor picks the overall sign by the *)
(* order of the symbols), so the internal fields carry OpTion's letters            *)
optionLetterTable = <|{0, -1} -> "P", {0, 1} -> "S", {1, -1} -> "V", {1, 1} -> "A",
  {1/2, 1} -> "N", {1/2, -1} -> "M", {3/2, 1} -> "D", {3/2, -1} -> "E"|>;

optionLetter[spec_List] := optionLetterTable[spec[[{2, 3}]]];

HadronSpec[{name_String, jp_String}] := If[KeyExistsQ[spinParityTable, jp],
  Join[{name}, spinParityTable[jp]],
  Message[DistillIrrep::hadron, {name, jp}]; $Failed];

HadronSpec[other_] := (Message[DistillIrrep::hadron, other]; $Failed);


(* -------------------------------------------------------------------------- *)
(*  Checking the input                                                        *)
(* -------------------------------------------------------------------------- *)

spinorialIrreps = {"G1", "G2", "H", "K", "K1", "K2"};

(* irrep name without the parity sign, and the parity (1 for little groups) *)
splitIrrep[group_String, irrep_String] := Module[{last},
  If[! MemberQ[{"Oh", "OhD"}, group], Return[{irrep, 1}]];
  last = StringTake[irrep, -1];
  If[! MemberQ[{"g", "u"}, last], Return[{irrep, None}]];
  {StringDrop[irrep, -1], If[last === "g", 1, -1]}
];

(* everything ProjectOperator needs, or $Failed (with a message) *)
projectionSetup[ptot_, irrep_, row_, moms_, hadrons_, spins_] :=
  projectionSetup[ptot, irrep, row, moms, hadrons, spins, True];

(* wignerDouble: use OpTion's MyDD (True, as ProjectionOperatorN) or MyD (False, as *)
(* the two-hadron functions of OpTion for single covers)                          *)
projectionSetup[ptot_, irrep_, row_, moms_, hadrons_, spins_, wignerDouble_] := Module[
  {specs, double, group, base, etaIrrep, dimension},
  If[! (Length[moms] === Length[hadrons] === Length[spins]),
    Message[DistillIrrep::length]; Return[$Failed]];
  If[Total[moms] =!= ptot, Message[DistillIrrep::ptot, moms, ptot]; Return[$Failed]];
  specs = Table[HadronSpec[h], {h, hadrons}];
  If[MemberQ[specs, $Failed], Return[$Failed]];
  Do[
    If[! MemberQ[Range[-specs[[k, 2]], specs[[k, 2]]], spins[[k]]],
      Message[DistillIrrep::spin, spins[[k]], specs[[k, 2]]]; Return[$Failed, Module]],
    {k, Length[specs]}];
  (* double cover when the spins add up to a half-integer (OpTion: sum of m) *)
  double = ! IntegerQ[Total[spins]];
  group = LittleGroup[ptot, double];
  If[group === $Failed, Return[$Failed]];
  {base, etaIrrep} = splitIrrep[group, irrep];
  If[etaIrrep === None || ! MemberQ[IrrepNames[group], base],
    Message[DistillIrrep::irrep, irrep, group]; Return[$Failed]];
  If[double =!= MemberQ[spinorialIrreps, base],
    Message[DistillIrrep::cover, irrep, spins]; Return[$Failed]];
  dimension = IrrepDimension[group, base];
  If[! IntegerQ[row] || row < 1 || row > dimension,
    Message[DistillIrrep::row, row, irrep, dimension]; Return[$Failed]];
  <|"Specs" -> specs, "Group" -> group, "Base" -> base, "EtaIrrep" -> etaIrrep,
    "Double" -> double, "WignerDouble" -> wignerDouble|>
];


(* -------------------------------------------------------------------------- *)
(*  The projection sum (unnormalised)                                         *)
(* -------------------------------------------------------------------------- *)
(* field[k, letter, s, m][p]: hadron k with spin component m (spherical) and   *)
(* momentum p. The order of the sums is OpTion's.                             *)

rawProjection[setup_Association, row_, moms_, spins_] := Module[
  {specs, group, base, elements, n, ope, singleMul, singleOpe, rotation, s},
  specs = setup["Specs"];
  group = setup["Group"];
  base = setup["Base"];
  elements = LittleGroupElements[group];
  n = Length[moms];
  ope = 0;
  (* rotations *)
  Do[
    rotation = RotationOf["OhD", i];
    singleMul = 1;
    Do[
      s = specs[[k, 2]];
      singleOpe = 0;
      Do[
        singleOpe += field[k, optionLetter[specs[[k]]], s, mp][rotation . moms[[k]]] *
          Conjugate[WignerDLattice[s, mp, spins[[k]], i, setup["WignerDouble"]]],
        {mp, -s, s}];
      singleMul = singleMul singleOpe,
      {k, n}];
    ope += IrrepMatrix[group, base, 0, i][[row, row]] singleMul,
    {i, elements["+"]}];
  (* rotations times parity *)
  Do[
    rotation = RotationOf["OhD", i];
    singleMul = 1;
    Do[
      s = specs[[k, 2]];
      singleOpe = 0;
      Do[
        singleOpe += specs[[k, 3]] field[k, optionLetter[specs[[k]]], s, mp][-rotation . moms[[k]]] *
          Conjugate[WignerDLattice[s, mp, spins[[k]], i, setup["WignerDouble"]]],
        {mp, -s, s}];
      singleMul = singleMul singleOpe,
      {k, n}];
    ope += setup["EtaIrrep"] IrrepMatrix[group, base, 1, i][[row, row]] singleMul,
    {i, elements["-"]}];
  ope
];

(* half-integer spins keep the spherical component m;                         *)
(* spherical -> Cartesian components for spin 1 (OpTion's waverulesvar):      *)
(* m = +1 -> (-x + i y)/Sqrt[2], m = -1 -> (x + i y)/Sqrt[2], m = 0 -> z      *)
toComponents[expr_] := expr /. {
  field[k_, letter_, 0, 0][p_] :> component[k, letter, 0][p],
  field[k_, letter_, s_ /; ! IntegerQ[s], m_][p_] :> component[k, letter, m][p],
  field[k_, letter_, 1, 1][p_] :>
    (-component[k, letter, "x"][p] + I component[k, letter, "y"][p])/Sqrt[2],
  field[k_, letter_, 1, -1][p_] :>
    (component[k, letter, "x"][p] + I component[k, letter, "y"][p])/Sqrt[2],
  field[k_, letter_, 1, 0][p_] :> component[k, letter, "z"][p]};

(* term table of an expression in component[...][p] (no normalisation) *)
componentTerms[expr_] := Module[{expanded, terms, rules},
  expanded = Expand[expr];
  terms = Which[expanded === 0, {}, Head[expanded] === Plus, Apply[List, expanded],
    True, {expanded}];
  rules = Table[
    Module[{factors, fields, coefficient},
      factors = If[Head[term] === Times, Apply[List, term], {term}];
      fields = Select[factors, Function[f, MatchQ[f, component[__][_]]]];
      coefficient = Apply[Times, Select[factors,
        Function[f, ! MatchQ[f, component[__][_]]]]];
      Table[{f[[1]], f[[0, 3]]}, {f, SortBy[fields, Function[f, f[[0, 1]]]]}] ->
        coefficient],
    {term, terms}];
  Merge[rules, Total]
];

(* unnormalised projection as a term table (used by the tests) *)
rawProjectionTerms[ptot_, irrep_, row_, moms_, hadrons_, spins_] := Module[{setup},
  setup = projectionSetup[ptot, irrep, row, moms, hadrons, spins];
  If[setup === $Failed, Return[$Failed]];
  Select[
    Map[Simplify, componentTerms[toComponents[rawProjection[setup, row, moms, spins]]]],
    Function[c, c =!= 0]]
];


(* -------------------------------------------------------------------------- *)
(*  Normalisation as OpTion (compatibility)                                   *)
(* -------------------------------------------------------------------------- *)
(* OpTion normalises with Factor on its display form. Factor's choice of the   *)
(* overall sign and constant depends on the canonical order of the symbols,    *)
(* so the very same display symbols are rebuilt here, normalised with the      *)
(* steps of OpTion's OSimplify, and read back. These symbols are internal.     *)

(* OpTion's hadron label: SubscriptBox[letter, k] as a string *)
optionLabel[letter_String, k_Integer] :=
  "\!\(\*SubscriptBox[\(" <> letter <> "\), \(" <> ToString[k] <> "\)]\)";

(* OpTion's momentum notation (Algebra.wl, symbols) *)
optionMomenta = {
  {0, 0, 0} -> 0,
  {1, 0, 0} -> Subscript["e", "x"], {-1, 0, 0} -> -Subscript["e", "x"],
  {0, 1, 0} -> Subscript["e", "y"], {0, -1, 0} -> -Subscript["e", "y"],
  {0, 0, 1} -> Subscript["e", "z"], {0, 0, -1} -> -Subscript["e", "z"],
  {0, 1, 1} -> Subscript["e", "y", "z"], {1, 0, 1} -> Subscript["e", "x", "z"],
  {1, 1, 0} -> Subscript["e", "x", "y"], {0, -1, 1} -> Subscript["e", -"y", "z"],
  {-1, 0, 1} -> Subscript["e", -"x", "z"], {-1, 1, 0} -> Subscript["e", -"x", "y"],
  {0, 1, -1} -> Subscript["e", "y", -"z"], {1, 0, -1} -> Subscript["e", "x", -"z"],
  {1, -1, 0} -> Subscript["e", "x", -"y"], {0, -1, -1} -> Subscript["e", -"y", -"z"],
  {-1, 0, -1} -> Subscript["e", -"x", -"z"], {-1, -1, 0} -> Subscript["e", -"x", -"y"],
  {1, 1, 1} -> Subscript["e", "x", "y", "z"],
  {-1, 1, 1} -> Subscript["e", -"x", "y", "z"],
  {1, -1, 1} -> Subscript["e", "x", -"y", "z"],
  {1, 1, -1} -> Subscript["e", "x", "y", -"z"],
  {-1, -1, 1} -> Subscript["e", -"x", -"y", "z"],
  {-1, 1, -1} -> Subscript["e", -"x", "y", -"z"],
  {1, -1, -1} -> Subscript["e", "x", -"y", -"z"],
  {-1, -1, -1} -> Subscript["e", -"x", -"y", -"z"],
  {0, 0, 2} -> Subscript["e", 2 "z"], {0, 2, 0} -> Subscript["e", 2 "y"],
  {2, 0, 0} -> Subscript["e", 2 "x"], {0, 0, -2} -> Subscript["e", -2 "z"],
  {0, -2, 0} -> Subscript["e", -2 "y"], {-2, 0, 0} -> Subscript["e", -2 "x"]};

optionMomentaBack = Reverse[DeleteCases[optionMomenta, Rule[{0, 0, 0}, _]], 2];

toOptionForm[expr_] := expr /. {
  component[k_, letter_, 0][p_] :> optionLabel[letter, k][p /. optionMomenta],
  component[k_, letter_, c_][p_] :>
    Subscript[optionLabel[letter, k], c][p /. optionMomenta]};

(* OpTion's ONormalize: divide a product by its numerical factors *)
dropConstants[expr_] := Module[{constants},
  If[Head[expr] =!= Times, Return[expr]];
  constants = Apply[Times, Cases[expr, _?NumericQ, 1]];
  If[Simplify[constants] =!= 0, expr / constants, 0]
];

(* OpTion's OSimplify, after the display symbols are in place *)
optionSimplify[expr_] := Module[{factored, reim, result},
  factored = dropConstants[Factor[expr]];
  reim = ComplexExpand[ReIm[factored]];
  result = Expand[reim[[1]]] + I Expand[reim[[2]]];
  Expand[dropConstants[Factor[result]]]
];

(* read the OpTion form back into a term table *)
optionMomentumBack[p_] := Which[
  MatchQ[p, {_Integer, _Integer, _Integer}], p,
  p === 0, {0, 0, 0},
  True, p /. optionMomentaBack];

optionHadronIndex[label_String] :=
  ToExpression[Last[StringCases[label, DigitCharacter ..]]];

optionFieldQ[f_] := MatchQ[f, _String[_] | Subscript[_String, _][_]];

optionFieldEntry[label_String[p_]] :=
  {optionHadronIndex[label], {optionMomentumBack[p], 0}};
optionFieldEntry[Subscript[label_String, c_][p_]] :=
  {optionHadronIndex[label], {optionMomentumBack[p], c}};

optionTerms[expr_] := Module[{expanded, terms, rules},
  expanded = Expand[expr];
  terms = Which[expanded === 0, {}, Head[expanded] === Plus, Apply[List, expanded],
    True, {expanded}];
  rules = Table[
    Module[{factors, fields, coefficient, entries},
      factors = If[Head[term] === Times, Apply[List, term], {term}];
      fields = Select[factors, optionFieldQ];
      coefficient = Apply[Times, Select[factors, Function[f, ! optionFieldQ[f]]]];
      entries = SortBy[Table[optionFieldEntry[f], {f, fields}], First];
      entries[[All, 2]] -> coefficient],
    {term, terms}];
  Merge[rules, Total]
];

compatibleNormalize[expr_] :=
  optionTerms[optionSimplify[toOptionForm[toComponents[expr]]]];


(* -------------------------------------------------------------------------- *)
(*  ProjectOperator                                                           *)
(* -------------------------------------------------------------------------- *)

ProjectOperator[ptot_List, irrep_String, row_, moms_List, hadrons_List, spins_List] :=
  Module[{setup, raw},
    setup = projectionSetup[ptot, irrep, row, moms, hadrons, spins];
    If[setup === $Failed, Return[$Failed]];
    raw = rawProjection[setup, row, moms, spins];
    Operator[<|
      "Hadrons" -> setup["Specs"],
      "Irrep" -> {ptot, irrep, row},
      "Terms" -> compatibleNormalize[raw]|>]
  ];


End[];
EndPackage[];
