(* ::Package:: *)

(* ========================================================================== *)
(*  Display: three views of an operator, for reading in a notebook.           *)
(*  Only views: the operator and its term table are not changed.              *)
(*  All of them are native Mathematica output (user's choice): Mathematica    *)
(*  does the typesetting; no own fonts, colours or frames.                    *)
(*                                                                            *)
(*  OperatorForm  - TraditionalForm of the sum                                *)
(*                  coefficient * letter_k^m(px, py, pz) * ...                *)
(*  OperatorTable - TableForm, one row per term, in the order of the term     *)
(*                  table (the order of the Julia export).                    *)
(*  OperatorPlot  - two hadrons: the momentum of hadron 1 as a ball in 3D,    *)
(*                  colour = phase, size = modulus of the coefficient.        *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

OperatorForm::usage = "OperatorForm[op] shows an operator as a formula " <>
  "(TraditionalForm of the sum of coefficient times hadron fields). The operator " <>
  "is not changed.";
OperatorTable::usage = "OperatorTable[op] shows the terms of an operator as a " <>
  "TableForm, in the order of the term table (the order of the Julia export).";
OperatorPlot::usage = "OperatorPlot[op] draws a two-hadron operator in momentum " <>
  "space: one panel per spin component of hadron 1, one ball per term at the " <>
  "momentum of hadron 1; colour = phase, size = modulus of the coefficient.";

DistillIrrep::plot = "OperatorPlot needs a two-hadron operator.";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  OperatorForm                                                              *)
(* -------------------------------------------------------------------------- *)

(* spin component as superscript: 1/2 -> "+1/2" (one line, not a stacked fraction) *)
componentLabel[c_String] := c;
componentLabel[m_] := If[m > 0, "+" <> ToString[m, InputForm], ToString[m, InputForm]];

(* the field symbol: letter_k, with the spin component as superscript *)
fieldHead[letter_, k_, 0] := Subscript[Style[letter, Italic], k];
fieldHead[letter_, k_, c_] := Subsuperscript[Style[letter, Italic], k, componentLabel[c]];

(* hadron k of a term: letter_k^c(px, py, pz) *)
fieldExpression[letter_, k_, {p_, c_}] := Apply[fieldHead[letter, k, c], p];

(* one-hadron key part {gamma, d1, ...}: gamma^c D_d1 D_d2 *)
oneHadronExpression[parts_List] := Module[{gamma},
  gamma = First[parts];
  Apply[Times, Prepend[
    Table[Subscript[Style["D", Italic], d], {d, Rest[parts]}],
    If[gamma[[2]] === 0, Style[gamma[[1]], Italic],
      Superscript[Style[gamma[[1]], Italic], gamma[[2]]]]]]
];

oneHadronQ[op_Operator] := MatchQ[First[Keys[OperatorTerms[op]]][[1]],
  {_Integer, _Integer, _Integer}];

(* the factors of one term, hadron 1 first; inert head "times" keeps the order *)
termFactors[op_Operator, key_] := Module[{letters},
  If[oneHadronQ[op], Return[{oneHadronExpression[key[[2]]]}, Module]];
  letters = First[op]["Hadrons"][[All, 1]];
  Table[fieldExpression[letters[[k]], k, key[[k]]], {k, Length[key]}]
];

(* terms ordered by the spin components (+1/2 before -1/2), else as in the table *)
termOrder[key_] := If[MatchQ[key[[1]], {_Integer, _Integer, _Integer}], {},
  Table[If[NumericQ[part[[2]]], -part[[2]], part[[2]]], {part, key}]];

(* the sum is built with the inert heads plus and times and then held, so that *)
(* Mathematica typesets it in our order (hadron 1 first, grouped by spin)      *)
OperatorForm[op_Operator] := Module[{terms, inert, plus, times},
  terms = SortBy[Normal[OperatorTerms[op]], Function[term, termOrder[term[[1]]]]];
  If[terms === {}, Return[0, Module]];
  inert = Apply[plus, Table[
    Apply[times, If[term[[2]] === 1, termFactors[op, term[[1]]],
      Prepend[termFactors[op, term[[1]]], term[[2]]]]],
    {term, terms}]];
  TraditionalForm[HoldForm[Evaluate[inert]] /. {plus -> Plus, times -> Times}]
];


(* -------------------------------------------------------------------------- *)
(*  OperatorTable                                                             *)
(* -------------------------------------------------------------------------- *)

(* column headings: #, coefficient, then m_k (spin > 0) and p_k for every hadron *)
tableHeadings[op_Operator] := Module[{hadrons, cells},
  hadrons = First[op]["Hadrons"];
  cells = {"#", "coefficient"};
  Do[
    If[hadrons[[k, 2]] =!= 0,
      AppendTo[cells, Subscript[Style["m", Italic], hadrons[[k, 1]]]]];
    AppendTo[cells, Subscript[Style[OverVector["p"], Italic], hadrons[[k, 1]]]],
    {k, Length[hadrons]}];
  cells
];

tableRow[op_Operator, j_, key_, c_] := Module[{hadrons, cells},
  hadrons = First[op]["Hadrons"];
  cells = {j, c};
  Do[
    If[hadrons[[k, 2]] =!= 0, AppendTo[cells, componentLabel[key[[k, 2]]]]];
    AppendTo[cells, "(" <> StringRiffle[Map[ToString, key[[k, 1]]], ", "] <> ")"],
    {k, Length[hadrons]}];
  cells
];

OperatorTable[op_Operator] := Module[{terms},
  If[OperatorTerms[op] === <||> || oneHadronQ[op], Return[OperatorForm[op], Module]];
  terms = Normal[OperatorTerms[op]];
  TraditionalForm[TableForm[
    Table[tableRow[op, j, terms[[j, 1]], terms[[j, 2]]], {j, Length[terms]}],
    TableHeadings -> {None, tableHeadings[op]}, TableAlignments -> Center]]
];


(* -------------------------------------------------------------------------- *)
(*  OperatorPlot                                                              *)
(* -------------------------------------------------------------------------- *)

(* colour from the phase in (-Pi, Pi] *)
phaseColor[c_] := ColorData["Rainbow"][(Arg[N[c]] + Pi)/(2 Pi)];

termBall[c_, p_, largest_] := {phaseColor[c], Sphere[p, 0.12 + 0.18 Abs[N[c]]/largest]};

(* component of hadron 1 of a term; groups sorted, +1/2 before -1/2 *)
firstComponent[term_] := term[[1, 1, 2]];
sortedGroups[terms_List] := SortBy[GatherBy[terms, firstComponent],
  Function[g, With[{c = firstComponent[First[g]]}, If[NumericQ[c], -c, c]]]];

momentumPanel[op_Operator, group_List, range_, largest_] := Module[{letter},
  letter = First[op]["Hadrons"][[1, 1]];
  Graphics3D[
    Table[termBall[term[[2]], term[[1, 1, 1]], largest], {term, group}],
    Axes -> True, AxesLabel -> {"x", "y", "z"}, Lighting -> "Neutral",
    PlotRange -> range {{-1, 1}, {-1, 1}, {-1, 1}}, ImageSize -> 300,
    PlotLabel -> TraditionalForm[fieldHead[letter, 1, firstComponent[First[group]]]]]
];

OperatorPlot[op_Operator] := Module[{terms, range, largest},
  If[OperatorTerms[op] === <||> || oneHadronQ[op] ||
      Length[First[op]["Hadrons"]] =!= 2,
    Message[DistillIrrep::plot]; Return[$Failed, Module]];
  terms = Normal[OperatorTerms[op]];
  range = Max[Flatten[Table[Abs[term[[1, 1, 1]]], {term, terms}]]] + 0.6;
  largest = Max[Table[Abs[N[term[[2]]]], {term, terms}]];
  Legended[
    Row[Table[momentumPanel[op, g, range, largest], {g, sortedGroups[terms]}], "  "],
    BarLegend[{"Rainbow", {-Pi, Pi}}, LegendLabel -> "arg c"]]
];


End[];
EndPackage[];
