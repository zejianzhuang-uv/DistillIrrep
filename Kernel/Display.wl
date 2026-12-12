(* ::Package:: *)

(* ========================================================================== *)
(*  Display: an operator as a formula, for reading in a notebook.             *)
(*  Only a view: the operator and its term table are not changed.             *)
(*  Native Mathematica output (user's choice): TraditionalForm of the sum     *)
(*  coefficient * letter_k^m(px, py, pz) * ...; no own fonts or colours.      *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

OperatorForm::usage = "OperatorForm[op] shows an operator as a formula " <>
  "(TraditionalForm of the sum of coefficient times hadron fields). The operator " <>
  "is not changed.";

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
  (* one term: no sum around it (Plus with one argument would show as "+(...)") *)
  inert = Apply[If[Length[terms] == 1, Identity, plus], Table[
    Apply[times, If[term[[2]] === 1, termFactors[op, term[[1]]],
      Prepend[termFactors[op, term[[1]]], term[[2]]]]],
    {term, terms}]];
  TraditionalForm[HoldForm[Evaluate[inert]] /. {plus -> Plus, times -> Times}]
];


End[];
EndPackage[];
