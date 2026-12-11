(* ::Package:: *)

(* ========================================================================== *)
(*  Display: an operator as a formula, for reading in a notebook.             *)
(*  Only a picture: the operator and its term table are not changed.          *)
(*                                                                            *)
(*  Momenta as in OpTion: (1,0,0) -> e_x, (-1,1,0) -> e_{-x,y},               *)
(*  (2,0,0) -> e_{2x}, (0,0,0) -> 0.                                          *)
(*  Hadron k with component c: letter_k^c(p); spin 0 has no superscript.      *)
(*  One hadron: gamma^c D_d1 D_d2.                                            *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

OperatorForm::usage = "OperatorForm[op] displays an operator as a sum of hadron " <>
  "fields with OpTion's momentum notation. The operator is not changed.";

Begin["`Private`"];


(* (1,-1,0) -> Subscript["e", "x", "-y"]; (2,0,0) -> Subscript["e", "2x"] *)
momentumForm[p_List] := Module[{parts},
  If[p === {0, 0, 0}, Return[0]];
  parts = Table[
    Which[
      p[[a]] === 0, Nothing,
      p[[a]] === 1, {"x", "y", "z"}[[a]],
      p[[a]] === -1, "-" <> {"x", "y", "z"}[[a]],
      True, ToString[p[[a]]] <> {"x", "y", "z"}[[a]]],
    {a, 3}];
  Apply[Subscript, Prepend[parts, "e"]]
];

componentForm[0] := None;
componentForm[c_String] := c;
componentForm[m_] := If[m > 0, "+" <> ToString[m, InputForm], ToString[m, InputForm]];

(* one hadron field of a hadron term *)
fieldForm[letter_, k_, {p_, c_}] := Module[{label},
  label = If[componentForm[c] === None, Subscript[letter, k],
    Subsuperscript[letter, k, componentForm[c]]];
  label[momentumForm[p]]
];

(* one-hadron key part {gamma, d1, ...} *)
oneHadronForm[parts_List] := Module[{gamma, derivatives},
  gamma = First[parts];
  derivatives = Table[Subscript["D", d], {d, Rest[parts]}];
  Row[Prepend[derivatives,
    If[gamma[[2]] === 0, gamma[[1]], Superscript[gamma[[1]], gamma[[2]]]]], " "]
];

(* a one-hadron key {ptot, {gamma, d...}} starts with a momentum; a hadron key *)
(* starts with {momentum, component}                                         *)
termForm[op_Operator, key_] := Module[{letters},
  letters = First[op]["Hadrons"][[All, 1]];
  If[MatchQ[key[[1]], {_Integer, _Integer, _Integer}],
    oneHadronForm[key[[2]]],
    Row[Table[fieldForm[letters[[k]], k, key[[k]]], {k, Length[key]}], " "]]
];

OperatorForm[op_Operator] := Module[{terms, keys},
  terms = OperatorTerms[op];
  If[terms === <||>, Return[0]];
  keys = Keys[terms];
  Row[Table[
    Row[{If[n > 1, " + ", ""], "(", Lookup[terms, Key[keys[[n]]]], ") ",
      termForm[op, keys[[n]]]}],
    {n, Length[keys]}]]
];


End[];
EndPackage[];
