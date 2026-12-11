(* ::Package:: *)

(* ========================================================================== *)
(*  Operator: the data structure of DistillIrrep.                             *)
(*                                                                            *)
(*  Operator[<|"Hadrons" -> {{letter, s, eta}, ...},                          *)
(*            "Irrep"   -> {ptot, irrep, row},                                *)
(*            "Terms"   -> term table|>]                                      *)
(*                                                                            *)
(*  Term table: Association key -> exact coefficient. A key has one entry     *)
(*  {momentum, component} per hadron, in hadron order. The component is 0     *)
(*  for spin 0, the number m for spin 1/2, "x", "y" or "z" for spin 1.        *)
(*  Example (N pi, H+):  {{{-1,0,0}, 1/2}, {{1,0,0}, 0}} -> 1                 *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

Operator::usage = "Operator[<|\"Hadrons\" -> ..., \"Irrep\" -> ..., " <>
  "\"Terms\" -> ...|>] " <>
  "is an operator: its term table and what it was built from.";
OperatorTerms::usage = "OperatorTerms[op] gives the term table of an operator.";
OperatorPlus::usage = "OperatorPlus[op1, op2] adds two operators of the same hadrons.";
OperatorScale::usage = "OperatorScale[op, c] multiplies every coefficient by c.";
SameOperatorQ::usage = "SameOperatorQ[op, termTable] gives True if the operator " <>
  "has the same terms with the same coefficients (exactly, after Simplify of the " <>
  "differences). " <>
  "Both arguments may be operators or term tables.";

Begin["`Private`"];


termsOf[Operator[data_Association]] := data["Terms"];
termsOf[table_Association] := table;

OperatorTerms[op_Operator] := termsOf[op];

(* drop the terms whose coefficient simplifies to zero *)
dropZeros[table_Association] := Select[table, Function[c, ! PossibleZeroQ[c]]];

OperatorPlus[op1_Operator, op2_Operator] := Module[{data},
  data = First[op1];
  data["Terms"] = dropZeros[Merge[{termsOf[op1], termsOf[op2]}, Total]];
  Operator[data]
];

OperatorScale[op_Operator, c_] := Module[{data},
  data = First[op];
  data["Terms"] = dropZeros[Map[Function[x, c x], termsOf[op]]];
  Operator[data]
];

SameOperatorQ[a : (_Operator | _Association), b : (_Operator | _Association)] := Module[
  {ta, tb},
  ta = dropZeros[termsOf[a]];
  tb = dropZeros[termsOf[b]];
  Sort[Keys[ta]] === Sort[Keys[tb]] &&
    AllTrue[Keys[ta], Function[key, PossibleZeroQ[Simplify[ta[key] - tb[key]]]]]
];
SameOperatorQ[_, _] := False;


End[];
EndPackage[];
