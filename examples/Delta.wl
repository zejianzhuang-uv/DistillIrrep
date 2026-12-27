(* ::Package:: *)

(* ========================================================================== *)
(*  One Delta baryon (3/2+)                                                   *)
(*                                                                            *)
(*  Which irreps contain a single Delta, at rest and in a moving frame.       *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/Delta.wl                          *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

delta = {{"Delta", "3/2+"}};

(* -------------------------------------------------------------------------- *)
(*  1. At rest only Hg; at P = (0,0,1) G1 (m = +-1/2) and G2 (m = +-3/2)      *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 1, delta];
  Print["Delta, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Do[Echo[OperatorForm[op]], {op, ops}],
  {case, {
    {{0, 0, 0}, "Hg", 1}, {{0, 0, 0}, "Hu", 0}, {{0, 0, 0}, "G1g", 0},
    {{0, 0, 0}, "G2g", 0}, {{0, 0, 1}, "G1", 1}, {{0, 0, 1}, "G2", 1}}}];

(* stop the parallel subkernels *)
CloseKernels[];
