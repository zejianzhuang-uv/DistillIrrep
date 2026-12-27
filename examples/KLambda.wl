(* ::Package:: *)

(* ========================================================================== *)
(*  K Lambda at rest                                                          *)
(*                                                                            *)
(*  Only J^P matters: as many operators as pi N, with other names.            *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/KLambda.wl                        *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

lambdaK = {{"Lambda", "1/2+"}, {"K", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. G1u: S wave;  G1g, Hg: P waves;  |p|^2 <= 4                            *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, lambdaK];
  Print["K Lambda, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "G1u", 5},
    {{0, 0, 0}, "G1g", 4},
    {{0, 0, 0}, "Hg", 5}}}];

(* -------------------------------------------------------------------------- *)
(*  2. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsG1u = AllOperators[{0, 0, 0}, "G1u", 1, 4, lambdaK];
Print[JuliaString[Take[opsG1u, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["Lambda_K_G1u_000.jl", opsG1u]; *)

(* stop the parallel subkernels *)
CloseKernels[];
