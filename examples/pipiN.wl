(* ::Package:: *)

(* ========================================================================== *)
(*  pi pi N: at rest and in a moving frame                                    *)
(*                                                                            *)
(*  The numbers of operators are those of OpTion (baseline/).                 *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/pipiN.wl                          *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

nPiPi = {{"N", "1/2+"}, {"pi", "0-"}, {"pi", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. G1g at rest (Roper channel) and G1 at P = (0,0,1), |p|^2 <= 1          *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 1, nPiPi];
  Print["pi pi N, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "G1g", 4},
    {{0, 0, 1}, "G1", 12}}}];

(* -------------------------------------------------------------------------- *)
(*  2. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsG1g = AllOperators[{0, 0, 0}, "G1g", 1, 1, nPiPi];
Print[JuliaString[Take[opsG1g, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["N1_pi2_pi3_G1g_000.jl", opsG1g]; *)

(* stop the parallel subkernels *)
CloseKernels[];
