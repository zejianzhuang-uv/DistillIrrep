(* ::Package:: *)

(* ========================================================================== *)
(*  pi pi pi at rest                                                          *)
(*                                                                            *)
(*  The number of operators is that of OpTion (baseline/).                    *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/pipipi.wl                         *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

piPiPi = {{"pi", "0-"}, {"pi", "0-"}, {"pi", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. A1u (three pions in S wave, J^P = 0-), |p|^2 <= 1                      *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 1, piPiPi];
  Print["pi pi pi, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "A1u", 4}}}];

(* -------------------------------------------------------------------------- *)
(*  2. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsA1u = AllOperators[{0, 0, 0}, "A1u", 1, 1, piPiPi];
Print[JuliaString[Take[opsA1u, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["pi1_pi2_pi3_A1u_000.jl", opsA1u]; *)

(* stop the parallel subkernels *)
CloseKernels[];
