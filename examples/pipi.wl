(* ::Package:: *)

(* ========================================================================== *)
(*  pi pi: at rest and in moving frames                                       *)
(*                                                                            *)
(*  The numbers of operators are those of OpTion (baseline/).                 *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/pipi.wl                           *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

piPi = {{"pi", "0-"}, {"pi", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. At rest, |p|^2 <= 9                                                    *)
(*     A1g: S wave (sigma channel);  T1u: P wave (rho channel)                *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 9, piPi];
  Print["pi pi, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "A1g", 10},
    {{0, 0, 0}, "T1u", 12}}}];

(* -------------------------------------------------------------------------- *)
(*  2. Moving frames, |p|^2 <= 4                                              *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, piPi];
  Print["pi pi, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 1}, "A1", 8},
    {{0, 0, 1}, "E2", 4},
    {{0, 1, 1}, "A1", 8},
    {{0, 1, 1}, "B1", 4},
    {{1, 1, 1}, "A1", 6},
    {{1, 1, 1}, "E2", 4}}}];

(* -------------------------------------------------------------------------- *)
(*  3. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsT1u = AllOperators[{0, 0, 0}, "T1u", 1, 4, piPi];
Print[JuliaString[Take[opsT1u, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["pi1_pi2_T1u_000.jl", opsT1u]; *)

(* stop the parallel subkernels *)
CloseKernels[];
