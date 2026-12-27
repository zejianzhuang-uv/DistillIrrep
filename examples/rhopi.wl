(* ::Package:: *)

(* ========================================================================== *)
(*  rho pi at rest: a hadron with spin 1                                      *)
(*                                                                            *)
(*  The number of operators is that of OpTion (baseline/).                    *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/rhopi.wl                          *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

rhoPi = {{"rho", "1-"}, {"pi", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. T1g (a1 channel), |p|^2 <= 4                                           *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, rhoPi];
  Print["rho pi, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "T1g", 10}}}];

(* -------------------------------------------------------------------------- *)
(*  2. As Julia code (the first operator); spin_rho: :x, :y, :z               *)
(* -------------------------------------------------------------------------- *)

opsT1g = AllOperators[{0, 0, 0}, "T1g", 1, 4, rhoPi];
Print[JuliaString[Take[opsT1g, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["rho_pi_T1g_000.jl", opsT1g]; *)

(* stop the parallel subkernels *)
CloseKernels[];
