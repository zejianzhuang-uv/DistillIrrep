(* ::Package:: *)

(* ========================================================================== *)
(*  sigma N at rest                                                           *)
(*                                                                            *)
(*  The sigma (0+) flips the parity compared with the pion: as many operators *)
(*  in G1g as pi N has in G1u.                                                *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/sigmaN.wl                         *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

nSigma = {{"N", "1/2+"}, {"sigma", "0+"}};

(* -------------------------------------------------------------------------- *)
(*  1. G1g: S wave (Roper channel);  G1u: P wave;  |p|^2 <= 4                 *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, nSigma];
  Print["sigma N, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "G1g", 5},
    {{0, 0, 0}, "G1u", 4}}}];

(* -------------------------------------------------------------------------- *)
(*  2. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsG1g = AllOperators[{0, 0, 0}, "G1g", 1, 4, nSigma];
Print[JuliaString[Take[opsG1g, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["N_sigma_G1g_000.jl", opsG1g]; *)

(* stop the parallel subkernels *)
CloseKernels[];
