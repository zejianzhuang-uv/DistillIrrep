(* ::Package:: *)

(* ========================================================================== *)
(*  pi N: at rest and in moving frames                                        *)
(*                                                                            *)
(*  The operators of the Delta(1232) production: piN_operators.wl.            *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/piN.wl                            *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

nPi = {{"N", "1/2+"}, {"pi", "0-"}};

(* -------------------------------------------------------------------------- *)
(*  1. At rest, |p|^2 <= 4                                                    *)
(*     Hg: P wave with J = 3/2 (Delta);  G1g: P wave with J = 1/2 (nucleon);  *)
(*     G1u: S wave                                                            *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, nPi];
  Print["pi N, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "Hg", 5},
    {{0, 0, 0}, "Hu", 5},
    {{0, 0, 0}, "G1g", 4},
    {{0, 0, 0}, "G1u", 5},
    {{0, 0, 0}, "G2g", 2},
    {{0, 0, 0}, "G2u", 2}}}];

(* -------------------------------------------------------------------------- *)
(*  2. Moving frames, |p|^2 <= 4 (expected: OpTion)                           *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 4, nPi];
  Print["pi N, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 1}, "G1", 12},
    {{0, 0, 1}, "G2", 8},
    {{0, 1, 1}, "G1", 16},
    {{1, 1, 1}, "G1", 10},
    {{1, 1, 1}, "K1", 4}}}];

(* -------------------------------------------------------------------------- *)
(*  3. As Julia code (the first operator)                                     *)
(* -------------------------------------------------------------------------- *)

opsHg = AllOperators[{0, 0, 0}, "Hg", 1, 4, nPi];
Print[JuliaString[Take[opsHg, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["N_pi_Hg_000.jl", opsHg]; *)

(* stop the parallel subkernels *)
CloseKernels[];
