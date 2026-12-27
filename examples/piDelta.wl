(* ::Package:: *)

(* ========================================================================== *)
(*  pi Delta: a hadron with spin 3/2 (not in OpTion)                          *)
(*                                                                            *)
(*  The expected numbers follow from counting states: the sum of              *)
(*  (irrep dimension) x (operators) is the number of states.                  *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/piDelta.wl                        *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

piDelta = {{"pi", "0-"}, {"Delta", "3/2+"}};

(* -------------------------------------------------------------------------- *)
(*  1. At rest, |p|^2 <= 1                                                    *)
(*     states: 4 (p = 0) + 6 x 4 (|p|^2 = 1) = 28 = 2 (1+1+1+1) + 4 (2+3)     *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 1, piDelta];
  Print["pi Delta, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 0}, "G1g", 1},
    {{0, 0, 0}, "G2g", 1},
    {{0, 0, 0}, "Hg", 2},
    {{0, 0, 0}, "G1u", 1},
    {{0, 0, 0}, "G2u", 1},
    {{0, 0, 0}, "Hu", 3}}}];

(* -------------------------------------------------------------------------- *)
(*  2. Moving frame P = (0,0,1), |p|^2 <= 1                                   *)
(*     states: 2 momentum combinations x 4 = 8 = 2 (2+2)                      *)
(* -------------------------------------------------------------------------- *)

Do[
  {ptot, irrep, expected} = case;
  ops = AllOperators[ptot, irrep, 1, 1, piDelta];
  Print["pi Delta, P = ", ptot, ", ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {
    {{0, 0, 1}, "G1", 2},
    {{0, 0, 1}, "G2", 2}}}];

(* -------------------------------------------------------------------------- *)
(*  3. As Julia code (the first operator); spin 32 = +3/2, 12 = +1/2          *)
(* -------------------------------------------------------------------------- *)

opsHu = AllOperators[{0, 0, 0}, "Hu", 1, 1, piDelta];
Print[JuliaString[Take[opsHu, 1]]];

(* all of them, as a file in the current folder: *)
(* WriteJulia["pi_Delta_Hu_000.jl", opsHu]; *)

(* stop the parallel subkernels *)
CloseKernels[];
