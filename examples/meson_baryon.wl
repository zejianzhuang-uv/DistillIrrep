(* ::Package:: *)

(* ========================================================================== *)
(*  Meson and baryon: pi N in moving frames, sigma N, K Lambda, pi Delta      *)
(*                                                                            *)
(*  pi N at rest: piN_operators.wl.                                           *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/meson_baryon.wl                   *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


nPi     = {{"N", "1/2+"}, {"pi", "0-"}};
nSigma  = {{"N", "1/2+"}, {"sigma", "0+"}};
lambdaK = {{"Lambda", "1/2+"}, {"K", "0-"}};
piDelta = {{"pi", "0-"}, {"Delta", "3/2+"}};


(* -------------------------------------------------------------------------- *)
(*  1. pi N in moving frames, |p|^2 <= 4 (expected: OpTion)                   *)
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
(*  2. sigma N at rest: G1g, S wave (Roper channel), |p|^2 <= 4               *)
(*     sigma (0+) flips the parity: as many operators as pi N has in G1u      *)
(* -------------------------------------------------------------------------- *)

opsSigma = AllOperators[{0, 0, 0}, "G1g", 1, 4, nSigma];
Print["sigma N, P = (0,0,0), G1g: ", Length[opsSigma], " operators (expected 5)"];
Echo[OperatorForm[opsSigma[[1]]], "opsSigma[[1]] = "];


(* -------------------------------------------------------------------------- *)
(*  3. K Lambda at rest: Hg, |p|^2 <= 2                                       *)
(*     Only J^P matters: the same operators as pi N, with other names         *)
(* -------------------------------------------------------------------------- *)

opsLambda = AllOperators[{0, 0, 0}, "Hg", 1, 2, lambdaK];
Print["K Lambda, P = (0,0,0), Hg: ", Length[opsLambda], " operators (expected 3)"];
Echo[OperatorForm[opsLambda[[1]]], "opsLambda[[1]] = "];


(* -------------------------------------------------------------------------- *)
(*  4. pi Delta at rest, a hadron with spin 3/2 (not in OpTion), |p|^2 <= 1   *)
(*     Check: sum of (irrep dimension) x (operators) = number of states       *)
(*     = 4 (p = 0) + 6 x 4 (|p|^2 = 1) = 28 = 2 (1+1+1+1) + 4 (2+3)           *)
(* -------------------------------------------------------------------------- *)

Do[
  {irrep, expected} = case;
  ops = AllOperators[{0, 0, 0}, irrep, 1, 1, piDelta];
  Print["pi Delta, P = (0,0,0), ", irrep, ": ", Length[ops],
    " operators (expected ", expected, ")"];
  Echo[OperatorForm[ops[[1]]], "first operator = "],
  {case, {{"G1g", 1}, {"G2g", 1}, {"Hg", 2}, {"G1u", 1}, {"G2u", 1}, {"Hu", 3}}}];

(* stop the parallel subkernels *)
CloseKernels[];
