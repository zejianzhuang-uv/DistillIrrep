(* ::Package:: *)

(* ========================================================================== *)
(*  Three hadrons: pi pi pi and pi pi N                                       *)
(*                                                                            *)
(*  The same function AllOperators, with three hadrons in the list.           *)
(*  The numbers of operators are those of OpTion (baseline/).                 *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/three_hadrons.wl                  *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


piPiPi = {{"pi", "0-"}, {"pi", "0-"}, {"pi", "0-"}};
nPiPi  = {{"N", "1/2+"}, {"pi", "0-"}, {"pi", "0-"}};


(* -------------------------------------------------------------------------- *)
(*  1. pi pi pi at rest: A1u (three pions in S wave, J^P = 0-), |p|^2 <= 1    *)
(* -------------------------------------------------------------------------- *)

opsPi = AllOperators[{0, 0, 0}, "A1u", 1, 1, piPiPi];
Print["pi pi pi, P = (0,0,0), A1u: ", Length[opsPi], " operators (expected 4)"];
Echo[OperatorForm[opsPi[[1]]], "opsPi[[1]] = "];


(* -------------------------------------------------------------------------- *)
(*  2. pi pi N at rest: G1g (Roper channel), |p|^2 <= 1                       *)
(* -------------------------------------------------------------------------- *)

opsN = AllOperators[{0, 0, 0}, "G1g", 1, 1, nPiPi];
Print["pi pi N, P = (0,0,0), G1g: ", Length[opsN], " operators (expected 4)"];
Echo[OperatorForm[opsN[[1]]], "opsN[[1]] = "];


(* -------------------------------------------------------------------------- *)
(*  3. pi pi N in the moving frame P = (0,0,1): G1, |p|^2 <= 1                *)
(* -------------------------------------------------------------------------- *)

opsMoving = AllOperators[{0, 0, 1}, "G1", 1, 1, nPiPi];
Print["pi pi N, P = (0,0,1), G1: ", Length[opsMoving], " operators (expected 12)"];
Echo[OperatorForm[opsMoving[[1]]], "opsMoving[[1]] = "];

(* stop the parallel subkernels *)
CloseKernels[];
