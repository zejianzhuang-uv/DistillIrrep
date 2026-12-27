(* ::Package:: *)

(* ========================================================================== *)
(*  Operators of one partial wave (J, l, S) at rest: PartialWaveOperator      *)
(*                                                                            *)
(*  pi N in Hg on the shell |p|^2 = 2: the P wave (J = 3/2, the Delta) and    *)
(*  the F wave (J = 5/2), and how they follow from AllOperators.              *)
(*  Which waves are in which irrep: partial_waves.wl.                         *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/partial_wave_operators.wl         *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


nPi = {{"N", "1/2+"}, {"pi", "0-"}};


(* -------------------------------------------------------------------------- *)
(*  1. The two waves, row 1, p = (0,1,1)                                      *)
(* -------------------------------------------------------------------------- *)

pWave = PartialWaveOperator["Hg", 1, {0, 1, 1}, {3/2, 1, 1/2}, nPi];
fWave = PartialWaveOperator["Hg", 1, {0, 1, 1}, {5/2, 3, 1/2}, nPi];
Echo[OperatorForm[pWave], "P wave = "];
Echo[OperatorForm[fWave], "F wave = "];


(* -------------------------------------------------------------------------- *)
(*  2. Their coefficients in the operators of AllOperators, |p|^2 <= 2        *)
(*     basis[[1]] has |p|^2 = 1, so its coefficient is 0                      *)
(* -------------------------------------------------------------------------- *)

basis = AllOperators[{0, 0, 0}, "Hg", 1, 2, nPi];
Print["P wave = ", ExpandInBasis[pWave, basis], " . basis"];
Print["F wave = ", ExpandInBasis[fWave, basis], " . basis"];


(* -------------------------------------------------------------------------- *)
(*  3. Two pions: the D wave (J = 2) in Eg, row 1, p = (1,1,0)                *)
(* -------------------------------------------------------------------------- *)

piPi = {{"pi", "0-"}, {"pi", "0-"}};
dWave = PartialWaveOperator["Eg", 1, {1, 1, 0}, {2, 2, 0}, piPi];
Echo[OperatorForm[dWave], "D wave = "];

(* stop the parallel subkernels *)
CloseKernels[];
