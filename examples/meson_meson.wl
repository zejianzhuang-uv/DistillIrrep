(* ::Package:: *)

(* ========================================================================== *)
(*  Two mesons: pi pi and rho pi                                              *)
(*                                                                            *)
(*  The numbers of operators are those of OpTion (baseline/).                 *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/meson_meson.wl                    *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


piPi  = {{"pi", "0-"}, {"pi", "0-"}};
rhoPi = {{"rho", "1-"}, {"pi", "0-"}};


(* -------------------------------------------------------------------------- *)
(*  1. pi pi at rest, |p|^2 <= 9                                              *)
(*     A1g: S wave (sigma channel);  T1u: P wave (rho channel)                *)
(* -------------------------------------------------------------------------- *)

opsA1 = AllOperators[{0, 0, 0}, "A1g", 1, 9, piPi];
Print["pi pi, P = (0,0,0), A1g: ", Length[opsA1], " operators (expected 10)"];
Echo[OperatorForm[opsA1[[1]]], "opsA1[[1]] = "];

opsT1 = AllOperators[{0, 0, 0}, "T1u", 1, 9, piPi];
Print["pi pi, P = (0,0,0), T1u: ", Length[opsT1], " operators (expected 12)"];
Echo[OperatorForm[opsT1[[1]]], "opsT1[[1]] = "];


(* -------------------------------------------------------------------------- *)
(*  2. pi pi in moving frames, |p|^2 <= 4                                     *)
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
(*  3. rho pi at rest, |p|^2 <= 4: T1g (a1 channel), a hadron with spin 1     *)
(* -------------------------------------------------------------------------- *)

opsRhoPi = AllOperators[{0, 0, 0}, "T1g", 1, 4, rhoPi];
Print["rho pi, P = (0,0,0), T1g: ", Length[opsRhoPi], " operators (expected 10)"];
Echo[OperatorForm[opsRhoPi[[1]]], "opsRhoPi[[1]] = "];

(* stop the parallel subkernels *)
CloseKernels[];
