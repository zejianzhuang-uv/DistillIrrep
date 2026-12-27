(* ::Package:: *)

(* ========================================================================== *)
(*  One hadron: rho-like mesons with derivatives, and the Delta baryon        *)
(*                                                                            *)
(*  OneHadronOperators[ptot, irrep, row, maxND]: quark bilinears with gamma   *)
(*  matrix S, P, V or A and at most maxND <= 2 derivatives.                   *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/one_hadron.wl                     *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


(* -------------------------------------------------------------------------- *)
(*  1. The rho channel T1u at rest (J^P = 1-), up to one derivative           *)
(* -------------------------------------------------------------------------- *)

rho = OneHadronOperators[{0, 0, 0}, "T1u", 1, 1];
Print["T1u, P = (0,0,0): ", Length[rho], " operators"];
Do[Echo[OperatorForm[rho[[k]]], "rho[[" <> ToString[k] <> "]] = "], {k, Length[rho]}];

(* one chosen operator: J = 1, M = 1, vector gamma matrix, no derivative *)
rhoV = ProjectOneHadron[{0, 0, 0}, "T1u", 1, 1, 1, 0, "V", 0];
Echo[OperatorTerms[rhoV], "OperatorTerms[rhoV] = "];


(* -------------------------------------------------------------------------- *)
(*  2. Moving frame P = (0,0,1): rho with V_z in A1, with V_x, V_y in E2;     *)
(*     other mesons (S, A) share these irreps, since parity is lost           *)
(* -------------------------------------------------------------------------- *)

Do[
  ops = OneHadronOperators[{0, 0, 1}, irrep, 1, 0];
  Print[irrep, ", P = (0,0,1), no derivative: ", Length[ops], " operators"];
  Do[Echo[OperatorForm[op]], {op, ops}],
  {irrep, {"A1", "E2"}}];


(* -------------------------------------------------------------------------- *)
(*  3. The Delta (3/2+) at rest: only in Hg                                   *)
(* -------------------------------------------------------------------------- *)

delta = {{"Delta", "3/2+"}};
Do[
  Print["Delta, P = (0,0,0), ", irrep, ": ",
    Length[AllOperators[{0, 0, 0}, irrep, 1, 0, delta]], " operators"],
  {irrep, {"G1g", "G2g", "Hg", "Hu"}}];

(* stop the parallel subkernels *)
CloseKernels[];
