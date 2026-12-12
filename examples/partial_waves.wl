(* ::Package:: *)

(* ========================================================================== *)
(*  Partial waves (J, l, S) in the irreps of the little group: PartialWaves   *)
(*                                                                            *)
(*  Open it in Mathematica and evaluate the cells one by one, or run in a     *)
(*  terminal:  wolframscript -file examples/partial_waves.wl                  *)
(*  Each result is <|irrep -> <|"Dimension" -> d,                             *)
(*                              "Waves" -> <|{J, l, S} -> n, ...|>|>, ...|>    *)
(*  n is the number of times the wave occurs in the irrep.                    *)
(* ========================================================================== *)

(* folder of this file (script) or of the notebook *)
here = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
root = ParentDirectory[here];
Get[FileNameJoin[{root, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];


(* 1. pi N at rest, l <= 3                                                    *)
(*    expected: G1+, G1-, G2+, G2-, H+, H-;                                   *)
(*    H+ = {3/2,1,1/2}, {5/2,3,1/2}, {7/2,3,1/2};  G2- = {5/2,2,1/2}          *)
Print["pi N, P = (0,0,0):"];
Print[PartialWaves[{0, 0, 0}, {"N", "P"}, 3]];


(* 2. pi N in the moving frames, l <= 3                                       *)
(*    expected: (0,0,1) G1, G2;  (0,1,1) G1;  (1,1,1) G1, K1, K2              *)
Do[
  Print["pi N, P = ", ptot, ":"];
  Print[PartialWaves[ptot, {"N", "P"}, 3]],
  {ptot, {{0, 0, 1}, {0, 1, 1}, {1, 1, 1}}}];


(* 3. control: sigma (0+) instead of pi (0-) flips the parity                 *)
(*    expected: S wave {1/2,0,1/2} in G1+, P wave {1/2,1,1/2} in G1-          *)
Print["sigma N, P = (0,0,0):"];
Print[PartialWaves[{0, 0, 0}, {"N", "S"}, 1]];


(* 4. pi Delta at rest, l <= 2 (total spin S = 3/2)                           *)
Print["pi Delta, P = (0,0,0):"];
Print[PartialWaves[{0, 0, 0}, {"D", "P"}, 2]];


(* 5. one irrep only: the Delta channel H+ of pi N                            *)
Print["pi N, P = (0,0,0), H+:"];
Print[PartialWaves[{0, 0, 0}, {"N", "P"}, 3]["H+"]];
