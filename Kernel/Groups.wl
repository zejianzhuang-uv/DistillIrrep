(* ::Package:: *)

(* ========================================================================== *)
(*  Groups: elements of O (24), its double cover O^D (48), little groups.     *)
(*  Data transcribed exactly from OpTion (Groups/GroupsElements.wl and the    *)
(*  table Gele in Misc/Misc.wl); element numbers are OpTion's.                *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

CubicGroupElements::usage = "CubicGroupElements[\"Oh\" | \"OhD\"] gives " <>
  "<|\"Axis\" -> unit axes, " <>
  "\"Angle\" -> rotation angles, \"Euler\" -> {{alpha, beta, gamma}, ...}|> (Euler " <>
  "angles only for \"Oh\"). Element i is the rotation by Angle[[i]] about Axis[[i]].";
RotationOf::usage = "RotationOf[group, i] gives the 3x3 rotation matrix of " <>
  "element i of " <>
  "the group (\"Oh\", \"OhD\" or a little group name): RotationMatrix[angle, axis].";
LittleGroup::usage = "LittleGroup[ptot, double] gives the name of the little group of " <>
  "the total momentum ptot (\"Oh\", \"C4v\", \"C2v\", \"C3v\", \"C2nm0\", \"C2nnm\", " <>
  "\"C1\"), with suffix \"D\" for the double cover (double = True). ptot must point " <>
  "along one of OpTion's canonical directions; otherwise $Failed.";
LittleGroupElements::usage = "LittleGroupElements[name] gives " <>
  "<|\"+\" -> {i, ...}, \"-\" -> {i, ...}|>: numbers of the elements that act " <>
  "as R_i, and of those that act as -R_i (rotation times parity).";

DistillIrrep::axis = "Total momentum `1` is not along a canonical direction. Use " <>
  "{0,0,0}, {0,0,z}, {0,y,y}, {x,x,x}, {x,y,0}, {x,x,z} or {x,y,z} with positive " <>
  "entries (x, y, z different where the pattern says so), as in OpTion.";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  O: {axis (not normalised), angle, Euler angles {alpha, beta, gamma}}      *)
(* -------------------------------------------------------------------------- *)

ohTable = {
  {{1, 1, 1}, 0, {0, 0, 0}},                                          (*  1 *)
  {{1, 1, 1}, -2*Pi/3, {-Pi/2, -Pi/2, 0}},                            (*  2 *)
  {{1, 1, 1}, 2*Pi/3, {0, Pi/2, Pi/2}},                               (*  3 *)
  {{-1, 1, 1}, -2*Pi/3, {0, -Pi/2, -Pi/2}},                           (*  4 *)
  {{-1, 1, 1}, 2*Pi/3, {Pi/2, Pi/2, 0}},                              (*  5 *)
  {{-1, -1, 1}, -2*Pi/3, {-Pi/2, Pi/2, 0}},                           (*  6 *)
  {{-1, -1, 1}, 2*Pi/3, {0, -Pi/2, Pi/2}},                            (*  7 *)
  {{1, -1, 1}, -2*Pi/3, {0, Pi/2, -Pi/2}},                            (*  8 *)
  {{1, -1, 1}, 2*Pi/3, {Pi/2, -Pi/2, 0}},                             (*  9 *)
  {{1, 0, 0}, -Pi/2, {-Pi/2, -Pi/2, Pi/2}},                           (* 10 *)
  {{1, 0, 0}, Pi/2, {Pi/2, -Pi/2, -Pi/2}},                            (* 11 *)
  {{0, 1, 0}, -Pi/2, {0, -Pi/2, 0}},                                  (* 12 *)
  {{0, 1, 0}, Pi/2, {0, Pi/2, 0}},                                    (* 13 *)
  {{0, 0, 1}, -Pi/2, {-Pi/2, 0, 0}},                                  (* 14 *)
  {{0, 0, 1}, Pi/2, {Pi/2, 0, 0}},                                    (* 15 *)
  {{0, 1, 1}, -Pi, {-Pi/2, -Pi/2, -Pi/2}},                            (* 16 *)
  {{0, -1, 1}, -Pi, {-Pi/2, Pi/2, -Pi/2}},                            (* 17 *)
  {{1, 1, 0}, -Pi, {-Pi/2, -Pi, 0}},                                  (* 18 *)
  {{1, -1, 0}, -Pi, {0, Pi, -Pi/2}},                                  (* 19 *)
  {{1, 0, 1}, -Pi, {0, Pi/2, -Pi}},                                   (* 20 *)
  {{-1, 0, 1}, -Pi, {0, -Pi/2, -Pi}},                                 (* 21 *)
  {{1, 0, 0}, -Pi, {Pi, Pi, 0}},                                      (* 22 *)
  {{0, 1, 0}, -Pi, {0, -Pi, 0}},                                      (* 23 *)
  {{0, 0, 1}, -Pi, {0, 0, -Pi}}                                       (* 24 *)
};


(* -------------------------------------------------------------------------- *)
(*  O^D: {axis, angle}. Elements 25-48 are 1-24 with angle + 2 Pi.            *)
(* -------------------------------------------------------------------------- *)

ohdTable = {
  {{1, 1, 1}, 0},                                                     (*  1 *)
  {{1, 1, 1}, -2*Pi/3},                                               (*  2 *)
  {{1, 1, 1}, 2*Pi/3},                                                (*  3 *)
  {{-1, 1, 1}, -2*Pi/3},                                              (*  4 *)
  {{-1, 1, 1}, 2*Pi/3},                                               (*  5 *)
  {{-1, -1, 1}, -2*Pi/3},                                             (*  6 *)
  {{-1, -1, 1}, 2*Pi/3},                                              (*  7 *)
  {{1, -1, 1}, -2*Pi/3},                                              (*  8 *)
  {{1, -1, 1}, 2*Pi/3},                                               (*  9 *)
  {{1, 0, 0}, -Pi/2},                                                 (* 10 *)
  {{1, 0, 0}, Pi/2},                                                  (* 11 *)
  {{0, 1, 0}, -Pi/2},                                                 (* 12 *)
  {{0, 1, 0}, Pi/2},                                                  (* 13 *)
  {{0, 0, 1}, -Pi/2},                                                 (* 14 *)
  {{0, 0, 1}, Pi/2},                                                  (* 15 *)
  {{0, 1, 1}, -Pi},                                                   (* 16 *)
  {{0, -1, 1}, -Pi},                                                  (* 17 *)
  {{1, 1, 0}, -Pi},                                                   (* 18 *)
  {{1, -1, 0}, -Pi},                                                  (* 19 *)
  {{1, 0, 1}, -Pi},                                                   (* 20 *)
  {{-1, 0, 1}, -Pi},                                                  (* 21 *)
  {{1, 0, 0}, -Pi},                                                   (* 22 *)
  {{0, 1, 0}, -Pi},                                                   (* 23 *)
  {{0, 0, 1}, -Pi},                                                   (* 24 *)
  {{1, 1, 1}, 2*Pi},                                                  (* 25 *)
  {{1, 1, 1}, 4*Pi/3},                                                (* 26 *)
  {{1, 1, 1}, (-4*Pi)/3},                                             (* 27 *)
  {{-1, 1, 1}, 4*Pi/3},                                               (* 28 *)
  {{-1, 1, 1}, (-4*Pi)/3},                                            (* 29 *)
  {{-1, -1, 1}, 4*Pi/3},                                              (* 30 *)
  {{-1, -1, 1}, (-4*Pi)/3},                                           (* 31 *)
  {{1, -1, 1}, 4*Pi/3},                                               (* 32 *)
  {{1, -1, 1}, (-4*Pi)/3},                                            (* 33 *)
  {{1, 0, 0}, 3*Pi/2},                                                (* 34 *)
  {{1, 0, 0}, (-3*Pi)/2},                                             (* 35 *)
  {{0, 1, 0}, 3*Pi/2},                                                (* 36 *)
  {{0, 1, 0}, (-3*Pi)/2},                                             (* 37 *)
  {{0, 0, 1}, 3*Pi/2},                                                (* 38 *)
  {{0, 0, 1}, (-3*Pi)/2},                                             (* 39 *)
  {{0, 1, 1}, Pi},                                                    (* 40 *)
  {{0, -1, 1}, Pi},                                                   (* 41 *)
  {{1, 1, 0}, Pi},                                                    (* 42 *)
  {{1, -1, 0}, Pi},                                                   (* 43 *)
  {{1, 0, 1}, Pi},                                                    (* 44 *)
  {{-1, 0, 1}, Pi},                                                   (* 45 *)
  {{1, 0, 0}, Pi},                                                    (* 46 *)
  {{0, 1, 0}, Pi},                                                    (* 47 *)
  {{0, 0, 1}, Pi}                                                     (* 48 *)
};


CubicGroupElements["Oh"] := <|
  "Axis" -> Table[Normalize[row[[1]]], {row, ohTable}],
  "Angle" -> ohTable[[All, 2]],
  "Euler" -> ohTable[[All, 3]]
|>;

CubicGroupElements["OhD"] := <|
  "Axis" -> Table[Normalize[row[[1]]], {row, ohdTable}],
  "Angle" -> ohdTable[[All, 2]]
|>;


(* little groups use the element numbers of O (single) or O^D (double cover) *)
parentGroup[name_String] := If[StringEndsQ[name, "D"], "OhD", "Oh"];

RotationOf[group_String, i_Integer] := Module[{elements},
  elements = CubicGroupElements[parentGroup[group]];
  RotationMatrix[elements["Angle"][[i]], elements["Axis"][[i]]]
];


(* -------------------------------------------------------------------------- *)
(*  Little groups (OpTion's Gele)                                             *)
(* -------------------------------------------------------------------------- *)

littleGroupTable = <|
  "Oh"     -> <|"+" -> Range[24], "-" -> Range[24]|>,
  "C4v"    -> <|"+" -> {1, 24, 14, 15}, "-" -> {22, 23, 19, 18}|>,
  "C2v"    -> <|"+" -> {1, 16}, "-" -> {22, 17}|>,
  "C3v"    -> <|"+" -> {1, 3, 2}, "-" -> {19, 21, 17}|>,
  "C2nm0"  -> <|"+" -> {1}, "-" -> {24}|>,
  "C2nnm"  -> <|"+" -> {1}, "-" -> {19}|>,
  "C1"     -> <|"+" -> {1}, "-" -> {}|>,
  "OhD"    -> <|"+" -> Range[48], "-" -> Range[48]|>,
  "C4vD"   -> <|"+" -> {1, 48, 24, 15, 14, 38, 39, 25},
                "-" -> {46, 47, 22, 23, 42, 43, 18, 19}|>,
  "C2vD"   -> <|"+" -> {1, 40, 16, 25}, "-" -> {41, 17, 46, 22}|>,
  "C3vD"   -> <|"+" -> {1, 3, 2, 26, 27, 25}, "-" -> {41, 19, 21, 43, 45, 17}|>,
  "C2nm0D" -> <|"+" -> {1, 25}, "-" -> {48, 24}|>,
  "C2nnmD" -> <|"+" -> {1, 25}, "-" -> {43, 19}|>,
  "C1D"    -> <|"+" -> {1, 25}, "-" -> {}|>
|>;

LittleGroupElements[name_String] := littleGroupTable[name];


(* same rules as OpTion's MomToGroup *)
LittleGroup[ptot : {_Integer, _Integer, _Integer}, double : (True | False)] :=
  Module[{x, y, z, name},
    {x, y, z} = ptot;
    name = Which[
      x == 0 && y == 0 && z == 0, "Oh",
      x == 0 && y == 0 && z > 0, "C4v",
      x == 0 && y == z && z > 0, "C2v",
      x == y && y == z && x > 0, "C3v",
      x != y && x > 0 && y > 0 && z == 0, "C2nm0",
      x == y && x > 0 && z > 0 && x != z, "C2nnm",
      x > 0 && y > 0 && z > 0 && x != y && y != z && x != z, "C1",
      True, None];
    If[name === None, Message[DistillIrrep::axis, ptot]; Return[$Failed]];
    If[double, name <> "D", name]
  ];


End[];
EndPackage[];
