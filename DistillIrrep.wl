(* ::Package:: *)

(* ========================================================================== *)
(*  DistillIrrep: lattice hadron operators in irreducible representations     *)
(*  of the cubic group and its little groups, as exportable term tables.      *)
(*                                                                            *)
(*  A rewrite of OpTion by Haobo Yan (MIT licence, JHEP 10 (2025) 210),       *)
(*  following its conventions; see README.md for credits.                     *)
(*                                                                            *)
(*  Load with                                                                 *)
(*    Get["/path/DistillIrrep/DistillIrrep.wl", CharacterEncoding -> "UTF8"]  *)
(*  The parts of the package are the files in Kernel/, loaded in this order.  *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

DistillIrrep::usage = "DistillIrrep builds lattice hadron operators in irreducible " <>
  "representations and exports them as term tables.";
$DistillIrrepFile::usage = "$DistillIrrepFile is the loader file of DistillIrrep " <>
  "(subkernels load the package from it).";
$DistillIrrepFile = $InputFileName;

EndPackage[];

(* a new mark at every load: subkernels with another mark load the package again *)
DistillIrrep`Private`$loadID = CreateUUID[];

Module[{kernelDir, parts},
  kernelDir = FileNameJoin[{DirectoryName[$InputFileName], "Kernel"}];
  parts = {"Groups.wl", "Irreps.wl", "Operator.wl", "Project.wl", "Search.wl",
    "Export.wl", "OneHadron.wl", "Fast.wl", "Display.wl", "PartialWaves.wl"};
  Do[
    If[FileExistsQ[FileNameJoin[{kernelDir, part}]],
      Get[FileNameJoin[{kernelDir, part}], CharacterEncoding -> "UTF8"]],
    {part, parts}]
];
