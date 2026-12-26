(* ::Package:: *)

(* ========================================================================== *)
(*  DistillIrrep: lattice hadron operators in irreducible representations     *)
(*  of the cubic group and its little groups, as exportable term tables.      *)
(*                                                                            *)
(*  Based on OpTion by Haobo Yan (MIT licence, JHEP 10 (2025) 210),           *)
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
DistillIrrep::missing = "The files `1` are missing in `2`; DistillIrrep was not loaded.";

EndPackage[];

(* a new mark at every load: subkernels with another mark load the package again *)
DistillIrrep`Private`$loadID = CreateUUID[];

(* The message shown when the package is loaded, not in the subkernels.          *)
(* Turn it off with  $DistillIrrepStartupMessages = False  before loading.      *)
Begin["DistillIrrep`Private`"];
printStartupMessage[] := Module[{link},
  (* links can be clicked in a notebook; a terminal shows the plain address *)
  link[url_] := If[TrueQ[$Notebooks], Hyperlink[url], url];
  Print[
    Style["DistillIrrep", Bold],
    " loaded: lattice operators in irreducible representations, computed in parallel."];
  Print["Documentation and examples: ",
    link["https://zejianzhuang-uv.github.io/DistillIrrep/docs/"]];
  Print["If you use DistillIrrep in your research, please cite both"];
  Print[
    " \[Bullet] Z. Zhuang, DistillIrrep: lattice operators in irreducible ",
    "representations, computed in parallel (2026), ",
    link["https://github.com/zejianzhuang-uv/DistillIrrep"]];
  Print[
    " \[Bullet] OpTion: H. Yan, C. Liu, L. Liu and Y. Meng, JHEP 10 (2025) 210, ",
    link["https://arxiv.org/abs/2507.16070"]];
];
End[];

Module[{kernelDir, parts, missing},
  kernelDir = FileNameJoin[{DirectoryName[$InputFileName], "Kernel"}];
  parts = {"Groups.wl", "Irreps.wl", "Operator.wl", "Project.wl", "Search.wl",
    "Export.wl", "OneHadron.wl", "Fast.wl", "Display.wl", "PartialWaves.wl",
    "PartialWaveMethod.wl"};
  (* all parts or none: a part that is missing would only show up later, as a *)
  (* function that does not evaluate                                          *)
  missing = Select[parts,
    Function[part, ! FileExistsQ[FileNameJoin[{kernelDir, part}]]]];
  If[missing =!= {},
    Message[DistillIrrep::missing, missing, kernelDir];
    $Failed,
    Do[Get[FileNameJoin[{kernelDir, part}], CharacterEncoding -> "UTF8"], {part, parts}];
    If[$KernelID === 0 && Global`$DistillIrrepStartupMessages =!= False,
      DistillIrrep`Private`printStartupMessage[]]]
]   (* no semicolon: Get returns $Failed when a part is missing *)
