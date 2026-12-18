(* ::Package:: *)

(* ========================================================================== *)
(*  Installer for DistillIrrep                                                *)
(*                                                                            *)
(*  Usage (the full command is in README.md, section Installation):           *)
(*    Import["https://raw.githubusercontent.com/zejianzhuang-uv/" <>          *)
(*      "DistillIrrep/main/install.m"];                                       *)
(*    InstallDistillIrrep[]                                                   *)
(*                                                                            *)
(*  The package goes to  $UserBaseDirectory/Applications/DistillIrrep.  An    *)
(*  existing installation there is deleted first, so the new version always   *)
(*  replaces the old one completely. Load the package with  <<DistillIrrep`   *)
(*  (in a new kernel session if an older version was already loaded).         *)
(*                                                                            *)
(*  Options:                                                                  *)
(*    "Source"           URL of a zip archive, a local zip file or a local    *)
(*                       directory (default: the main branch on GitHub)       *)
(*    "InstallDirectory" where the folder DistillIrrep is created             *)
(* ========================================================================== *)

InstallDistillIrrep::source = "`1` is not a URL, a zip file or a directory.";
InstallDistillIrrep::download = "Could not download `1`.";
InstallDistillIrrep::package = "No DistillIrrep.wl found in `1`.";

Options[InstallDistillIrrep] = {
  "Source" -> "https://github.com/zejianzhuang-uv/DistillIrrep/" <>
    "archive/refs/heads/main.zip",
  "InstallDirectory" -> FileNameJoin[{$UserBaseDirectory, "Applications"}]
};

InstallDistillIrrep[OptionsPattern[]] := Module[
  {source, target, tmp, zip, files, root},
  source = OptionValue["Source"];
  If[Head[source] === File, source = First[source]];
  target = FileNameJoin[{OptionValue["InstallDirectory"], "DistillIrrep"}];
  tmp = CreateDirectory[];

  (* 1. a URL is first downloaded to a local zip file *)
  zip = source;
  If[StringQ[source] && StringStartsQ[source, "http"],
    zip = Quiet[URLDownload[source, FileNameJoin[{tmp, "DistillIrrep.zip"}]]];
    If[Head[zip] =!= File,
      Message[InstallDistillIrrep::download, source];
      DeleteDirectory[tmp, DeleteContents -> True];
      Return[$Failed]
    ];
    zip = First[zip]
  ];

  (* 2. unpack a zip file; a directory is used as it is *)
  Which[
    StringQ[zip] && DirectoryQ[zip],
      files = FileNames["DistillIrrep.wl", zip],
    StringQ[zip] && FileExistsQ[zip],
      Quiet[ExtractArchive[zip, tmp]];
      files = FileNames["DistillIrrep.wl", tmp, Infinity],
    True,
      Message[InstallDistillIrrep::source, source];
      DeleteDirectory[tmp, DeleteContents -> True];
      Return[$Failed]
  ];
  If[files === {},
    Message[InstallDistillIrrep::package, source];
    DeleteDirectory[tmp, DeleteContents -> True];
    Return[$Failed]
  ];
  root = DirectoryName[First[files]];

  (* 3. delete the old installation, copy the new one *)
  If[DirectoryQ[target], DeleteDirectory[target, DeleteContents -> True]];
  CopyDirectory[root, target];

  (* 4. the loader read by <<DistillIrrep` *)
  If[!FileExistsQ[FileNameJoin[{target, "Kernel", "init.m"}]],
    Quiet[CreateDirectory[FileNameJoin[{target, "Kernel"}]]];
    Put[
      Unevaluated[Get[
        FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "DistillIrrep.wl"}],
        CharacterEncoding -> "UTF8"
      ]],
      FileNameJoin[{target, "Kernel", "init.m"}]
    ]
  ];

  DeleteDirectory[tmp, DeleteContents -> True];
  Print["DistillIrrep installed in ", target, ". Load it with <<DistillIrrep`"];
  target
];
