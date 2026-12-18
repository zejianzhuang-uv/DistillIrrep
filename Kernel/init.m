(* ::Package:: *)

(* Read by  <<DistillIrrep`  (or Needs["DistillIrrep`"]) when the package is installed  *)
(* in a directory on $Path, e.g. FileNameJoin[{$UserBaseDirectory, "Applications"}]. *)
(* It loads DistillIrrep.wl from the folder above this one.                          *)

Get[
  FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "DistillIrrep.wl"}],
  CharacterEncoding -> "UTF8"
]
