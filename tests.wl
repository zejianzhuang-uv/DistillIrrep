(* ::Package:: *)

(* ========================================================================== *)
(*  DistillIrrep tests.                                                       *)
(*  Run:                                                                      *)
(*    wolframscript -code 'Get["/full/path/DistillIrrep/tests.wl",            *)
(*                             CharacterEncoding -> "UTF8"]'                  *)
(*  The last line printed is "N of N tests passed." when everything passes.   *)
(*  Never load OpTion here: the baseline data files hold its results.         *)
(* ========================================================================== *)

testDir     = If[$InputFileName =!= "", DirectoryName[$InputFileName],
  NotebookDirectory[]];
baselineDir = FileNameJoin[{testDir, "baseline"}];
dataDir     = FileNameJoin[{baselineDir, "data"}];
mmaDir      = FileNameJoin[{ParentDirectory[testDir], "MMA_Delta1232"}];

Get[FileNameJoin[{baselineDir, "inputs.wl"}], CharacterEncoding -> "UTF8"];
Get[FileNameJoin[{testDir, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

(* group data dumped from OpTion (Task 0) *)
groupData = Quiet[Get[FileNameJoin[{dataDir, "groupdata.wl"}]]];


(* -------------------------------------------------------------------------- *)
(*  Helpers                                                                   *)
(* -------------------------------------------------------------------------- *)

(* baseline record of one case, by name *)
baselineRecord[name_String] := Module[{file, records},
  file = First[Select[baselineCases, Function[c, c["Name"] === name]]]["File"];
  records = Get[FileNameJoin[{dataDir, file <> ".wl"}]];
  First[Select[records, Function[r, r["Name"] === name]]]
];

(* read a production .jl operator file (compatibility format) into term tables *)
(* hadron 1 = N (momentum, spin m), hadron 2 = pi (momentum, 0)               *)
readJuliaOperators[file_String] := Module[{text, values, nOps, tables},
  text = Import[file, "Text"];
  values = Association[Table[
    Module[{parts},
      parts = StringSplit[line, " = ", 2];
      parts[[1]] -> ToExpression[juliaToWolfram[parts[[2]]]]],
    {line, Select[StringSplit[text, "\n"], Function[l, StringContainsQ[l, " = "]]]}]];
  nOps = Length[Select[Keys[values], Function[k, StringStartsQ[k, "factor"]]]];
  tables = Table[
    Module[{k = ToString[op], momPi, momN, spinN, factor},
      momPi = values["mom_pi" <> k];
      momN = values["mom_N" <> k];
      spinN = values["spin_N" <> k] / 24;
      factor = values["factor" <> k];
      Merge[Table[
        {{momN[[t]], spinN[[t]]}, {momPi[[t]], 0}} -> factor[[t]],
        {t, Length[factor]}], Total]],
    {op, nOps}];
  tables
];

(* Julia literal -> Wolfram input string: tuples, vectors (...) and T[...]    *)
(* become {...}; then complex{a, b} (what complex(a, b) became) -> Complex[a, b] *)
juliaToWolfram[s_String] := Module[{text},
  text = StringReplace[s, {"NTuple{3,Int}[" -> "{", "Int[" -> "{"}];
  text = StringReplace[text, {"[" -> "{", "]" -> "}", "(" -> "{", ")" -> "}"}];
  StringReplace[text,
    RegularExpression["complex\\{(-?[0-9]+), (-?[0-9]+)\\}"] -> "Complex[$1, $2]"]
];

(* two term tables with the same keys and proportional coefficients *)
proportionalTermsQ[t1_Association, t2_Association] := Module[{keys, ratios},
  keys = Keys[t1];
  If[Sort[keys] =!= Sort[Keys[t2]], Return[False]];
  ratios = Table[Simplify[t1[k] / t2[k]], {k, keys}];
  Length[DeleteDuplicates[ratios]] === 1
];


(* -------------------------------------------------------------------------- *)
(*  Task 0: baseline data                                                     *)
(* -------------------------------------------------------------------------- *)

tests = {};

AppendTo[tests, VerificationTest[
  Module[{files},
    files = DeleteDuplicates[baselineCases[[All, "File"]]];
    Table[
      Module[{records},
        records = Get[FileNameJoin[{dataDir, file <> ".wl"}]];
        Sort[records[[All, "Name"]]] ===
          Sort[Select[baselineCases, Function[c, c["File"] === file]][[All, "Name"]]]],
      {file, files}]],
  ConstantArray[True, Length[DeleteDuplicates[baselineCases[[All, "File"]]]]],
  TestID -> "baseline-files-complete"]];

AppendTo[tests, VerificationTest[
  Module[{terms},
    terms = baselineRecord["two_000_H+_1_4_N_P"]["Terms"];
    {Length[terms], FreeQ[terms, "label" | "momentum" | "coefficient" | "indices"]}],
  {42, True},
  TestID -> "baseline-Hplus-count"]];

AppendTo[tests, VerificationTest[
  baselineRecord["two_000_H+_1_4_N_P"]["Terms"][[1]],
  <|{{{-1, 0, 0}, 1/2}, {{1, 0, 0}, 0}} -> 1, {{{1, 0, 0}, 1/2}, {{-1, 0, 0}, 0}} -> -1,
    {{{0, -1, 0}, 1/2}, {{0, 1, 0}, 0}} -> -I, {{{0, 1, 0}, 1/2}, {{0, -1, 0}, 0}} -> I|>,
  TestID -> "baseline-Hplus-op1"]];

AppendTo[tests, VerificationTest[
  Module[{production, terms},
    production = readJuliaOperators[FileNameJoin[{mmaDir, "piN_operators_G2g_000.jl"}]];
    terms = baselineRecord["two_000_G2+_1_3_N_P"]["Terms"];
    Table[proportionalTermsQ[terms[[op]], production[[op]]], {op, 2}]],
  {True, True},
  TestID -> "baseline-G2plus-vs-production"]];


(* -------------------------------------------------------------------------- *)
(*  Task 1: group elements and little groups                                  *)
(* -------------------------------------------------------------------------- *)

littleGroupNames = {"Oh", "C4v", "C2v", "C3v", "C2nm0", "C2nnm", "C1",
  "OhD", "C4vD", "C2vD", "C3vD", "C2nm0D", "C2nnmD", "C1D"};

(* one total momentum per little group, as OpTion's MomToGroup assigns them *)
canonicalMomenta = {{0, 0, 0} -> "Oh", {0, 0, 1} -> "C4v", {0, 1, 1} -> "C2v",
  {1, 1, 1} -> "C3v", {1, 2, 0} -> "C2nm0", {1, 1, 2} -> "C2nnm", {1, 2, 3} -> "C1"};

(* all 3x3 matrices of a little group: R_i for "+" elements, -R_i for "-" ones *)
orthogonalMatrices[name_String] := Module[{elements},
  elements = LittleGroupElements[name];
  Join[
    Table[RotationOf[name, i], {i, elements["+"]}],
    Table[-RotationOf[name, i], {i, elements["-"]}]]
];

AppendTo[tests, VerificationTest[
  Module[{oh},
    oh = CubicGroupElements["Oh"];
    {oh["Axis"] === groupData["Oh"]["n"], oh["Angle"] === groupData["Oh"]["\[Omega]"],
     oh["Euler"] === Transpose[{groupData["Oh"]["\[Alpha]"], groupData["Oh"]["\[Beta]"],
       groupData["Oh"]["\[Gamma]"]}]}],
  {True, True, True},
  TestID -> "groups-Oh-elements"]];

AppendTo[tests, VerificationTest[
  Module[{ohd},
    ohd = CubicGroupElements["OhD"];
    {ohd["Axis"] === groupData["OhD"]["n"],
     ohd["Angle"] === groupData["OhD"]["\[Omega]"]}],
  {True, True},
  TestID -> "groups-OhD-elements"]];

AppendTo[tests, VerificationTest[
  Table[LittleGroupElements[name] === groupData["Gele"][name], {name, littleGroupNames}],
  ConstantArray[True, 14],
  TestID -> "groups-little-group-elements"]];

AppendTo[tests, VerificationTest[
  Table[
    {LittleGroup[rule[[1]], False], LittleGroup[rule[[1]], True]},
    {rule, canonicalMomenta}],
  Table[{rule[[2]], rule[[2]] <> "D"}, {rule, canonicalMomenta}],
  TestID -> "groups-little-group-names"]];

(* every element of a little group leaves the total momentum unchanged *)
AppendTo[tests, VerificationTest[
  Table[
    Module[{name, matrices},
      name = rule[[2]];
      matrices = orthogonalMatrices[name];
      AllTrue[matrices, Function[m, m . rule[[1]] === rule[[1]]]]],
    {rule, canonicalMomenta}],
  ConstantArray[True, 7],
  TestID -> "groups-little-group-stabilizer"]];

(* closure: the product of two elements is again an element *)
AppendTo[tests, VerificationTest[
  Table[
    Module[{matrices},
      matrices = orthogonalMatrices[name];
      AllTrue[Tuples[matrices, 2],
        Function[pair, MemberQ[matrices, pair[[1]] . pair[[2]]]]]],
    {name, Take[littleGroupNames, 7]}],
  ConstantArray[True, 7],
  TestID -> "groups-closure"]];

AppendTo[tests, VerificationTest[
  LittleGroup[{0, 1, 0}, False],
  $Failed,
  {DistillIrrep::axis},
  TestID -> "groups-noncanonical-axis"]];


(* -------------------------------------------------------------------------- *)
(*  Task 2: irrep matrices, Wigner D, subduction                              *)
(* -------------------------------------------------------------------------- *)

(* keys of a dumped table whose value differs from what f gives *)
mismatchedKeys[table_Association, f_] := Select[Keys[table],
  Function[key, ! AllTrue[Flatten[{f[key] - table[key]}], PossibleZeroQ]]];

AppendTo[tests, VerificationTest[
  mismatchedKeys[groupData["Representation"],
    Function[key, IrrepMatrix[key[[1]], key[[2]], key[[3]], key[[4]]]]],
  {},
  TestID -> "irreps-vs-baseline"]];

AppendTo[tests, VerificationTest[
  {mismatchedKeys[groupData["MyD"],
     Function[key, WignerDLattice[key[[1]], key[[2]], key[[3]], key[[4]], False]]],
   mismatchedKeys[groupData["MyDD"],
     Function[key, WignerDLattice[key[[1]], key[[2]], key[[3]], key[[4]], True]]]},
  {{}, {}},
  TestID -> "wignerD-vs-baseline"]];

AppendTo[tests, VerificationTest[
  Table[SubductionMatrix[key] === groupData["Subduction"][key],
    {key, Keys[groupData["Subduction"]]}],
  ConstantArray[True, Length[groupData["Subduction"]]],
  TestID -> "subduction-vs-baseline"]];

(* a few helicity subduction coefficients, read off OpTion's subductionLittle *)
AppendTo[tests, VerificationTest[
  {SubductionLittle["C4v", "A1", 1, 1, 0], SubductionLittle["C4v", "A1", 1, -1, 0],
   SubductionLittle["C4v", "E2", 1, 1, -1], SubductionLittle["C4v", "E2", 2, -1, 1],
   SubductionLittle["C4v", "E2", 2, 1, 3], SubductionLittle["C3v", "E2", 2, 1, -2],
   SubductionLittle["C2v", "B2", 1, -1, -3]},
  {1, 0, 1/Sqrt[2], 1/Sqrt[2], -1/Sqrt[2], -1/Sqrt[2], 1/Sqrt[2]},
  TestID -> "subduction-little-values"]];

(* elements {inv, i} of a group, and a numerical matrix that composes like them: *)
(* the SU(2) matrix for double covers, the rotation for single covers           *)
groupMembers[name_String] := Join[
  Table[{0, i}, {i, LittleGroupElements[name]["+"]}],
  Table[{1, i}, {i, LittleGroupElements[name]["-"]}]];

liftMatrix[name_String, i_Integer] := Module[{elements, n, omega},
  If[StringEndsQ[name, "D"],
    elements = CubicGroupElements["OhD"];
    n = elements["Axis"][[i]]; omega = elements["Angle"][[i]];
    N[Cos[omega/2] IdentityMatrix[2] -
      I Sin[omega/2] (n[[1]] PauliMatrix[1] + n[[2]] PauliMatrix[2] +
        n[[3]] PauliMatrix[3])],
    N[RotationOf[name, i]]]
];

(* the element {inv, k} equal to the product of e1 and e2 *)
productElement[name_String, members_List, e1_List, e2_List] := Module[{inv, target},
  inv = Mod[e1[[1]] + e2[[1]], 2];
  target = liftMatrix[name, e1[[2]]] . liftMatrix[name, e2[[2]]];
  First[Select[members, Function[e,
    e[[1]] === inv && Max[Abs[liftMatrix[name, e[[2]]] - target]] < 10^-10]]]
];

AppendTo[tests, VerificationTest[
  Flatten[Table[
    Module[{members, matrices, products},
      members = groupMembers[name];
      products = Association[Table[{e1, e2} -> productElement[name, members, e1, e2],
        {e1, members}, {e2, members}]];
      Table[
        matrices = Association[Table[
          e -> N[IrrepMatrix[name, irrep, e[[1]], e[[2]]]], {e, members}]];
        {name, irrep} -> Max[Table[
          Abs[matrices[pair[[1]]] . matrices[pair[[2]]] - matrices[products[pair]]],
          {pair, Keys[products]}]] < 10^-10,
        {irrep, IrrepNames[name]}]],
    {name, littleGroupNames}]][[All, 2]],
  ConstantArray[True, Total[Table[Length[IrrepNames[name]], {name, littleGroupNames}]]],
  TestID -> "irreps-homomorphism"]];

(* great orthogonality of characters: (1/|G|) sum_g conj(chi_a) chi_b = delta_ab *)
AppendTo[tests, VerificationTest[
  Table[
    Module[{members, characters, gram},
      members = groupMembers[name];
      characters = Table[
        Table[N[Tr[IrrepMatrix[name, irrep, e[[1]], e[[2]]]]], {e, members}],
        {irrep, IrrepNames[name]}];
      gram = Conjugate[characters] . Transpose[characters] / Length[members];
      Max[Abs[gram - IdentityMatrix[Length[characters]]]] < 10^-10],
    {name, littleGroupNames}],
  ConstantArray[True, 14],
  TestID -> "irreps-character-orthogonality"]];


(* -------------------------------------------------------------------------- *)
(*  Report                                                                    *)
(* -------------------------------------------------------------------------- *)

report = TestReport[tests];
Do[
  If[result["Outcome"] =!= "Success",
    Print["FAILED: ", result["TestID"], "  outcome: ", result["Outcome"]];
    Print["   actual:   ", Short[result["ActualOutput"], 4]];
    Print["   expected: ", Short[result["ExpectedOutput"], 4]]],
  {result, Values[report["TestResults"]]}];
Print[report["TestsSucceededCount"], " of ", Length[tests], " tests passed."];
