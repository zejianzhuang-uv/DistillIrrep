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
(* copies of the production files ../MMA_Delta1232/piN_operators*.jl *)
mmaDir      = FileNameJoin[{baselineDir, "production"}];

Get[FileNameJoin[{baselineDir, "inputs.wl"}], CharacterEncoding -> "UTF8"];
Get[FileNameJoin[{testDir, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];

(* OpTion's names -> DistillIrrep's: hadron letter -> {name, J^P}, irrep "Hg" -> "Hg". *)
(* The baseline files keep OpTion's names; the comparisons are on the operators.     *)
optionHadronTable = <|"N" -> {"N", "1/2+"}, "M" -> {"Nstar", "1/2-"},
  "P" -> {"pi", "0-"}, "S" -> {"sigma", "0+"}, "V" -> {"rho", "1-"},
  "A" -> {"a1", "1+"}, "D" -> {"Delta", "3/2+"}, "E" -> {"Dstar", "3/2-"}|>;
oursHadron[letter_String] := optionHadronTable[letter];
oursIrrep[irrep_String] := Which[
  StringEndsQ[irrep, "+"], StringDrop[irrep, -1] <> "g",
  StringEndsQ[irrep, "-"], StringDrop[irrep, -1] <> "u",
  True, irrep];

(* hadron lists used in the tests *)
delta = {{"Delta", "3/2+"}};
deltaPi = {{"Delta", "3/2+"}, {"pi", "0-"}};
nPi = {{"N", "1/2+"}, {"pi", "0-"}};
nSigma = {{"N", "1/2+"}, {"sigma", "0+"}};
piDelta = {{"pi", "0-"}, {"Delta", "3/2+"}};
piPi = {{"pi", "0-"}, {"pi", "0-"}};
piPiPi = {{"pi", "0-"}, {"pi", "0-"}, {"pi", "0-"}};
rhoPi = {{"rho", "1-"}, {"pi", "0-"}};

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

(* testFilter: a list of TestID prefixes (set it before Get to run only those, e.g.  *)
(* testFilter = {"project"}); All runs every test                                    *)
If[! ValueQ[testFilter], testFilter = All];

SetAttributes[addTest, HoldAll];
addTest[VerificationTest[args___]] := Module[{id},
  id = First[Cases[Hold[args], HoldPattern[TestID -> name_String] :> name]];
  If[testFilter === All ||
      AnyTrue[testFilter, Function[prefix, StringStartsQ[id, prefix]]],
    AppendTo[tests, VerificationTest[args]]]
];

addTest[VerificationTest[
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

addTest[VerificationTest[
  Module[{terms},
    terms = baselineRecord["two_000_H+_1_4_N_P"]["Terms"];
    {Length[terms], FreeQ[terms, "label" | "momentum" | "coefficient" | "indices"]}],
  {42, True},
  TestID -> "baseline-Hplus-count"]];

addTest[VerificationTest[
  baselineRecord["two_000_H+_1_4_N_P"]["Terms"][[1]],
  <|{{{-1, 0, 0}, 1/2}, {{1, 0, 0}, 0}} -> 1, {{{1, 0, 0}, 1/2}, {{-1, 0, 0}, 0}} -> -1,
    {{{0, -1, 0}, 1/2}, {{0, 1, 0}, 0}} -> -I, {{{0, 1, 0}, 1/2}, {{0, -1, 0}, 0}} -> I|>,
  TestID -> "baseline-Hplus-op1"]];

addTest[VerificationTest[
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

addTest[VerificationTest[
  Module[{oh},
    oh = CubicGroupElements["Oh"];
    {oh["Axis"] === groupData["Oh"]["n"], oh["Angle"] === groupData["Oh"]["\[Omega]"],
     oh["Euler"] === Transpose[{groupData["Oh"]["\[Alpha]"], groupData["Oh"]["\[Beta]"],
       groupData["Oh"]["\[Gamma]"]}]}],
  {True, True, True},
  TestID -> "groups-Oh-elements"]];

addTest[VerificationTest[
  Module[{ohd},
    ohd = CubicGroupElements["OhD"];
    {ohd["Axis"] === groupData["OhD"]["n"],
     ohd["Angle"] === groupData["OhD"]["\[Omega]"]}],
  {True, True},
  TestID -> "groups-OhD-elements"]];

addTest[VerificationTest[
  Table[LittleGroupElements[name] === groupData["Gele"][name], {name, littleGroupNames}],
  ConstantArray[True, 14],
  TestID -> "groups-little-group-elements"]];

addTest[VerificationTest[
  Table[
    {LittleGroup[rule[[1]], False], LittleGroup[rule[[1]], True]},
    {rule, canonicalMomenta}],
  Table[{rule[[2]], rule[[2]] <> "D"}, {rule, canonicalMomenta}],
  TestID -> "groups-little-group-names"]];

(* every element of a little group leaves the total momentum unchanged *)
addTest[VerificationTest[
  Table[
    Module[{name, matrices},
      name = rule[[2]];
      matrices = orthogonalMatrices[name];
      AllTrue[matrices, Function[m, m . rule[[1]] === rule[[1]]]]],
    {rule, canonicalMomenta}],
  ConstantArray[True, 7],
  TestID -> "groups-little-group-stabilizer"]];

(* closure: the product of two elements is again an element *)
addTest[VerificationTest[
  Table[
    Module[{matrices},
      matrices = orthogonalMatrices[name];
      AllTrue[Tuples[matrices, 2],
        Function[pair, MemberQ[matrices, pair[[1]] . pair[[2]]]]]],
    {name, Take[littleGroupNames, 7]}],
  ConstantArray[True, 7],
  TestID -> "groups-closure"]];

addTest[VerificationTest[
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

addTest[VerificationTest[
  mismatchedKeys[groupData["Representation"],
    Function[key, IrrepMatrix[key[[1]], key[[2]], key[[3]], key[[4]]]]],
  {},
  TestID -> "irreps-vs-baseline"]];

addTest[VerificationTest[
  {mismatchedKeys[groupData["MyD"],
     Function[key, WignerDLattice[key[[1]], key[[2]], key[[3]], key[[4]], False]]],
   mismatchedKeys[groupData["MyDD"],
     Function[key, WignerDLattice[key[[1]], key[[2]], key[[3]], key[[4]], True]]]},
  {{}, {}},
  TestID -> "wignerD-vs-baseline"]];

addTest[VerificationTest[
  Table[SubductionMatrix[key] === groupData["Subduction"][key],
    {key, Keys[groupData["Subduction"]]}],
  ConstantArray[True, Length[groupData["Subduction"]]],
  TestID -> "subduction-vs-baseline"]];

(* a few helicity subduction coefficients, read off OpTion's subductionLittle *)
addTest[VerificationTest[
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

addTest[VerificationTest[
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
addTest[VerificationTest[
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
(*  Task 3: operator data and the general projection                          *)
(* -------------------------------------------------------------------------- *)

(* OpTion's ProjectionOperatorN arguments -> ProjectOperator arguments *)
singleArgs[args_List] := {args[[1]], oursIrrep[args[[2]]], args[[3]], args[[4]],
  Table[oursHadron[h], {h, args[[5]]}], args[[6]]};

(* the 20 random single projections of the baseline *)
addTest[VerificationTest[
  Module[{records},
    records = Get[FileNameJoin[{dataDir, "single.wl"}]];
    Table[
      r["Name"] -> SameOperatorQ[Apply[ProjectOperator, singleArgs[r["Args"]]],
        r["Terms"]],
      {r, records}]],
  Table[("single_" <> ToString[k]) -> True, {k, 20}],
  TestID -> "project-vs-baseline-single"]];

addTest[VerificationTest[
  OperatorTerms[ProjectOperator[{0, 0, 0}, "Hg", 1, {{-1, 0, 0}, {1, 0, 0}}, nPi,
    {1/2, 0}]],
  baselineRecord["two_000_H+_1_4_N_P"]["Terms"][[1]],
  TestID -> "project-Hplus-first-operator"]];

addTest[VerificationTest[
  ProjectOperator[{0, 0, 0}, "H", 1, {{-1, 0, 0}, {1, 0, 0}}, nPi, {1/2, 0}],
  $Failed,
  {DistillIrrep::irrep},
  TestID -> "project-irrep-without-parity"]];

addTest[VerificationTest[
  ProjectOperator[{0, 0, 0}, "T1g", 1, {{-1, 0, 0}, {1, 0, 0}}, nPi, {1/2, 0}],
  $Failed,
  {DistillIrrep::cover},
  TestID -> "project-cover-mismatch"]];

(* projecting a projected operator again gives the same operator (idempotence of  *)
(* the projector, up to a factor): Sum over its terms of the raw projection of     *)
(* each term, with the term's coefficient                                         *)
reproject[op_Operator, ptot_, irrep_, row_, hadrons_] := Module[{terms, parts},
  terms = OperatorTerms[op];
  parts = Table[
    terms[key] DistillIrrep`Private`rawProjectionTerms[ptot, irrep, row,
      key[[All, 1]], hadrons, key[[All, 2]]],
    {key, Keys[terms]}];
  DeleteCases[Simplify[Merge[parts, Total]], 0]
];

addTest[VerificationTest[
  Table[
    Module[{op},
      op = Apply[ProjectOperator, args];
      proportionalTermsQ[reproject[op, args[[1]], args[[2]], args[[3]], args[[5]]],
        OperatorTerms[op]]],
    {args, {
      {{0, 0, 0}, "Hg", 1, {{-1, 0, -1}, {1, 0, 1}}, nPi, {-1/2, 0}},
      {{0, 0, 1}, "G1", 2, {{1, 0, 0}, {-1, 0, 1}}, nPi, {1/2, 0}},
      {{1, 1, 1}, "E2", 1, {{1, 0, 0}, {0, 1, 1}}, piPi, {0, 0}}}}],
  {True, True, True},
  TestID -> "project-idempotent"]];


(* -------------------------------------------------------------------------- *)
(*  Task 4: all operators (compatibility mode, parallel)                      *)
(* -------------------------------------------------------------------------- *)

(* OpTion call -> AllOperators arguments *)
allOperatorsArgs[record_] := Module[{args},
  args = record["Args"];
  (* OpTion's MaxMom bounds |p|; DistillIrrep's MaxMomSq bounds |p|^2 *)
  If[record["Function"] === "TwoHadronOperatorAll",
    {args[[1]], oursIrrep[args[[2]]], args[[3]], args[[4]]^2,
      {oursHadron[args[[5]]], oursHadron[args[[6]]]}},
    {args[[1]], oursIrrep[args[[2]]], args[[3]], args[[4]]^2,
      Table[oursHadron[h], {h, args[[5]]}]}]
];

(* same number of operators, same order, each operator the same *)
sameListQ[ops_List, tables_List] :=
  Length[ops] === Length[tables] &&
    Apply[And, MapThread[SameOperatorQ, {ops, tables}]];

addTest[VerificationTest[
  Module[{records},
    records = Join[Get[FileNameJoin[{dataDir, "two_rest.wl"}]],
      Get[FileNameJoin[{dataDir, "two_moving.wl"}]],
      Get[FileNameJoin[{dataDir, "n_hadron.wl"}]]];
    Select[
      Table[
        r["Name"] -> sameListQ[Apply[AllOperators, allOperatorsArgs[r]], r["Terms"]],
        {r, records}],
      Function[rule, rule[[2]] =!= True]]],
  {},
  TestID -> "all-vs-baseline"]];

addTest[VerificationTest[
  Module[{serial, parallel},
    serial = AllOperators[{0, 0, 1}, "E2", 1, 4, piPi, "Parallel" -> False];
    parallel = AllOperators[{0, 0, 1}, "E2", 1, 4, piPi, "Parallel" -> True];
    {Length[serial], serial === parallel}],
  {4, True},
  TestID -> "all-parallel-same"]];

addTest[VerificationTest[
  AllOperators[{1, 2, 3}, "K", 1, 4, nPi],
  {},
  TestID -> "all-empty-channel"]];

addTest[VerificationTest[
  {LinearlyIndependentQ[{}, <|{{{1, 0, 0}, 0}} -> 1|>],
   LinearlyIndependentQ[{<|{{{1, 0, 0}, 0}} -> 1, {{{0, 1, 0}, 0}} -> I|>},
     <|{{{1, 0, 0}, 0}} -> 2, {{{0, 1, 0}, 0}} -> 2 I|>],
   LinearlyIndependentQ[{<|{{{1, 0, 0}, 0}} -> 1|>}, <|{{{0, 1, 0}, 0}} -> Sqrt[2]|>],
   LinearlyIndependentQ[{<|{{{1, 0, 0}, 0}} -> 1|>}, <||>]},
  {True, False, True, False},
  TestID -> "all-linear-independence"]];


(* -------------------------------------------------------------------------- *)
(*  Task 5: Julia export                                                      *)
(* -------------------------------------------------------------------------- *)

(* baseline term tables as N pi operators *)
nPiOperators[name_String, irrep_String] := Table[
  Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
    "Irrep" -> {{0, 0, 0}, irrep, 1}, "Terms" -> table|>],
  {table, baselineRecord[name]["Terms"]}];

(* Julia number expression (as written by the export) -> Wolfram number.        *)
(* Calls f(...) become F[...]; atan(y, x) becomes ArcTan[x, y].                 *)
juliaAtan[y_, x_] := ArcTan[x, y];
juliaCalls = <|"complex" -> "Complex", "sqrt" -> "Sqrt", "atan" -> "juliaAtan",
  "cos" -> "Cos", "sin" -> "Sin", "tan" -> "Tan", "exp" -> "Exp", "log" -> "Log"|>;
juliaNumberToWolfram[s_String] := Module[{text, out, closers, k, name},
  text = StringReplace[s, "pi" ~~ (WordBoundary | EndOfString) -> "Pi"];
  out = ""; closers = {}; k = 1;
  While[k <= StringLength[text],
    name = StringCases[StringDrop[text, k - 1],
      StartOfString ~~ w : (LetterCharacter ..) ~~ "(" :> w];
    Which[
      name =!= {} && KeyExistsQ[juliaCalls, First[name]],
        out = out <> juliaCalls[First[name]] <> "[";
        AppendTo[closers, "]"]; k = k + StringLength[First[name]] + 1,
      StringTake[text, {k}] === "(",
        out = out <> "("; AppendTo[closers, ")"]; k = k + 1,
      StringTake[text, {k}] === ")",
        out = out <> Last[closers]; closers = Most[closers]; k = k + 1,
      True,
        out = out <> StringTake[text, {k}]; k = k + 1]];
  N[ToExpression[out]]
];

(* split "a, f(b, c), d" at the commas outside brackets *)
splitTopLevel[text_String] := Module[{items, current, depth, ch},
  items = {}; current = ""; depth = 0;
  Do[
    ch = StringTake[text, {k}];
    Which[
      ch === "," && depth === 0, AppendTo[items, StringTrim[current]]; current = "",
      True,
        If[ch === "(", depth++]; If[ch === ")", depth--]; current = current <> ch],
    {k, StringLength[text]}];
  Append[items, StringTrim[current]]
];

(* the factor<k> values of a Julia string, as numbers *)
juliaFactors[text_String, k_Integer] := Module[{line, items},
  line = First[Select[StringSplit[text, "\n"],
    Function[l, StringStartsQ[l, "factor" <> ToString[k] <> " = ["]]]];
  items = splitTopLevel[StringTake[line, {StringPosition[line, "["][[1, 1]] + 1, -2}]];
  Table[juliaNumberToWolfram[item], {item, items}]
];

addTest[VerificationTest[
  JuliaString[Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 5],
    "Format" -> "Compatible"],
  ReadString[FileNameJoin[{mmaDir, "piN_operators.jl"}]],
  TestID -> "export-compatible-Hplus"]];

addTest[VerificationTest[
  JuliaString[Take[nPiOperators["two_000_G2+_1_3_N_P", "G2g"], 2],
    "Format" -> "Compatible"],
  ReadString[FileNameJoin[{mmaDir, "piN_operators_G2g_000.jl"}]],
  TestID -> "export-compatible-G2plus"]];

addTest[VerificationTest[
  Module[{file, result},
    file = FileNameJoin[{$TemporaryDirectory, "distillirrep_empty_test.jl"}];
    If[FileExistsQ[file], DeleteFile[file]];
    result = WriteJulia[file, {}];
    {result, FileExistsQ[file]}],
  {$Failed, False},
  {DistillIrrep::empty},
  TestID -> "export-empty"]];

addTest[VerificationTest[
  JuliaString[Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 1], "Format" -> "General",
    "HadronNames" -> {"N", "pi"}],
  StringJoin[
    "mom_N_1 = NTuple{3,Int}[(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0)]\n",
    "spin_N_1 = Int[1, 1, 1, 1]\n",
    "mom_pi_1 = NTuple{3,Int}[(1, 0, 0), (-1, 0, 0), (0, 1, 0), (0, -1, 0)]\n",
    "spin_pi_1 = Int[0, 0, 0, 0]\n",
    "factor1 = [complex(1, 0), complex(-1, 0), complex(0, -1), complex(0, 1)]\n",
    "momtable1 = NTuple{2,NTuple{3,Int}}[((-1, 0, 0), (1, 0, 0)), ",
    "((1, 0, 0), (-1, 0, 0)), ",
    "((0, -1, 0), (0, 1, 0)), ((0, 1, 0), (0, -1, 0))]\n",
    "row1 = Int[1, 2, 3, 4]\n"],
  TestID -> "export-general-format"]];

(* exported coefficients read back as numbers agree with the exact ones *)
addTest[VerificationTest[
  Module[{ops, synthetic, all},
    ops = Join[
      Table[Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
        "Irrep" -> {{1, 1, 1}, "K1", 1}, "Terms" -> t|>],
        {t, baselineRecord["two_111_K1_N_P"]["Terms"]}],
      Table[Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
        "Irrep" -> {{1, 1, 2}, "K1", 1}, "Terms" -> t|>],
        {t, baselineRecord["two_112_K1_N_P"]["Terms"]}]];
    synthetic = Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
      "Irrep" -> {{1, 2, 0}, "K1", 1},
      "Terms" -> <|{{{1, 2, 0}, 1/2}, {{0, 0, 0}, 0}} -> Cos[ArcTan[1/2]],
        {{{1, 2, 0}, -1/2}, {{0, 0, 0}, 0}} -> (1 + I) - Sqrt[2] + I Sin[ArcTan[2]]|>|>];
    all = Append[ops, synthetic];
    Max[Table[
      Module[{text, numbers},
        text = JuliaString[all, "Format" -> format];
        Max[Table[
          numbers = juliaFactors[text, k];
          Max[Abs[numbers - N[Values[OperatorTerms[all[[k]]]]]]],
          {k, Length[all]}]]],
      {format, {"Compatible", "General"}}]] < 10^-12],
  True,
  TestID -> "export-round-trip"]];


(* -------------------------------------------------------------------------- *)
(*  Task 6: one-hadron operators                                              *)
(* -------------------------------------------------------------------------- *)

(* OpTion's raw one-hadron output -> term tables (same reader as the package) *)
oneHadronBaseline[record_] := Table[
  DistillIrrep`Private`optionOneTerms[expression, record["Args"][[1]]],
  {expression, ToExpression[record["Raw"]]}];

addTest[VerificationTest[
  Select[
    Table[
      Module[{args, mine},
        args = record["Args"];
        mine = OneHadronOperators[args[[1]], oursIrrep[args[[2]]], args[[3]], args[[4]]];
        {record["Name"],
          Table[OperatorTerms[op], {op, mine}] === oneHadronBaseline[record]}],
      {record, Get[FileNameJoin[{baselineDir, "data", "one_hadron.wl"}]]}],
    Function[result, ! result[[2]]]],
  {},
  TestID -> "onehadron-vs-baseline"]];

addTest[VerificationTest[
  OneHadronOperators[{0, 0, 0}, "A1g", 1, 3],
  $Failed,
  {DistillIrrep::nd},
  TestID -> "onehadron-nd3"]];

addTest[VerificationTest[
  Module[{op},
    op = ProjectOneHadron[{0, 0, 0}, "T1u", 1, 1, 1, 0, "V", 0];
    OperatorTerms[op]],
  <|{{0, 0, 0}, {{"V", "x"}}} -> 1|>,
  TestID -> "onehadron-single-vector"]];


(* -------------------------------------------------------------------------- *)
(*  Task 7: fast mode                                                         *)
(* -------------------------------------------------------------------------- *)

(* rank of a list of term tables *)
tableRank[tables_List] := Module[{keys},
  If[tables === {}, Return[0]];
  keys = Union[Flatten[Table[Keys[t], {t, tables}], 1]];
  MatrixRank[Table[Lookup[t, Key[key], 0], {t, tables}, {key, keys}],
    ZeroTest -> Function[x, PossibleZeroQ[x]]]
];

(* momentum shell of a term table: the squared norms of the hadron momenta *)
shellOf[table_Association] :=
  Table[p . p, {p, First[Keys[table]][[All, 1]]}];

(* same span, and the same number of operators in every shell *)
sameContentQ[fast_List, compatible_List] :=
  Counts[Table[shellOf[t], {t, fast}]] === Counts[Table[shellOf[t], {t, compatible}]] &&
    tableRank[fast] === tableRank[compatible] === tableRank[Join[fast, compatible]];

addTest[VerificationTest[
  Select[
    Table[
      Module[{record, fast},
        record = baselineRecord[case["Name"]];
        fast = Apply[AllOperators, Join[allOperatorsArgs[record], {"Mode" -> "Fast"}]];
        {case["Name"], sameContentQ[Table[OperatorTerms[op], {op, fast}],
          record["Terms"]]}],
      {case, Select[baselineCases, Function[c, MemberQ[{"TwoHadronOperatorAll",
        "NHadronOperatorAll"}, c["Function"]]]]}],
    Function[result, ! result[[2]]]],
  {},
  TestID -> "fast-vs-compatible"]];

(* Hansen, Romero-Lopez, Sharpe, arXiv:2003.10974, Table 5, I = 3 (trivial  *)
(* under exchange of the three pions), copied from mhi's pipipi.py          *)
threePionTrivial = {
  {{{0, 0, 0}, {0, 0, 0}, {0, 0, 0}}, {"A1u"}},
  {{{0, 0, 1}, {0, 0, -1}, {0, 0, 0}}, {"A1u", "Eu"}},
  {{{0, 1, 1}, {0, -1, -1}, {0, 0, 0}}, {"A1u", "Eu", "T2u"}},
  {{{0, 1, 1}, {0, -1, 0}, {0, 0, -1}}, {"A1u", "Eu", "T2u", "T1g", "T2g"}},
  {{{1, 1, 1}, {-1, -1, -1}, {0, 0, 0}}, {"A1u", "T2u"}},
  {{{2, 0, 0}, {-1, 0, 0}, {-1, 0, 0}}, {"A1u", "Eu", "T1g"}},
  {{{1, 1, 1}, {-1, -1, 0}, {0, 0, -1}},
    {"A1u", "Eu", "T1u", "T2u", "T2u", "A2g", "Eg", "T1g", "T1g", "T2g"}},
  {{{2, 1, 0}, {-1, -1, -1}, {-1, 0, 1}},
    {"A1u", "A2u", "Eu", "Eu", "T1u", "T1u", "T1u", "T2u", "T2u", "T2u",
     "A1g", "A2g", "Eg", "Eg", "T1g", "T1g", "T1g", "T2g", "T2g", "T2g"}}};

(* block-diagonal join of the representations of several orbits *)
joinBlocks[blocks_List] := Module[{sizes, offsets, n},
  sizes = Table[Length[b], {b, blocks}];
  offsets = Prepend[Accumulate[sizes], 0];
  n = Total[sizes];
  SparseArray[
    Flatten[Table[
      Table[(rule[[1]] + offsets[[b]]) -> rule[[2]],
        {rule, Most[ArrayRules[SparseArray[blocks[[b]]]]]}],
      {b, Length[blocks]}], 1],
    {n, n}]
];

(* cubic irreps of the part symmetric under exchange of the three pions *)
threePionContent[config_] := Module[{orbits, keys, dLists, dJoined, index, sym, content},
  orbits = {}; keys = {};
  Do[
    If[! MemberQ[keys[[All, 1]], perm],
      With[{orbit = OrbitRepresentation[{0, 0, 0}, perm, piPiPi]},
        AppendTo[orbits, orbit]; keys = Join[keys, orbit[[1]]]]],
    {perm, Permutations[config]}];
  dLists = Table[orbit[[2]], {orbit, orbits}];
  dJoined = Table[joinBlocks[Table[dl[[g]], {dl, dLists}]], {g, Length[First[dLists]]}];
  index = AssociationThread[keys -> Range[Length[keys]]];
  (* symmetriser: average over the permutations of the hadrons *)
  sym = Sum[
    SparseArray[Table[
      {index[{Permute[keys[[j, 1]], perm], Permute[keys[[j, 2]], perm]}], j} -> 1/6,
      {j, Length[keys]}], {Length[keys], Length[keys]}],
    {perm, Permutations[{1, 2, 3}]}];
  content = {};
  Do[
    Module[{t},
      t = First[TransitionOperators["Oh", irrep, dJoined]];
      content = Join[content, ConstantArray[irrep, MatrixRank[Normal[sym . t]]]]],
    {irrep, {"A1g", "A1u", "A2g", "A2u", "Eg", "Eu", "T1g", "T1u", "T2g", "T2u"}}];
  Sort[content]
];

addTest[VerificationTest[
  Select[
    Table[{entry[[1]], threePionContent[entry[[1]]] === Sort[entry[[2]]]},
      {entry, threePionTrivial}],
    Function[result, ! result[[2]]]],
  {},
  TestID -> "fast-three-pion-table"]];


(* final review: invalid one-hadron input gives a message and $Failed *)
addTest[VerificationTest[
  {OneHadronOperators[{0, 0, 0}, "T1g", 4, 1, "Parallel" -> False],
    ProjectOneHadron[{0, 0, 0}, "T1g", 4, 1, 1, 0, "V", 0]},
  {$Failed, $Failed},
  {DistillIrrep::row, DistillIrrep::row},
  TestID -> "onehadron-bad-row"]];

addTest[VerificationTest[
  {OneHadronOperators[{0, 0, 0}, "X+", 1, 1, "Parallel" -> False],
    OneHadronOperators[{0, 0, 0}, "G1g", 1, 0, "Parallel" -> False]},
  {$Failed, $Failed},
  {DistillIrrep::irrep, DistillIrrep::irrep},
  TestID -> "onehadron-bad-irrep"]];

(* final review: one-hadron operators are not exported (message, no output) *)
addTest[VerificationTest[
  JuliaString[{ProjectOneHadron[{0, 0, 0}, "T1u", 1, 1, 1, 0, "V", 0]},
    "Format" -> "General"],
  $Failed,
  {DistillIrrep::format},
  TestID -> "export-one-hadron-refused"]];


(* operators of different hadrons in one list: refused, names would be wrong *)
addTest[VerificationTest[
  Module[{nPiOp, piPiOp},
    nPiOp = First[nPiOperators["two_000_H+_1_4_N_P", "Hg"]];
    piPiOp = First[AllOperators[{0, 0, 0}, "A1g", 1, 1, piPi, "Parallel" -> False]];
    JuliaString[{nPiOp, piPiOp}, "Format" -> "General"]],
  $Failed,
  {DistillIrrep::mixed},
  TestID -> "export-mixed-hadrons"]];

(* fast mode: parallel and serial give the same operators *)
addTest[VerificationTest[
  Module[{serial, parallel},
    serial = AllOperators[{0, 0, 1}, "G1", 1, 4, nPi, "Mode" -> "Fast",
      "Parallel" -> False];
    parallel = AllOperators[{0, 0, 1}, "G1", 1, 4, nPi, "Mode" -> "Fast",
      "Parallel" -> True];
    {Length[serial] > 0, serial === parallel}],
  {True, True},
  TestID -> "fast-parallel-same"]];

(* one hadron: parallel and serial give the same operators *)
addTest[VerificationTest[
  Module[{serial, parallel},
    serial = OneHadronOperators[{0, 0, 0}, "T1g", 1, 1, "Parallel" -> False];
    parallel = OneHadronOperators[{0, 0, 0}, "T1g", 1, 1, "Parallel" -> True];
    {Length[serial] > 0, serial === parallel}],
  {True, True},
  TestID -> "onehadron-parallel-same"]];

(* the package is loaded again in the main kernel (after a change): subkernels must    *)
(* load it again too; here a subkernel definition is spoiled to make old code visible *)
addTest[VerificationTest[
  Module[{serial, parallel},
    AllOperators[{0, 0, 1}, "E2", 1, 4, piPi, "Parallel" -> True];
    ParallelEvaluate[ClearAll[DistillIrrep`Private`rawProjection];
      DistillIrrep`Private`rawProjection[___] := 0];
    Get[FileNameJoin[{testDir, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];
    serial = AllOperators[{0, 0, 1}, "E2", 1, 4, piPi, "Parallel" -> False];
    parallel = AllOperators[{0, 0, 1}, "E2", 1, 4, piPi, "Parallel" -> True];
    serial === parallel],
  True,
  TestID -> "parallel-reload"]];


(* MaxMomSq bounds |p|^2: 2 allows (1,1,0) but not (1,1,1) *)
addTest[VerificationTest[
  Module[{ops},
    ops = AllOperators[{0, 0, 0}, "A1g", 1, 2, piPi, "Parallel" -> False];
    Union[Table[shellOf[OperatorTerms[op]], {op, ops}]]],
  {{0, 0}, {1, 1}, {2, 2}},
  TestID -> "all-MaxMomSq"]];


(* -------------------------------------------------------------------------- *)
(*  Task 8: display                                                           *)
(* -------------------------------------------------------------------------- *)

addTest[VerificationTest[
  Module[{op, before, form},
    op = First[nPiOperators["two_000_H+_1_4_N_P", "Hg"]];
    before = OperatorTerms[op];
    form = OperatorForm[op];
    {Head[form], FreeQ[form, Subscript["e", __]], OperatorTerms[op] === before}],
  {TraditionalForm, True, True},
  TestID -> "display-data-unchanged"]];

(* native output: a sum with one product of fields per term, momenta as arguments *)
addTest[VerificationTest[
  Module[{op, expression},
    op = First[nPiOperators["two_000_H+_1_4_N_P", "Hg"]];
    expression = ReleaseHold[First[OperatorForm[op]]];
    {Head[expression], Length[expression], ! FreeQ[expression, -1]}],
  {Plus, 4, True},
  TestID -> "display-grouped"]];

(* an operator with one term shows that term alone, without a sum around it *)
addTest[VerificationTest[
  Module[{op},
    op = First[AllOperators[{0, 0, 0}, "Hu", 1, 1, piDelta, "Parallel" -> False]];
    {Length[OperatorTerms[op]], FreeQ[First[OperatorForm[op]], Plus]}],
  {1, True},
  TestID -> "display-one-term"]];


addTest[VerificationTest[
  Module[{op},
    op = ProjectOneHadron[{0, 0, 0}, "T1u", 1, 1, 1, 0, "V", 0];
    Head[OperatorForm[op]] =!= OperatorForm],
  True,
  TestID -> "display-one-hadron"]];


(* -------------------------------------------------------------------------- *)
(*  Export "Vector": per irrep one named tuple of vectors (one per field)      *)
(* -------------------------------------------------------------------------- *)

(* value of one field of operator op in a format, e.g. "mom_N" in "General" *)
fieldValue[op_, field_String, format_String] := Module[{lines},
  lines = StringSplit[JuliaString[{op}, "Format" -> format,
    "HadronNames" -> {"N", "pi"}], "\n"];
  First[Flatten[
    StringCases[lines, RegularExpression["^" <> field <> "_?1 = (.*)$"] -> "$1"]]]
];

(* Julia literal of the integer complex number re + im i (as the Vector export) *)
gaussianLiteral[re_Integer, im_Integer] := Which[
  im == 0, ToString[re],
  re == 0, ToString[im] <> "im",
  True, ToString[re] <> If[im < 0, " - ", " + "] <> ToString[Abs[im]] <> "im"];

(* the production factors "[complex(1, 0), ...]" as Complex{Int}[1, ...] *)
gaussianVector[compatible_String] := "Complex{Int}[" <> StringRiffle[
  StringCases[compatible,
    "complex(" ~~ re : Shortest[__] ~~ ", " ~~ im : Shortest[__] ~~ ")" :>
      gaussianLiteral[ToExpression[re], ToExpression[im]]], ", "] <> "]";

(* one vector per field, over the operators: all momenta, no spin of the pion, factors; *)
(* no momtable and row; spins as in the production files (12 = +1/2, -12 = -1/2)      *)
addTest[VerificationTest[
  Module[{ops, text},
    ops = Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 2];
    text = JuliaString[ops, "Format" -> "Vector", "HadronNames" -> {"N", "pi"}];
    text === StringJoin["N_pi_Hg_000 = (\n",
      Table[
        {"    ", field, " = [\n",
          Table["        " <> Which[
              field === "spin_N", fieldValue[op, field, "Compatible"],
              field === "factor", gaussianVector[fieldValue[op, field, "Compatible"]],
              True, fieldValue[op, field, "General"]] <> ",\n", {op, ops}],
          "    ],\n"},
        {field, {"mom_N", "spin_N", "mom_pi", "factor"}}],
      ")\n"]],
  True,
  TestID -> "export-vector-content"]];

(* spin codes: m = 3/2 -> 32, -3/2 -> -32 (never confused with an integer m) *)
addTest[VerificationTest[
  Module[{op},
    op = Operator[<|"Hadrons" -> {{"Delta", 3/2, 1}, {"pi", 0, -1}},
      "Irrep" -> {{0, 0, 0}, "Hg", 1},
      "Terms" -> <|{{{0, 0, 1}, 3/2}, {{0, 0, -1}, 0}} -> 1,
        {{{0, 0, -1}, -3/2}, {{0, 0, 1}, 0}} -> -1|>|>];
    StringContainsQ[JuliaString[{op}, "Format" -> "Vector"],
      "    spin_Delta = [\n        Int[32, -32],\n    ],\n"]],
  True,
  TestID -> "export-vector-spin-code"]];

(* written files start with a do-not-edit line (as DistillWick), then the source *)
addTest[VerificationTest[
  Module[{file, ops, lines, result},
    file = FileNameJoin[{$TemporaryDirectory, "distillirrep_header_test.jl"}];
    If[FileExistsQ[file], DeleteFile[file]];
    ops = Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 2];
    result = Table[
      WriteJulia[file, ops, "Format" -> format];
      lines = StringSplit[ReadString[file], "\n", 3];
      {StringMatchQ[lines[[1]], RegularExpression[
          "# Generated by DistillIrrep on \\d{4}-\\d{2}-\\d{2}\\. Do not edit\\."]],
        lines[[2]] === "", lines[[3]] === JuliaString[ops, "Format" -> format]},
      {format, {"Compatible", "General", "Vector"}}];
    DeleteFile[file];
    result],
  ConstantArray[{True, True, True}, 3],
  TestID -> "export-write-header"]];

(* coefficients as Julia complex literals: 1, -1im, 1 - 1im; typed vector *)
addTest[VerificationTest[
  {StringContainsQ[JuliaString[Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 1],
      "Format" -> "Vector"], "    factor = [\n        Complex{Int}[1, -1, -1im, 1im],\n"],
    StringContainsQ[JuliaString[Take[nPiOperators["two_000_G2+_1_3_N_P", "G2g"], 1],
      "Format" -> "Vector"], "Complex{Int}[1 - 1im, -1 - 1im, 1im, 1im, "]},
  {True, True},
  TestID -> "export-vector-complex"]];

(* the numbers of the factor vector of a one-operator Vector export *)
vectorFactors[text_String] := Module[{line, inner},
  line = First[StringCases[text,
    "    factor = [\n        " ~~ Shortest[x__] ~~ ",\n    ]" :> x]];
  inner = StringTake[line, {StringPosition[line, "["][[1, 1]] + 1, -2}];
  Table[
    juliaNumberToWolfram[StringReplace[StringReplace[item, "*im" -> "*I"], "im" -> "*I"]],
    {item, splitTopLevel[inner]}]
];

(* irrational and complex coefficients survive the Vector export (exact and float) *)
addTest[VerificationTest[
  Module[{ops, synthetic},
    ops = Table[Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
        "Irrep" -> {{1, 1, 1}, "K1", 1}, "Terms" -> t|>],
      {t, baselineRecord["two_111_K1_N_P"]["Terms"]}];
    synthetic = Operator[<|"Hadrons" -> {{"N", 1/2, 1}, {"pi", 0, -1}},
      "Irrep" -> {{1, 2, 0}, "K1", 1},
      "Terms" -> <|{{{1, 2, 0}, 1/2}, {{0, 0, 0}, 0}} -> Cos[ArcTan[1/2]],
        {{{1, 2, 0}, -1/2}, {{0, 0, 0}, 0}} -> (1 + I) - Sqrt[2] + I Sin[ArcTan[2]]|>|>];
    Max[Table[
      Max[Abs[vectorFactors[JuliaString[{op}, "Format" -> "Vector", "Exact" -> exact]] -
        N[Values[OperatorTerms[op]]]]],
      {op, Append[ops, synthetic]}, {exact, {True, False}}]] < 10^-12],
  True,
  TestID -> "export-vector-round-trip"]];

(* automatic names: hadrons, irrep, total momentum (- -> m), row *)
addTest[VerificationTest[
  Module[{op, moved},
    op = First[nPiOperators["two_000_G2+_1_3_N_P", "G2g"]];
    moved = Operator[Append[First[op], "Irrep" -> {{0, 0, -1}, "G1", 2}]];
    {StringTake[JuliaString[{op}, "Format" -> "Vector"], 17],
      StringTake[JuliaString[{moved}, "Format" -> "Vector"], 22]}],
  {"N_pi_G2g_000 = (\n", "N_pi_G1_00m1_row2 = (\n"},
  TestID -> "export-vector-name-auto"]];

addTest[VerificationTest[
  StringTake[JuliaString[Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 1],
    "Format" -> "Vector", "Name" -> "piN_Hg_000"], 15],
  "piN_Hg_000 = (\n",
  TestID -> "export-vector-name-given"]];

(* "Vector" is the default format *)
addTest[VerificationTest[
  Module[{ops},
    ops = Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 2];
    JuliaString[ops] === JuliaString[ops, "Format" -> "Vector"]],
  True,
  TestID -> "export-default-vector"]];

(* Greek names are valid Julia identifiers: pi_Delta_Hu_000 written with Greek letters *)
addTest[VerificationTest[
  Module[{ops},
    ops = AllOperators[{0, 0, 0}, "Hu", 1, 1,
      {{"\[Pi]", "0-"}, {"\[CapitalDelta]", "3/2+"}}, "Parallel" -> False];
    StringSplit[JuliaString[Take[ops, 1], "Format" -> "Vector"], "\n"][[{1, 2}]]],
  {"\[Pi]_\[CapitalDelta]_Hu_000 = (", "    mom_\[Pi] = ["},
  TestID -> "export-vector-name-greek"]];

addTest[VerificationTest[
  Module[{file, result},
    file = FileNameJoin[{$TemporaryDirectory, "distillirrep_bad_name_test.jl"}];
    If[FileExistsQ[file], DeleteFile[file]];
    result = WriteJulia[file, Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 1],
      "Format" -> "Vector", "Name" -> "1piN"];
    {result, FileExistsQ[file]}],
  {$Failed, False},
  {DistillIrrep::name},
  TestID -> "export-vector-bad-name"]];

(* one name per file: operators of different irreps are refused *)
addTest[VerificationTest[
  JuliaString[{First[nPiOperators["two_000_H+_1_4_N_P", "Hg"]],
    First[nPiOperators["two_000_G2+_1_3_N_P", "G2g"]]}, "Format" -> "Vector"],
  $Failed,
  {DistillIrrep::irreps},
  TestID -> "export-vector-mixed-irreps"]];

addTest[VerificationTest[
  JuliaString[Take[nPiOperators["two_000_H+_1_4_N_P", "Hg"], 1],
    "Format" -> "Compatible", "Name" -> "piN"],
  $Failed,
  {DistillIrrep::nameformat},
  TestID -> "export-name-needs-vector"]];


(* -------------------------------------------------------------------------- *)
(*  Spin 3/2 hadrons (D = 3/2+, E = 3/2-): no OpTion reference, so the counts  *)
(*  are checked with the character formula                                    *)
(* -------------------------------------------------------------------------- *)

addTest[VerificationTest[
  {HadronSpec[{"Delta", "3/2+"}], HadronSpec[{"Dstar", "3/2-"}]},
  {{"Delta", 3/2, 1}, {"Dstar", 3/2, -1}},
  TestID -> "spin32-letters"]];

(* hadrons are {name, J^P}; the name is only a label: Lambda pi = N pi *)
addTest[VerificationTest[
  Map[OperatorTerms, AllOperators[{0, 0, 0}, "Hg", 1, 2,
    {{"Lambda", "1/2+"}, {"pi", "0-"}}, "Parallel" -> False]] ===
    Map[OperatorTerms, AllOperators[{0, 0, 0}, "Hg", 1, 2, nPi, "Parallel" -> False]],
  True,
  TestID -> "names-label-only"]];

(* the name is kept for display and export *)
addTest[VerificationTest[
  First[First[AllOperators[{0, 0, 0}, "Hg", 1, 1, {{"Lambda", "1/2+"}, {"pi", "0-"}},
    "Parallel" -> False]]]["Hadrons"],
  {{"Lambda", 1/2, 1}, {"pi", 0, -1}},
  TestID -> "names-kept"]];

(* OpTion's letters and "+" / "-" irreps are not accepted *)
addTest[VerificationTest[
  {AllOperators[{0, 0, 0}, "Hg", 1, 1, {"N"}, "Parallel" -> False],
    HadronSpec[{"N", "1/2"}]},
  {$Failed, $Failed},
  {DistillIrrep::hadron, DistillIrrep::hadron},
  TestID -> "names-old-hadron"]];

addTest[VerificationTest[
  {AllOperators[{0, 0, 0}, "H+", 1, 1, nPi, "Parallel" -> False],
    OneHadronOperators[{0, 0, 0}, "T1-", 1, 0]},
  {$Failed, $Failed},
  {DistillIrrep::irrep, DistillIrrep::irrep},
  TestID -> "names-old-irrep"]];

(* a Delta at rest is Hg (once) and nothing else *)
addTest[VerificationTest[
  Table[{irrep, Length[AllOperators[{0, 0, 0}, irrep, 1, 0, delta, "Parallel" -> False]]},
    {irrep, {"G1g", "G2g", "Hg", "G1u", "G2u", "Hu"}}],
  {{"G1g", 0}, {"G2g", 0}, {"Hg", 1}, {"G1u", 0}, {"G2u", 0}, {"Hu", 0}},
  TestID -> "spin32-single-delta"]];

(* character of spin j for a rotation by omega (double cover: omega in [0, 4 Pi)); *)
(* at sin(omega/2) = 0 the limit (2j+1) cos((2j+1) omega/2) / cos(omega/2)         *)
spinCharacter[j_, omega_] := If[PossibleZeroQ[Sin[omega/2]],
  (2 j + 1) Cos[(2 j + 1) omega/2] / Cos[omega/2],
  Sin[(2 j + 1) omega/2] / Sin[omega/2]];

(* number of pi Delta operators at P = 0 in irrep with |p|^2 = n, from the        *)
(* characters: (1/|G|) sum_g conj(chi_irrep(g)) chi(g), with chi(g) = number of   *)
(* momenta p_Delta of the shell fixed by g, times chi_3/2(g), times              *)
(* eta_pi eta_Delta = -1 for the elements with parity                            *)
piDeltaCount[irrep_String, n_Integer] := Module[
  {group, elements, angles, shell, base, eta, total},
  group = LittleGroup[{0, 0, 0}, True];
  elements = LittleGroupElements[group];
  angles = CubicGroupElements["OhD"]["Angle"];
  shell = Select[Tuples[Range[-2, 2], 3], Function[p, p . p == n]];
  base = StringDrop[irrep, -1];
  eta = If[StringTake[irrep, -1] === "g", 1, -1];
  total = Sum[
    Conjugate[Tr[IrrepMatrix[group, base, 0, i]]] *
      Count[shell, p_ /; RotationOf["OhD", i] . p == p] spinCharacter[3/2, angles[[i]]],
    {i, elements["+"]}] +
    Sum[
      Conjugate[eta Tr[IrrepMatrix[group, base, 1, i]]] *
        Count[shell, p_ /; -RotationOf["OhD", i] . p == p] *
        (-1) spinCharacter[3/2, angles[[i]]],
      {i, elements["-"]}];
  FullSimplify[total / (Length[elements["+"]] + Length[elements["-"]])]
];

(* pi Delta at rest, |p|^2 <= 4: operators per shell from the compatible and the *)
(* fast mode equal the character count; the two modes span the same space        *)
addTest[VerificationTest[
  Select[
    Table[
      Module[{compatible, fast, expected, counts},
        compatible = Table[OperatorTerms[op],
          {op, AllOperators[{0, 0, 0}, irrep, 1, 4, piDelta]}];
        fast = Table[OperatorTerms[op],
          {op, AllOperators[{0, 0, 0}, irrep, 1, 4, piDelta, "Mode" -> "Fast"]}];
        expected = Table[piDeltaCount[irrep, n], {n, 0, 4}];
        counts = Table[Count[Table[shellOf[t][[1]], {t, compatible}], n], {n, 0, 4}];
        {irrep, expected, counts, sameContentQ[fast, compatible]}],
      {irrep, {"G1g", "G2g", "Hg", "G1u", "G2u", "Hu"}}],
    Function[row, row[[2]] =!= row[[3]] || ! row[[4]]]],
  {},
  TestID -> "spin32-pi-delta-counts"]];

(* pi Delta in the moving frame P = (0,0,1), |p|^2 <= 2: operators per shell     *)
(* {|p_pi|^2, |p_Delta|^2} as given by mhi (W. Detmold et al.; 2026-12-12:       *)
(* 1 G1 + 1 G2 for {0,1} and {1,0}, 4 G1 + 4 G2 for {1,2} and {2,1}), both modes *)
addTest[VerificationTest[
  Table[
    {irrep, mode,
      KeySort[Counts[Table[shellOf[OperatorTerms[op]],
        {op, AllOperators[{0, 0, 1}, irrep, 1, 2, piDelta, "Mode" -> mode]}]]]},
    {irrep, {"G1", "G2"}}, {mode, {"Compatible", "Fast"}}],
  Table[{irrep, mode, <|{0, 1} -> 1, {1, 0} -> 1, {1, 2} -> 4, {2, 1} -> 4|>},
    {irrep, {"G1", "G2"}}, {mode, {"Compatible", "Fast"}}],
  TestID -> "spin32-pi-delta-moving-mhi"]];

(* operator by operator against mhi: at rest, |p|^2 = 1, every irrep, all rows, our
   operators span the same space as mhi's (data in baseline/mhi_pidelta_p1.wl, in our
   spin basis). The same span, not the same basis: both programs may choose any basis. *)
mhiPiDelta = Get[FileNameJoin[{baselineDir, "mhi_pidelta_p1.wl"}]];

(* our pi Delta operators at rest with |p_pi|^2 = 1, all rows of one irrep, as
   associations {p_pi, p_Delta, m} -> coefficient *)
ourPiDeltaShell1[irrep_] := Module[{group, rows, ops},
  group = LittleGroup[{0, 0, 0}, True];
  rows = IrrepDimension[group, StringDrop[irrep, -1]];
  ops = Flatten[Table[
    AllOperators[{0, 0, 0}, irrep, row, 1, piDelta, "Parallel" -> False],
    {row, rows}]];
  ops = Select[ops, Function[op,
    Module[{p = First[Keys[OperatorTerms[op]]][[1, 1]]}, p . p == 1]]];
  Table[
    Association[Table[
      {term[[1, 1, 1]], term[[1, 2, 1]], term[[1, 2, 2]]} -> term[[2]],
      {term, Normal[OperatorTerms[op]]}]],
    {op, ops}]
];

(* matrix rank of a list of associations over the given keys *)
spanRank[vectors_, keys_] := If[vectors === {}, 0,
  MatrixRank[N[Table[Lookup[vector, keys, 0], {vector, vectors}]],
    Tolerance -> 10^-8]];

addTest[VerificationTest[
  Table[
    Module[{ours, theirs, keys},
      ours = ourPiDeltaShell1[irrep];
      theirs = Lookup[KeyMap[oursIrrep, Association[mhiPiDelta]], irrep];
      keys = Union[Flatten[Map[Keys, Join[ours, theirs]], 1]];
      {spanRank[ours, keys], spanRank[theirs, keys],
        spanRank[Join[ours, theirs], keys]}],
    {irrep, {"G1g", "G2g", "Hg", "G1u", "G2u", "Hu"}}],
  {{2, 2, 2}, {2, 2, 2}, {8, 8, 8}, {2, 2, 2}, {2, 2, 2}, {8, 8, 8}},
  TestID -> "spin32-pi-delta-mhi-span"]];

(* pi N in moving frames against mhi, operator by operator: our operators (all rows) span
   the same space as mhi's, for every frame and irrep of the OpTion baseline with
   operators (data in baseline/mhi_piN_moving.wl, in our spin basis). *)
mhiPiNMoving = Get[FileNameJoin[{baselineDir, "mhi_piN_moving.wl"}]];

(* our pi N operators, all rows of one irrep, as {p_N, p_pi, m} -> coefficient *)
ourPiNVectors[ptot_, irrep_] := Module[{group, ops},
  group = LittleGroup[ptot, True];
  ops = Flatten[Table[AllOperators[ptot, irrep, row, 4, nPi],
    {row, IrrepDimension[group, irrep]}]];
  Table[
    Association[Table[
      {term[[1, 1, 1]], term[[1, 2, 1]], term[[1, 1, 2]]} -> term[[2]],
      {term, Normal[OperatorTerms[op]]}]],
    {op, ops}]
];

(* rank of unit-normalised vectors (mhi's coefficients can be small) *)
unitRank[vectors_, keys_] := If[vectors === {}, 0,
  MatrixRank[Table[Normalize[N[Lookup[vector, keys, 0]]], {vector, vectors}],
    Tolerance -> 10^-8]];

addTest[VerificationTest[
  Flatten[Table[
    Table[
      Module[{ours, theirs, keys},
        ours = ourPiNVectors[ptot, irrep];
        theirs = mhiPiNMoving[ptot][irrep];
        keys = Union[Flatten[Map[Keys, Join[ours, theirs]], 1]];
        {ptot, irrep, unitRank[ours, keys], unitRank[theirs, keys],
          unitRank[Join[ours, theirs], keys]}],
      {irrep, Keys[mhiPiNMoving[ptot]]}],
    {ptot, Keys[mhiPiNMoving]}], 1],
  {{{0, 0, 1}, "G1", 24, 24, 24}, {{0, 0, 1}, "G2", 16, 16, 16},
    {{0, 1, 1}, "G1", 32, 32, 32}, {{1, 1, 1}, "G1", 20, 20, 20},
    {{1, 1, 1}, "K1", 4, 4, 4}, {{1, 2, 0}, "K1", 8, 8, 8},
    {{1, 1, 2}, "K1", 6, 6, 6}},
  TestID -> "piN-moving-mhi-span"]];


(* -------------------------------------------------------------------------- *)
(*  Partial waves (J, l, S) in the irreps of the little group                 *)
(* -------------------------------------------------------------------------- *)

(* the waves of one irrep as a sorted list {{J, l, S}, multiplicity} *)
wavesOf[pw_, irrep_] := Sort[Normal[pw[irrep]["Waves"]]];

(* pi N at rest, l <= 3: Bulava et al. 2022, Table 1, corrected (Hg has no (5/2, 2), *)
(* the (5/2, 2) row is G2u), plus the F waves *)
addTest[VerificationTest[
  Module[{pw},
    pw = PartialWaves[{0, 0, 0}, nPi, 3];
    {Keys[pw], Map[Function[k, pw[k]["Dimension"]], Keys[pw]],
      Map[Function[k, wavesOf[pw, k]], Keys[pw]]}],
  {{"G1g", "G1u", "G2g", "G2u", "Hg", "Hu"}, {2, 2, 2, 2, 4, 4},
    {{{1/2, 1, 1/2} -> 1, {7/2, 3, 1/2} -> 1},
     {{1/2, 0, 1/2} -> 1},
     {{5/2, 3, 1/2} -> 1, {7/2, 3, 1/2} -> 1},
     {{5/2, 2, 1/2} -> 1},
     {{3/2, 1, 1/2} -> 1, {5/2, 3, 1/2} -> 1, {7/2, 3, 1/2} -> 1},
     {{3/2, 2, 1/2} -> 1, {5/2, 2, 1/2} -> 1}}},
  TestID -> "partial-waves-piN-rest"]];

(* pi N in the moving frames of Bulava et al. 2022: their l <= 2 entries, plus F waves *)
addTest[VerificationTest[
  Table[
    Module[{pw},
      pw = PartialWaves[ptot, nPi, 3];
      Map[Function[k, k -> Map[Function[w, w[[1, 1 ;; 2]] -> w[[2]]], wavesOf[pw, k]]],
        Keys[pw]]],
    {ptot, {{0, 0, 1}, {0, 1, 1}, {1, 1, 1}}}],
  {{"G1" -> {{1/2, 0} -> 1, {1/2, 1} -> 1, {3/2, 1} -> 1, {3/2, 2} -> 1,
       {5/2, 2} -> 1, {5/2, 3} -> 1, {7/2, 3} -> 2},
    "G2" -> {{3/2, 1} -> 1, {3/2, 2} -> 1, {5/2, 2} -> 2, {5/2, 3} -> 2,
       {7/2, 3} -> 2}},
   {"G1" -> {{1/2, 0} -> 1, {1/2, 1} -> 1, {3/2, 1} -> 2, {3/2, 2} -> 2,
       {5/2, 2} -> 3, {5/2, 3} -> 3, {7/2, 3} -> 4}},
   {"G1" -> {{1/2, 0} -> 1, {1/2, 1} -> 1, {3/2, 1} -> 1, {3/2, 2} -> 1,
       {5/2, 2} -> 2, {5/2, 3} -> 2, {7/2, 3} -> 3},
    "K1" -> {{3/2, 1} -> 1, {3/2, 2} -> 1, {5/2, 2} -> 1, {5/2, 3} -> 1,
       {7/2, 3} -> 1},
    "K2" -> {{3/2, 1} -> 1, {3/2, 2} -> 1, {5/2, 2} -> 1, {5/2, 3} -> 1,
       {7/2, 3} -> 1}}},
  TestID -> "partial-waves-piN-moving"]];

(* control: a scalar instead of the pion flips the parity, so S waves move to G1g *)
addTest[VerificationTest[
  Module[{pw},
    pw = PartialWaves[{0, 0, 0}, nSigma, 1];
    {wavesOf[pw, "G1g"], wavesOf[pw, "G1u"]}],
  {{{1/2, 0, 1/2} -> 1}, {{1/2, 1, 1/2} -> 1}},
  TestID -> "partial-waves-parity-control"]];

(* every state is counted once: sum over irreps of multiplicity x dimension equals *)
(* the number of states sum (2J + 1), here for pi Delta (S = 3/2) and rho pi (S = 1) *)
addTest[VerificationTest[
  Table[
    Module[{pw, counted, states},
      pw = PartialWaves[First[c], Last[c], 2];
      counted = Total[Map[Function[k,
        pw[k]["Dimension"] Total[Values[pw[k]["Waves"]]]], Keys[pw]]];
      states = Total[Map[Function[w, 2 w[[1]] + 1],
        DeleteDuplicates[Flatten[Map[Function[k, Keys[pw[k]["Waves"]]], Keys[pw]], 1]]]];
      counted == states],
    {c, {{{0, 0, 0}, deltaPi}, {{0, 1, 1}, deltaPi}, {{1, 2, 0}, deltaPi},
      {{0, 0, 1}, rhoPi}, {{1, 1, 1}, rhoPi}}}],
  {True, True, True, True, True},
  TestID -> "partial-waves-state-count"]];


(* -------------------------------------------------------------------------- *)
(*  Partial-wave method at rest (OpTion's PartialWaveOperatorProjected)       *)
(* -------------------------------------------------------------------------- *)

(* OpTion's arguments {rep, row, p, J, L, S, s1, parity1, s2, parity2} -> ours; *)
(* the irrep gets the parity eta1 eta2 (-1)^L                                   *)
partialWaveCall[args_List] := Module[{eta},
  eta = If[args[[8]] === "+", 1, -1] If[args[[10]] === "+", 1, -1] (-1)^args[[5]];
  PartialWaveOperator[args[[1]] <> If[eta === 1, "g", "u"], args[[2]], args[[3]],
    {args[[4]], args[[5]], args[[6]]},
    {{"h1", ToString[args[[7]], InputForm] <> args[[8]]},
      {"h2", ToString[args[[9]], InputForm] <> args[[10]]}}]
];

addTest[VerificationTest[
  Table[
    Module[{record},
      record = baselineRecord[case["Name"]];
      SameOperatorQ[partialWaveCall[record["Args"]], record["Terms"]]],
    {case, casesPartialWave}],
  ConstantArray[True, Length[casesPartialWave]],
  TestID -> "pw-method-option"]];

(* control: a wrong J must not match OpTion's P wave *)
addTest[VerificationTest[
  SameOperatorQ[
    PartialWaveOperator["Hg", 1, {0, 1, 1}, {5/2, 3, 1/2}, nPi],
    baselineRecord["pw_N_P_H_011_J32_L1"]["Terms"]],
  False,
  TestID -> "pw-method-control"]];

(* the parity eta1 eta2 (-1)^L differs from the irrep's: no operator *)
addTest[VerificationTest[
  OperatorTerms[PartialWaveOperator["Hu", 1, {0, 1, 1}, {3/2, 1, 1/2}, nPi]],
  <||>,
  TestID -> "pw-method-parity"]];

addTest[VerificationTest[
  {PartialWaveOperator["Hg", 1, {0, 1, 1}, {7/2, 3, 1/2}, nPi],
    PartialWaveOperator["Hg", 1, {0, 1, 1}, {3/2, 3, 1/2}, nPi]},
  {$Failed, $Failed},
  {DistillIrrep::pwsub, DistillIrrep::pwave},
  TestID -> "pw-method-errors"]];

(* the P and F waves on the shell |p|^2 = 2 are combinations of the projection *)
(* operators (F-wave note, 2026-11-22: O1 = -B + C, O3 = 5A + 4B + C)           *)
addTest[VerificationTest[
  Module[{basis, waves, coefficients, rebuilt},
    basis = AllOperators[{0, 0, 0}, "Hg", 1, 2, nPi];
    waves = {PartialWaveOperator["Hg", 1, {0, 1, 1}, {3/2, 1, 1/2}, nPi],
      PartialWaveOperator["Hg", 1, {0, 1, 1}, {5/2, 3, 1/2}, nPi]};
    coefficients = Table[ExpandInBasis[wave, basis], {wave, waves}];
    rebuilt = Table[
      Fold[OperatorPlus,
        Table[OperatorScale[basis[[k]], c[[k]]], {k, Length[basis]}]],
      {c, coefficients}];
    {Table[SameOperatorQ[rebuilt[[k]], waves[[k]]], {k, 2}], MatrixRank[coefficients]}],
  {{True, True}, 2},
  TestID -> "expand-in-basis-waves"]];

(* control: a P wave on the shell |p|^2 = 3 is not in the span of |p|^2 <= 2 *)
addTest[VerificationTest[
  ExpandInBasis[
    PartialWaveOperator["Hg", 1, {1, 1, 1}, {3/2, 1, 1/2}, nPi],
    AllOperators[{0, 0, 0}, "Hg", 1, 2, nPi]],
  $Failed,
  {DistillIrrep::span},
  TestID -> "expand-in-basis-outside"]];


(* -------------------------------------------------------------------------- *)
(*  Every row of every irrep, against OpTion and mhi                          *)
(* -------------------------------------------------------------------------- *)

rowsRecords[file_String] := Get[FileNameJoin[{dataDir, file <> ".wl"}]];

(* names of the records for which the check gives False *)
failedNames[check_, records_List] := Select[records,
  Function[r, ! TrueQ[check[r]]]][[All, "Name"]];

addTest[VerificationTest[
  failedNames[
    Function[r, sameListQ[Apply[AllOperators, allOperatorsArgs[r]], r["Terms"]]],
    Join[rowsRecords["rows_two"], rowsRecords["rows_three"]]],
  {},
  TestID -> "rows-all-vs-baseline"]];

addTest[VerificationTest[
  failedNames[
    Function[r,
      Module[{args, ops},
        args = r["Args"];
        ops = OneHadronOperators[args[[1]], oursIrrep[args[[2]]], args[[3]], args[[4]]];
        Table[OperatorTerms[op], {op, ops}] === oneHadronBaseline[r]]],
    rowsRecords["rows_one"]],
  {},
  TestID -> "rows-onehadron-vs-baseline"]];

addTest[VerificationTest[
  failedNames[
    Function[r, SameOperatorQ[partialWaveCall[r["Args"]], r["Terms"]]],
    rowsRecords["rows_partial_wave"]],
  {},
  TestID -> "rows-partial-wave-vs-baseline"]];

(* control: our row 2 must not match OpTion's row 3 *)
addTest[VerificationTest[
  Table[
    sameListQ[AllOperators[{0, 0, 0}, "Hg", 2, 4, nPi],
      baselineRecord["rows_two_000_H+_" <> ToString[row] <> "_2_N_P"]["Terms"]],
    {row, {2, 3}}],
  {True, False},
  TestID -> "rows-control"]];

(* mhi's operators, one row at a time (data in baseline/mhi_rows.wl, in our spin and  *)
(* row bases): our operators of each row span the same space as mhi's of that row     *)
mhiRows = Get[FileNameJoin[{baselineDir, "mhi_rows.wl"}]];

(* system in the data file -> {hadrons, MaxMomSq} *)
mhiSystems = <|"piN" -> {nPi, 4}, "pipi" -> {piPi, 4}, "rhopi" -> {rhoPi, 2},
  "Deltapi" -> {{{"Delta", "3/2+"}, {"pi", "0-"}}, 2}|>;

(* our operators of one row as {p_1, p_2, spin component of hadron 1} -> coefficient *)
ourRowVectors[{system_, ptot_, irrep_, row_}] := Module[{hadrons, maxMomSq},
  {hadrons, maxMomSq} = mhiSystems[system];
  Table[
    Association[Table[
      {term[[1, 1, 1]], term[[1, 2, 1]], term[[1, 1, 2]]} -> term[[2]],
      {term, Normal[OperatorTerms[op]]}]],
    {op, AllOperators[ptot, irrep, row, maxMomSq, hadrons]}]
];

(* ranks of our operators, of mhi's, and of both together *)
rowRanks[ours_List, theirs_List] := Module[{keys},
  keys = Union[Flatten[Map[Keys, Join[ours, theirs]], 1]];
  {unitRank[ours, keys], unitRank[theirs, keys], unitRank[Join[ours, theirs], keys]}
];

addTest[VerificationTest[
  Select[Keys[mhiRows],
    Function[key,
      Module[{ours, n},
        ours = ourRowVectors[key];
        n = Length[ours];
        rowRanks[ours, mhiRows[key]] =!= {n, n, n}]]],
  {},
  TestID -> "rows-mhi-span"]];

(* control: different rows are independent, so the joint rank is the sum *)
addTest[VerificationTest[
  rowRanks[ourRowVectors[{"piN", {0, 0, 0}, "Hg", 2}],
    mhiRows[{"piN", {0, 0, 0}, "Hg", 3}]],
  {5, 5, 10},
  TestID -> "rows-mhi-control"]];


(* -------------------------------------------------------------------------- *)
(*  Loader                                                                    *)
(* -------------------------------------------------------------------------- *)

(* a copy of the package without Kernel/PartialWaves.wl: the loader reports the  *)
(* missing part and loads nothing. Last test: afterwards the package is loaded   *)
(* again from the repository.                                                    *)
addTest[VerificationTest[
  Module[{dir, kernelFiles, result},
    dir = CreateDirectory[];
    CopyFile[FileNameJoin[{testDir, "DistillIrrep.wl"}],
      FileNameJoin[{dir, "DistillIrrep.wl"}]];
    CreateDirectory[FileNameJoin[{dir, "Kernel"}]];
    kernelFiles = Select[FileNames["*.wl", FileNameJoin[{testDir, "Kernel"}]],
      Function[file, FileNameTake[file] =!= "PartialWaves.wl"]];
    Do[CopyFile[file, FileNameJoin[{dir, "Kernel", FileNameTake[file]}]],
      {file, kernelFiles}];
    result = Get[FileNameJoin[{dir, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"];
    DeleteDirectory[dir, DeleteContents -> True];
    Quiet[Get[FileNameJoin[{testDir, "DistillIrrep.wl"}], CharacterEncoding -> "UTF8"]];
    result],
  $Failed,
  {DistillIrrep::missing},
  TestID -> "loader-missing-part"]];

(* install.m: a new installation replaces the old one completely *)
addTest[VerificationTest[
  Module[{dir, src, target, zip, result},
    dir = CreateDirectory[];
    (* the package (loader and Kernel/) as a zip archive, as GitHub serves it *)
    src = FileNameJoin[{dir, "DistillIrrep-main"}];
    CreateDirectory[FileNameJoin[{src, "Kernel"}]];
    CopyFile[FileNameJoin[{testDir, "DistillIrrep.wl"}],
      FileNameJoin[{src, "DistillIrrep.wl"}]];
    Do[CopyFile[file, FileNameJoin[{src, "Kernel", FileNameTake[file]}]],
      {file, FileNames["*.wl", FileNameJoin[{testDir, "Kernel"}]]}];
    zip = CreateArchive[src, FileNameJoin[{dir, "src.zip"}]];
    (* an old installation with a file that the new one does not have *)
    target = FileNameJoin[{dir, "DistillIrrep"}];
    CreateDirectory[target];
    Put["old", FileNameJoin[{target, "old_file.wl"}]];
    Get[FileNameJoin[{testDir, "install.m"}]];
    InstallDistillIrrep["Source" -> zip, "InstallDirectory" -> dir];
    result = {
      FileExistsQ[FileNameJoin[{target, "old_file.wl"}]],
      FileExistsQ[FileNameJoin[{target, "DistillIrrep.wl"}]],
      FileExistsQ[FileNameJoin[{target, "Kernel", "Groups.wl"}]],
      FileExistsQ[FileNameJoin[{target, "Kernel", "init.m"}]]
    };
    DeleteDirectory[dir, DeleteContents -> True];
    result],
  {False, True, True, True},
  TestID -> "install-replaces-old"]];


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
