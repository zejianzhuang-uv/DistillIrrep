(* ::Package:: *)

(* ========================================================================== *)
(*  Run OpTion on baseline/inputs.wl and store the results as term tables.    *)
(*                                                                            *)
(*  Uses the reference copy baseline/OpTion_ref (wittscien/OpTion ee3fb7f).   *)
(*  Run in a terminal (not in a session that has DistillIrrep loaded):        *)
(*    wolframscript -code 'Get["/path/baseline/make_baseline.wl",             *)
(*                             CharacterEncoding -> "UTF8"]'                  *)
(*  Optional: set onlyFiles = {"two_moving", ...} before Get to run a subset. *)
(*  Output: baseline/data/<File>.wl, each a List of                           *)
(*    <|"Name", "Function", "Args", "Seconds", "Raw", "Terms"|>               *)
(*  "Raw" is the OpTion output in InputForm (a string).                       *)
(*  "Terms" is the term table (or a list of them for the ...All functions);   *)
(*  Missing["OneHadron"] for one-hadron operators (converted in Task 6).      *)
(* ========================================================================== *)

baselineDir = If[$InputFileName =!= "", DirectoryName[$InputFileName], NotebookDirectory[]];
optionFile  = FileNameJoin[{baselineDir, "OpTion_ref", "OpTion.wl"}];
Get[FileNameJoin[{baselineDir, "inputs.wl"}], CharacterEncoding -> "UTF8"];


(* -------------------------------------------------------------------------- *)
(*  OpTion output -> term table                                               *)
(* -------------------------------------------------------------------------- *)
(* OpTion writes hadron i as a display string such as                         *)
(*   "\!\(\*SubscriptBox[\(P\), \(2\)]\)"[p]                (P, S)            *)
(*   Subscript["\!\(\*SubscriptBox[\(V\), \(1\)]\)", "x"][p]  (V, A)          *)
(*   Subscript["\!\(\*SubscriptBox[\(N\), \(1\)]\)", 1/2][p]  (N, M)          *)
(* and the momentum p either as an integer list or with the symbols of       *)
(* OpTion`symbols (Subscript["e", "x"] = {1,0,0}, ...).                       *)

(* letter and hadron index from the display string. The string holds box     *)
(* control characters, so only its word-character runs are used:             *)
(* {"SubscriptBox", letter, index}.                                           *)
hadronLabel[s_String] := Module[{parts},
  parts = StringCases[s, WordCharacter ..];
  If[Length[parts] =!= 3 || parts[[1]] =!= "SubscriptBox" || ! StringMatchQ[parts[[3]], DigitCharacter ..],
    Throw[{"label", parts}, "convert"]];
  {parts[[2]], ToExpression[parts[[3]]]}
];

(* momentum argument -> integer 3-vector *)
momentumVector[p_] := Module[{vector},
  (* p may already be an integer list; the rule 0 -> {0,0,0} must not touch its entries *)
  vector = Which[
    MatchQ[p, {_Integer, _Integer, _Integer}], p,
    p === 0, {0, 0, 0},
    True, p /. DeleteCases[Reverse[OpTion`symbols, 2], Rule[0, _]]];
  If[! MatchQ[vector, {_Integer, _Integer, _Integer}], Throw[{"momentum", p}, "convert"]];
  vector
];

(* one hadron factor -> {index, {momentum, spin component}} *)
hadronFactor[s_String[p_]] := Module[{label},
  label = hadronLabel[s];
  {label[[2]], {momentumVector[p], 0}}
];
hadronFactor[Subscript[s_String, component_][p_]] := Module[{label},
  label = hadronLabel[s];
  {label[[2]], {momentumVector[p], component}}
];

hadronFactorQ[factor_] := MatchQ[factor, _String[_] | Subscript[_String, _][_]];

(* one monomial -> key -> coefficient *)
termRule[term_] := Module[{factors, hadronFactors, coefficient, indexed},
  factors = If[Head[term] === Times, Apply[List, term], {term}];
  hadronFactors = Select[factors, hadronFactorQ];
  coefficient = Apply[Times, Select[factors, Function[f, ! hadronFactorQ[f]]]];
  If[! NumericQ[coefficient], Throw[{"coefficient", term}, "convert"]];
  indexed = SortBy[Table[hadronFactor[f], {f, hadronFactors}], First];
  If[indexed[[All, 1]] =!= Range[Length[indexed]], Throw[{"indices", term}, "convert"]];
  indexed[[All, 2]] -> coefficient
];

OpTionToTerms[expr_] := Module[{terms, rules},
  terms = Expand[expr];
  terms = Which[terms === 0, {}, Head[terms] === Plus, Apply[List, terms], True, {terms}];
  rules = Table[termRule[term], {term, terms}];
  Merge[rules, Total]
];


(* -------------------------------------------------------------------------- *)
(*  Run one case                                                              *)
(* -------------------------------------------------------------------------- *)

runCase[case_] := Module[{function, seconds, result, terms},
  function = Symbol["OpTion`" <> case["Function"]];
  {seconds, result} = AbsoluteTiming[Apply[function, case["Args"]]];
  terms = Which[
    case["Function"] === "OneHadronOperatorAll", Missing["OneHadron"],
    ListQ[result], Catch[Table[OpTionToTerms[op], {op, result}], "convert"],
    True, Catch[OpTionToTerms[result], "convert"]
  ];
  <|"Name" -> case["Name"], "Function" -> case["Function"], "Args" -> case["Args"],
    "Seconds" -> seconds, "Raw" -> ToString[result, InputForm], "Terms" -> terms|>
];


(* -------------------------------------------------------------------------- *)
(*  Group data dump                                                           *)
(* -------------------------------------------------------------------------- *)

irrepsOfGroup = <|
  "Oh" -> {"A1", "A2", "E", "T1", "T2"},
  "OhD" -> {"A1", "A2", "E", "T1", "T2", "G1", "G2", "H"},
  "C4v" -> {"A1", "A2", "B1", "B2", "E2"}, "C4vD" -> {"A1", "A2", "B1", "B2", "E2", "G1", "G2"},
  "C2v" -> {"A1", "A2", "B1", "B2"}, "C2vD" -> {"A1", "A2", "B1", "B2", "G1"},
  "C3v" -> {"A1", "A2", "E2"}, "C3vD" -> {"A1", "A2", "E2", "G1", "K1", "K2"},
  "C2nm0" -> {"A", "B"}, "C2nm0D" -> {"A1", "A2", "K1", "K2"},
  "C2nnm" -> {"A", "B"}, "C2nnmD" -> {"A1", "A2", "K1", "K2"},
  "C1" -> {"A"}, "C1D" -> {"A", "K"}
|>;

dimensionOfIrrep[irrep_String] := Which[
  StringStartsQ[irrep, "T"], 3, StringStartsQ[irrep, "H"], 4,
  MemberQ[{"E", "E2", "G1", "G2"}, irrep], 2, True, 1];

groupData[] := Module[{representations, wignerD, wignerDD},
  representations = Flatten[Table[
    Table[
      {group, irrep, inv, i} -> Table[
        OpTion`Representation[group, irrep, inv, i, a, b],
        {a, dimensionOfIrrep[irrep]}, {b, dimensionOfIrrep[irrep]}],
      {inv, {0, 1}},
      {i, OpTion`Gele[group][If[inv === 0, "+", "-"]]}],
    {group, Keys[irrepsOfGroup]}, {irrep, irrepsOfGroup[group]}], 4];
  wignerD = Flatten[ParallelTable[
    {j, m, mp, i} -> OpTion`MyD[j, m, mp, i],
    {j, 0, 4, 1/2}, {m, -j, j}, {mp, -j, j}, {i, 24}], 3];
  wignerDD = Flatten[ParallelTable[
    {j, m, mp, i} -> OpTion`MyDD[j, m, mp, i],
    {j, 0, 4, 1/2}, {m, -j, j}, {mp, -j, j}, {i, 48}], 3];
  <|"Oh" -> OpTion`Oh, "OhD" -> OpTion`OhD, "Gele" -> OpTion`Gele,
    "Representation" -> Association[representations],
    "MyD" -> Association[wignerD], "MyDD" -> Association[wignerDD],
    "Subduction" -> OpTion`subduction|>
];


(* -------------------------------------------------------------------------- *)
(*  Main                                                                      *)
(* -------------------------------------------------------------------------- *)

(* set definitionsOnly = True before Get to load the functions without running *)
runBaseline[] := (
  If[! ValueQ[onlyFiles], onlyFiles = All];
  cases = If[onlyFiles === All, baselineCases,
    Select[baselineCases, Function[c, MemberQ[onlyFiles, c["File"]]]]];

  LaunchKernels[];
  Print["subkernels: ", $KernelCount, ", cases: ", Length[cases]];
  ParallelEvaluate[Unprotect[LDLDecomposition]; Get[optionFile]];
  DistributeDefinitions[hadronLabel, momentumVector, hadronFactor, hadronFactorQ,
    termRule, OpTionToTerms, runCase];

  (* finest-grained scheduling: the slow cases do not block the fast ones *)
  {totalSeconds, results} = AbsoluteTiming[
    ParallelMap[runCase, cases, Method -> "FinestGrained"]];
  Print["total wall time (s): ", totalSeconds];

  Do[
    Put[Select[results, Function[r, MemberQ[
        Select[cases, Function[c, c["File"] === file]][[All, "Name"]], r["Name"]]]],
      FileNameJoin[{baselineDir, "data", file <> ".wl"}]],
    {file, DeleteDuplicates[cases[[All, "File"]]]}
  ];

  (* group data: needs OpTion in the main kernel too; Wigner D tables run in parallel *)
  If[onlyFiles === All || MemberQ[onlyFiles, "groupdata"],
    Unprotect[LDLDecomposition]; Get[optionFile];
    Put[groupData[], FileNameJoin[{baselineDir, "data", "groupdata.wl"}]]
  ];

  Do[Print[r["Name"], "  ", Round[r["Seconds"], 0.1], " s"], {r, results}];
  CloseKernels[];
);

If[! TrueQ[definitionsOnly], runBaseline[]];
