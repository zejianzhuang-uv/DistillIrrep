(* ::Package:: *)

(* ========================================================================== *)
(*  Baseline inputs: the OpTion calls whose results DistillIrrep must match.  *)
(*                                                                            *)
(*  Each case is an Association                                               *)
(*    "Name"     -> unique string (used as key in the data files)             *)
(*    "File"     -> data file the result goes to (without .wl)                *)
(*    "Function" -> name of the OpTion function, as a string                  *)
(*    "Args"     -> list of arguments                                         *)
(*  Read by make_baseline.wl (OpTion kernel) and by tests.wl.                 *)
(* ========================================================================== *)


(* -------------------------------------------------------------------------- *)
(*  Two hadrons, all operators, total momentum zero                           *)
(* -------------------------------------------------------------------------- *)

restTwoHadron = {
  {"H+",  1, 4, "N", "P"},
  {"G2+", 1, 3, "N", "P"},
  {"G1+", 1, 3, "N", "P"},
  {"A1+", 1, 3, "P", "P"},
  {"T1-", 1, 3, "P", "P"},
  {"T1+", 1, 2, "V", "P"}
};

casesRestTwo = Table[
  <|"Name" -> StringRiffle[Join[{"two", "000"}, Map[ToString, args]], "_"],
    "File" -> "two_rest",
    "Function" -> "TwoHadronOperatorAll",
    "Args" -> Join[{{0, 0, 0}}, args]|>,
  {args, restTwoHadron}
];


(* -------------------------------------------------------------------------- *)
(*  Two hadrons, all operators, moving frames (one direction per group)       *)
(* -------------------------------------------------------------------------- *)

(* {total momentum, irreps for N P (double cover), irreps for P P (single) } *)
movingFrames = {
  {{0, 0, 1}, {"G1", "G2"}, {"A1", "E2"}},
  {{0, 1, 1}, {"G1"},       {"A1", "B1"}},
  {{1, 1, 1}, {"G1", "K1"}, {"A1", "E2"}},
  {{1, 2, 0}, {"K1"},       {"A"}},
  {{1, 1, 2}, {"K1"},       {"A"}},
  {{1, 2, 3}, {"K"},        {"A"}}
};

momentumLabel[p_List] := StringJoin[Map[ToString, p]];

casesMovingTwo = Flatten[Table[
  Join[
    Table[
      <|"Name" -> StringRiffle[{"two", momentumLabel[frame[[1]]], irrep, "N_P"}, "_"],
        "File" -> "two_moving",
        "Function" -> "TwoHadronOperatorAll",
        "Args" -> {frame[[1]], irrep, 1, 2, "N", "P"}|>,
      {irrep, frame[[2]]}],
    Table[
      <|"Name" -> StringRiffle[{"two", momentumLabel[frame[[1]]], irrep, "P_P"}, "_"],
        "File" -> "two_moving",
        "Function" -> "TwoHadronOperatorAll",
        "Args" -> {frame[[1]], irrep, 1, 2, "P", "P"}|>,
      {irrep, frame[[3]]}]
  ],
  {frame, movingFrames}
], 1];

(* a second row of a two-dimensional irrep *)
casesMovingTwo = Join[casesMovingTwo, {
  <|"Name" -> "two_001_G1_row2_N_P", "File" -> "two_moving",
    "Function" -> "TwoHadronOperatorAll", "Args" -> {{0, 0, 1}, "G1", 2, 2, "N", "P"}|>,
  <|"Name" -> "two_111_E2_row2_P_P", "File" -> "two_moving",
    "Function" -> "TwoHadronOperatorAll", "Args" -> {{1, 1, 1}, "E2", 2, 2, "P", "P"}|>
}];


(* -------------------------------------------------------------------------- *)
(*  N hadrons, all operators                                                  *)
(* -------------------------------------------------------------------------- *)

casesNHadron = {
  <|"Name" -> "three_000_A1-_P_P_P", "File" -> "n_hadron",
    "Function" -> "NHadronOperatorAll", "Args" -> {{0, 0, 0}, "A1-", 1, 1, {"P", "P", "P"}}|>,
  <|"Name" -> "three_000_G1+_N_P_P", "File" -> "n_hadron",
    "Function" -> "NHadronOperatorAll", "Args" -> {{0, 0, 0}, "G1+", 1, 1, {"N", "P", "P"}}|>,
  <|"Name" -> "three_001_G1_N_P_P", "File" -> "n_hadron",
    "Function" -> "NHadronOperatorAll", "Args" -> {{0, 0, 1}, "G1", 1, 1, {"N", "P", "P"}}|>
};


(* -------------------------------------------------------------------------- *)
(*  Single projections with random valid inputs (fixed seed)                  *)
(* -------------------------------------------------------------------------- *)

(* irreps allowed for each total momentum, single and double cover *)
irrepsByMomentum = <|
  {0, 0, 0} -> <|"Single" -> {"A1+", "A2-", "E+", "T1-", "T2+"},
                 "Double" -> {"G1+", "G2-", "H+", "H-"}|>,
  {0, 0, 1} -> <|"Single" -> {"A1", "A2", "B1", "B2", "E2"},
                 "Double" -> {"G1", "G2"}|>,
  {0, 1, 1} -> <|"Single" -> {"A1", "A2", "B1", "B2"}, "Double" -> {"G1"}|>,
  {1, 1, 1} -> <|"Single" -> {"A1", "A2", "E2"}, "Double" -> {"G1", "K1", "K2"}|>,
  {1, 2, 0} -> <|"Single" -> {"A", "B"}, "Double" -> {"K1", "K2"}|>,
  {1, 1, 2} -> <|"Single" -> {"A", "B"}, "Double" -> {"K1", "K2"}|>,
  {1, 2, 3} -> <|"Single" -> {"A"}, "Double" -> {"K"}|>
|>;

irrepDimension[irrep_String] := Which[
  StringStartsQ[irrep, "T"], 3,
  StringStartsQ[irrep, "H"], 4,
  StringStartsQ[irrep, "E"] || StringStartsQ[irrep, "G"], 2,
  True, 1
];

spinOf = <|"P" -> 0, "V" -> 1, "N" -> 1/2|>;

SeedRandom[2026];
smallMomenta = Select[Tuples[Range[-2, 2], 3], Function[p, Norm[p] <= 2]];

randomCase[k_] := Module[
  {ptot, nHadrons, hadrons, moms, spins, cover, irrep, row},
  ptot = RandomChoice[Keys[irrepsByMomentum]];
  nHadrons = RandomChoice[{2, 2, 3}];
  hadrons = RandomChoice[{"P", "V", "N"}, nHadrons];
  moms = Append[RandomChoice[smallMomenta, nHadrons - 1], {0, 0, 0}];
  moms[[-1]] = ptot - Total[Most[moms]];
  spins = Table[RandomChoice[Range[-spinOf[h], spinOf[h]]], {h, hadrons}];
  cover = If[IntegerQ[Total[Table[spinOf[h], {h, hadrons}]]], "Single", "Double"];
  irrep = RandomChoice[irrepsByMomentum[ptot][cover]];
  row = RandomInteger[{1, irrepDimension[irrep]}];
  <|"Name" -> "single_" <> ToString[k], "File" -> "single",
    "Function" -> "NHadronOperator",
    "Args" -> {ptot, irrep, row, moms, hadrons, spins}|>
];

casesSingle = Table[randomCase[k], {k, 1, 20}];


(* -------------------------------------------------------------------------- *)
(*  One hadron, all operators (stored as raw OpTion output)                   *)
(* -------------------------------------------------------------------------- *)

casesOneHadron = Join[
  Table[
    <|"Name" -> "one_000_" <> irrep, "File" -> "one_hadron",
      "Function" -> "OneHadronOperatorAll", "Args" -> {{0, 0, 0}, irrep, 1, 2}|>,
    {irrep, {"A1+", "A1-", "A2+", "A2-", "E+", "E-", "T1+", "T1-", "T2+", "T2-"}}],
  Table[
    <|"Name" -> "one_001_" <> irrep, "File" -> "one_hadron",
      "Function" -> "OneHadronOperatorAll", "Args" -> {{0, 0, 1}, irrep, 1, 1}|>,
    {irrep, {"A1", "A2", "B1", "B2", "E2"}}],
  Table[
    <|"Name" -> "one_111_" <> irrep, "File" -> "one_hadron",
      "Function" -> "OneHadronOperatorAll", "Args" -> {{1, 1, 1}, irrep, 1, 1}|>,
    {irrep, {"A1", "A2", "E2"}}]
];


(* -------------------------------------------------------------------------- *)
(*  Partial-wave method, total momentum zero                                  *)
(* -------------------------------------------------------------------------- *)

(* OpTion's arguments {rep, row, p, J, L, S, s1, parity1, s2, parity2}; rep has *)
(* no parity sign (the parity is eta1 eta2 (-1)^L)                            *)
partialWaveArgs = <|
  "pw_N_P_H_011_J32_L1" -> {"H", 1, {0, 1, 1}, 3/2, 1, 1/2, 1/2, "+", 0, "-"},
  "pw_N_P_H_011_J52_L3" -> {"H", 1, {0, 1, 1}, 5/2, 3, 1/2, 1/2, "+", 0, "-"},
  "pw_N_P_H_001_J32_L1_row2" -> {"H", 2, {0, 0, 1}, 3/2, 1, 1/2, 1/2, "+", 0, "-"},
  "pw_N_P_G1_001_J12_L0" -> {"G1", 1, {0, 0, 1}, 1/2, 0, 1/2, 1/2, "+", 0, "-"},
  "pw_N_P_G1_110_J12_L1" -> {"G1", 1, {1, 1, 0}, 1/2, 1, 1/2, 1/2, "+", 0, "-"},
  "pw_N_P_G2_111_J52_L3" -> {"G2", 1, {1, 1, 1}, 5/2, 3, 1/2, 1/2, "+", 0, "-"},
  "pw_P_P_A1_000_J0_L0" -> {"A1", 1, {0, 0, 0}, 0, 0, 0, 0, "-", 0, "-"},
  "pw_P_P_T1_110_J1_L1" -> {"T1", 1, {1, 1, 0}, 1, 1, 0, 0, "-", 0, "-"},
  "pw_P_P_E_110_J2_L2_row2" -> {"E", 2, {1, 1, 0}, 2, 2, 0, 0, "-", 0, "-"},
  "pw_P_P_A1_120_J4_L4" -> {"A1", 1, {1, 2, 0}, 4, 4, 0, 0, "-", 0, "-"},
  "pw_V_P_T1_001_J1_L0" -> {"T1", 1, {0, 0, 1}, 1, 0, 1, 1, "-", 0, "-"}
|>;

casesPartialWave = KeyValueMap[
  Function[{name, args},
    <|"Name" -> name, "File" -> "partial_wave",
      "Function" -> "PartialWaveOperatorProjected", "Args" -> args|>],
  partialWaveArgs];


(* -------------------------------------------------------------------------- *)
(*  Every row of every irrep (added 2026-12-27)                               *)
(* -------------------------------------------------------------------------- *)

withParity[irreps_List] := Flatten[Table[{i <> "+", i <> "-"}, {i, irreps}]];

(* {total momentum, irreps for integer spin, irreps for half-integer spin} *)
rowFrames = {
  {{0, 0, 0}, withParity[{"A1", "A2", "E", "T1", "T2"}], withParity[{"G1", "G2", "H"}]},
  {{0, 0, 1}, {"A1", "A2", "B1", "B2", "E2"}, {"G1", "G2"}},
  {{0, 1, 1}, {"A1", "A2", "B1", "B2"},       {"G1"}},
  {{1, 1, 1}, {"A1", "A2", "E2"},             {"G1", "K1", "K2"}},
  {{1, 2, 0}, {"A", "B"},                     {"K1", "K2"}},
  {{1, 1, 2}, {"A", "B"},                     {"K1", "K2"}},
  {{1, 2, 3}, {"A"},                          {"K"}}
};

(* one case; the name lists the arguments after the total momentum *)
rowCase[file_, function_, ptot_, args_List] := <|
  "Name" -> StringRiffle[
    Join[{file, momentumLabel[ptot]}, Map[ToString, Flatten[args]]], "_"],
  "File" -> file, "Function" -> function, "Args" -> Join[{ptot}, args]|>;

casesRowsTwo = Flatten[Table[
  Module[{ptot, integer, half, maxV},
    {ptot, integer, half} = frame;
    (* V P at rest has many operators: MaxMom 1 there *)
    maxV = If[ptot === {0, 0, 0}, 1, 2];
    {
      Table[rowCase["rows_two", "TwoHadronOperatorAll", ptot, {irrep, row, 2, "N", "P"}],
        {irrep, half}, {row, irrepDimension[irrep]}],
      Table[rowCase["rows_two", "TwoHadronOperatorAll", ptot, {irrep, row, 2, "P", "P"}],
        {irrep, integer}, {row, irrepDimension[irrep]}],
      Table[rowCase["rows_two", "TwoHadronOperatorAll", ptot, {irrep, row, maxV, "V", "P"}],
        {irrep, integer}, {row, irrepDimension[irrep]}]
    }],
  {frame, rowFrames}]];

casesRowsThree = Flatten[Table[
  {
    Table[rowCase["rows_three", "NHadronOperatorAll", frame[[1]],
        {irrep, row, 1, {"P", "P", "P"}}],
      {irrep, frame[[2]]}, {row, irrepDimension[irrep]}],
    Table[rowCase["rows_three", "NHadronOperatorAll", frame[[1]],
        {irrep, row, 1, {"N", "P", "P"}}],
      {irrep, frame[[3]]}, {row, irrepDimension[irrep]}]
  },
  {frame, rowFrames[[1 ;; 4]]}]];

casesRowsOne = Flatten[Table[
  rowCase["rows_one", "OneHadronOperatorAll", frame[[1]],
    {irrep, row, If[frame[[1]] === {0, 0, 0}, 2, 1]}],
  {frame, rowFrames[[1 ;; 4]]}, {irrep, frame[[2]]}, {row, irrepDimension[irrep]}]];

(* the partial waves above, in every row *)
casesRowsPartialWave = Flatten[KeyValueMap[
  Function[{name, args},
    Table[
      <|"Name" -> "rows_" <> StringDelete[name, "_row2"] <> "_row" <> ToString[row],
        "File" -> "rows_partial_wave", "Function" -> "PartialWaveOperatorProjected",
        "Args" -> ReplacePart[args, 2 -> row]|>,
      {row, irrepDimension[args[[1]]]}]],
  partialWaveArgs]];

casesFirst = Join[casesRestTwo, casesMovingTwo, casesNHadron, casesSingle,
  casesOneHadron, casesPartialWave];

(* leave out the calls that are already among the cases above *)
casesRows = Module[{sameCallQ},
  sameCallQ[c1_, c2_] := c1["Function"] === c2["Function"] && c1["Args"] === c2["Args"];
  Select[Join[casesRowsTwo, casesRowsThree, casesRowsOne, casesRowsPartialWave],
    Function[new, NoneTrue[casesFirst, Function[old, sameCallQ[old, new]]]]]];


baselineCases = Join[casesFirst, casesRows];
