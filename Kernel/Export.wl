(* ::Package:: *)

(* ========================================================================== *)
(*  Export: operators -> Julia source.                                        *)
(*                                                                            *)
(*  "Compatible" (N pi only): the files the production code reads now, e.g.   *)
(*    mom_pi1 = NTuple{3,Int}[(1, 0, 0), ...]                                 *)
(*    mom_N1 = NTuple{3,Int}[(-1, 0, 0), ...]                                 *)
(*    spin_N1 = Int[12, ...]            (12 = +1/2, -12 = -1/2)               *)
(*    factor1 = [complex(1, 0), ...]                                          *)
(*  "General" (any hadrons): per hadron mom_<name>_<k> and spin_<name>_<k>    *)
(*  (2m as Int; :x, :y, :z for vectors), factor<k>, and the table of          *)
(*  momentum combinations momtable<k> with the row index row<k> of each term  *)
(*  (the row is DistillWick's momentum index y or z).                         *)
(*  The term order is the order of the term table (OpTion's order).           *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

JuliaString::usage = "JuliaString[ops] gives the Julia source of a list of operators " <>
  "(operator k gets the suffix k). Options: \"Format\" -> \"Compatible\" | " <>
  "\"General\", \"HadronNames\" -> Automatic | list of names, \"Exact\" -> True.";
WriteJulia::usage = "WriteJulia[file, ops] writes JuliaString[ops] to file " <>
  "(same options). Writes nothing for an empty list.";

DistillIrrep::empty = "No operators to write; no file was written.";
DistillIrrep::format = "Format `1` needs `2`.";
DistillIrrep::mixed = "The operators are built from different hadrons `1`; export " <>
  "each set of hadrons separately.";
DistillIrrep::exact = "Cannot write `1` as an exact Julia expression; the float value " <>
  "is used.";

Options[JuliaString] = {"Format" -> "Compatible", "HadronNames" -> Automatic,
  "Exact" -> True};
Options[WriteJulia] = Options[JuliaString];

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Numbers                                                                   *)
(* -------------------------------------------------------------------------- *)

(* machine real -> Julia Float64 literal: 0.5, -2.0, 4.47e-21 *)
realToJulia[x_] := Module[{s},
  s = ToString[N[x], InputForm];
  s = StringReplace[s, "*^" -> "e"];
  s = StringReplace[s, RegularExpression["\\.(e|$)"] -> ".0$1"];
  If[StringFreeQ[s, "." | "e"], s = s <> ".0"];
  s
];

floatComplex[c_] := Module[{z},
  z = Chop[N[c], 10^-14];
  "complex(" <> realToJulia[Re[z]] <> ", " <> realToJulia[Im[z]] <> ")"
];

(* exact real -> Julia expression with few parentheses: "-sqrt(5)", "2sqrt(5)",  *)
(* "2/sqrt(5)", "1/2". julia[x] gives {string, precedence}: 3 atom or call,       *)
(* 2 product or quotient, 1 sum or leading minus. Throws for unknown forms.      *)
juliaFunctions = <|Sin -> "sin", Cos -> "cos", Tan -> "tan", ArcTan -> "atan",
  Exp -> "exp", Log -> "log"|>;

wrap[{str_, precedence_}, minimum_] := If[precedence < minimum, "(" <> str <> ")", str];

julia[n_Integer] := {ToString[n], If[n < 0, 1, 3]};
julia[r_Rational] := {ToString[Numerator[r]] <> "/" <> ToString[Denominator[r]],
  If[r < 0, 1, 2]};
julia[x_Real] := {realToJulia[x], If[x < 0, 1, 3]};
julia[Pi] := {"pi", 3};
julia[Power[x_, 1/2]] := {"sqrt(" <> First[julia[x]] <> ")", 3};
julia[t : (_Times | Power[_, _?Negative])] :=
  juliaProduct[If[Head[t] === Times, Apply[List, t], {t}]];
julia[Power[x_, n_?Positive]] /; n =!= 1/2 := {wrap[julia[x], 3] <> "^" <>
  If[IntegerQ[n], ToString[n], "(" <> First[julia[n]] <> ")"], 2};
julia[t_Plus] := {StringReplace[
  StringRiffle[Table[First[julia[x]], {x, Apply[List, t]}], " + "], " + -" -> " - "], 1};
julia[ArcTan[x_, y_]] :=
  {"atan(" <> First[julia[y]] <> ", " <> First[julia[x]] <> ")", 3};
julia[f_[x_]] /; KeyExistsQ[juliaFunctions, f] :=
  {juliaFunctions[f] <> "(" <> First[julia[x]] <> ")", 3};
julia[x_] := Throw[x, "juliaFail"];

(* k times a list of factors: "2sqrt(5)", "sqrt(5)*sqrt(3)", "3" *)
juliaFactors[factors_List, k_Integer] := Module[{strings},
  strings = Table[wrap[julia[f], 2], {f, factors}];
  Which[
    strings === {}, ToString[k],
    k === 1, StringRiffle[strings, "*"],
    StringMatchQ[First[strings], RegularExpression["^[A-Za-z(].*"]],
      ToString[k] <> StringRiffle[strings, "*"],
    True, ToString[k] <> "*" <> StringRiffle[strings, "*"]]
];

juliaProduct[factorList_List] := Module[
  {factors, c, sign, numerator, denominator, top, bottom},
  factors = factorList; c = 1; sign = "";
  If[factors =!= {} && MatchQ[First[factors], _Integer | _Rational],
    c = First[factors]; factors = Rest[factors]];
  If[c < 0, sign = "-"; c = -c];
  numerator = Select[factors, Function[f, ! MatchQ[f, Power[_, _?Negative]]]];
  denominator = Cases[factors, Power[b_, e_?Negative] :> Power[b, -e]];
  top = juliaFactors[numerator, Numerator[c]];
  bottom = juliaFactors[denominator, Denominator[c]];
  If[bottom =!= "1" && Length[denominator] + Boole[Denominator[c] != 1] > 1,
    bottom = "(" <> bottom <> ")"];
  {sign <> top <> If[bottom === "1", "", "/" <> bottom], If[sign === "", 2, 1]}
];

(* exact coefficient -> "complex(re, im)", float form if no exact form exists *)
exactComplex[c_] := Module[{re, im, out},
  re = FullSimplify[ComplexExpand[Re[c]]];
  im = FullSimplify[ComplexExpand[Im[c]]];
  out = Catch["complex(" <> First[julia[re]] <> ", " <> First[julia[im]] <> ")",
    "juliaFail", Function[{value, tag}, Message[DistillIrrep::exact, c]; $Failed]];
  If[out === $Failed, floatComplex[c], out]
];

complexToJulia[c_, exact_] := If[TrueQ[exact], exactComplex[c], floatComplex[c]];

tupleToJulia[p_List] := "(" <> StringRiffle[Table[ToString[x], {x, p}], ", "] <> ")";

spinToJulia[c_] := If[StringQ[c], ":" <> c, ToString[2 c]];


(* -------------------------------------------------------------------------- *)
(*  One operator                                                              *)
(* -------------------------------------------------------------------------- *)

(* N pi with hadron 1 = N (spin 1/2), hadron 2 = pi (spin 0) *)
compatibleBlock[op_Operator, k_Integer, names_List, exact_] := Module[
  {terms, keys, suffix, specs},
  specs = First[op]["Hadrons"];
  If[specs[[All, 2]] =!= {1/2, 0},
    Message[DistillIrrep::format, "Compatible", "two hadrons, spin 1/2 then spin 0"];
    Throw[$Failed, "export"]];
  terms = OperatorTerms[op];
  keys = Keys[terms];
  suffix = ToString[k];
  StringJoin[
    "mom_", names[[2]], suffix, " = NTuple{3,Int}[",
      StringRiffle[Table[tupleToJulia[key[[2, 1]]], {key, keys}], ", "], "]\n",
    "mom_", names[[1]], suffix, " = NTuple{3,Int}[",
      StringRiffle[Table[tupleToJulia[key[[1, 1]]], {key, keys}], ", "], "]\n",
    "spin_", names[[1]], suffix, " = Int[",
      StringRiffle[Table[If[key[[1, 2]] === 1/2, "12", "-12"], {key, keys}], ", "], "]\n",
    "factor", suffix, " = [",
      StringRiffle[Table[complexToJulia[terms[key], exact], {key, keys}], ", "], "]\n"]
];

(* any hadrons *)
generalBlock[op_Operator, k_Integer, names_List, exact_] := Module[
  {terms, keys, suffix, n, combinations, rows, spinType, lines},
  terms = OperatorTerms[op];
  keys = Keys[terms];
  suffix = ToString[k];
  n = Length[names];
  lines = Table[
    spinType = If[AnyTrue[keys, Function[key, StringQ[key[[h, 2]]]]], "Symbol", "Int"];
    StringJoin[
      "mom_", names[[h]], "_", suffix, " = NTuple{3,Int}[",
        StringRiffle[Table[tupleToJulia[key[[h, 1]]], {key, keys}], ", "], "]\n",
      "spin_", names[[h]], "_", suffix, " = ", spinType, "[",
        StringRiffle[Table[spinToJulia[key[[h, 2]]], {key, keys}], ", "], "]\n"],
    {h, n}];
  (* momentum combinations in order of first appearance, and each term's row *)
  combinations = DeleteDuplicates[Table[key[[All, 1]], {key, keys}]];
  rows = Table[First[FirstPosition[combinations, key[[All, 1]], {0}, {1}]], {key, keys}];
  StringJoin[
    lines,
    "factor", suffix, " = [",
      StringRiffle[Table[complexToJulia[terms[key], exact], {key, keys}], ", "], "]\n",
    "momtable", suffix, " = NTuple{", ToString[n], ",NTuple{3,Int}}[",
      StringRiffle[Table[
        "(" <> StringRiffle[Table[tupleToJulia[p], {p, combination}], ", "] <> ")",
        {combination, combinations}], ", "], "]\n",
    "row", suffix, " = Int[", StringRiffle[Table[ToString[r], {r, rows}], ", "], "]\n"]
];


(* -------------------------------------------------------------------------- *)
(*  Names and the whole file                                                  *)
(* -------------------------------------------------------------------------- *)

(* letters of the hadrons; numbered when a letter occurs more than once *)
defaultNames[op_Operator, format_] := Module[{letters},
  If[format === "Compatible", Return[{"N", "pi"}]];
  letters = First[op]["Hadrons"][[All, 1]];
  If[DuplicateFreeQ[letters], letters,
    Table[letters[[h]] <> ToString[h], {h, Length[letters]}]]
];

JuliaString[ops_List, opts : OptionsPattern[]] := Module[{format, names, blocks},
  format = OptionValue["Format"];
  If[! MemberQ[{"Compatible", "General"}, format],
    Message[DistillIrrep::format, format, "\"Compatible\" or \"General\""];
    Return[$Failed]];
  If[ops === {}, Return[""]];
  (* one-hadron keys {ptot, {gamma, d...}} start with a momentum: not exported *)
  If[AnyTrue[ops, Function[op,
      MatchQ[First[Keys[OperatorTerms[op]], {{}}][[1]], {_Integer, _Integer, _Integer}]]],
    Message[DistillIrrep::format, format, "hadron operators (one-hadron operators " <>
      "are not exported)"];
    Return[$Failed]];
  (* the variable names come from the hadrons, so all operators must share them *)
  With[{sets = DeleteDuplicates[Table[First[op]["Hadrons"], {op, ops}]]},
    If[Length[sets] > 1, Message[DistillIrrep::mixed, sets]; Return[$Failed]]];
  names = OptionValue["HadronNames"];
  If[names === Automatic, names = defaultNames[First[ops], format]];
  blocks = Catch[
    Table[
      If[format === "Compatible",
        compatibleBlock[ops[[k]], k, names, OptionValue["Exact"]],
        generalBlock[ops[[k]], k, names, OptionValue["Exact"]]],
      {k, Length[ops]}],
    "export"];
  If[blocks === $Failed, Return[$Failed]];
  StringRiffle[blocks, "\n"]
];

WriteJulia[file_String, ops_List, opts : OptionsPattern[]] := Module[{text, stream},
  If[ops === {}, Message[DistillIrrep::empty]; Return[$Failed]];
  text = JuliaString[ops, opts];
  If[text === $Failed, Return[$Failed]];
  stream = OpenWrite[file, CharacterEncoding -> "UTF8"];
  WriteString[stream, text];
  Close[stream];
  file
];


End[];
EndPackage[];
