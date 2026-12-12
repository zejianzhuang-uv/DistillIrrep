(* ::Package:: *)

(* ========================================================================== *)
(*  Display: three pictures of an operator, for reading in a notebook.        *)
(*  Only pictures: the operator and its term table are not changed.           *)
(*                                                                            *)
(*  OperatorForm  - a card: the terms grouped by spin components; in each     *)
(*                  group the momenta of all hadrons but the last one         *)
(*                  (the last one follows from the total momentum).           *)
(*  OperatorTable - one row per term, in the order of the term table (the     *)
(*                  order of the Julia export).                               *)
(*  OperatorPlot  - two hadrons: the momentum of hadron 1 as a ball in 3D,    *)
(*                  colour = phase, size = modulus of the coefficient.        *)
(*                                                                            *)
(*  Momenta in crystallographic notation: (2,1,-2) -> (2 1 2bar).            *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

OperatorForm::usage = "OperatorForm[op] shows an operator as a card: the terms " <>
  "grouped by spin components, momenta as (2 1 -2) with a bar for minus. The " <>
  "operator is not changed.";
OperatorTable::usage = "OperatorTable[op] shows the terms of an operator as a " <>
  "table, in the order of the term table (the order of the Julia export).";
OperatorPlot::usage = "OperatorPlot[op] draws a two-hadron operator in momentum " <>
  "space: " <>
  "one panel per group of spin components, one ball per term at the momentum of " <>
  "hadron 1; colour = phase, size = modulus of the coefficient.";

DistillIrrep::plot = "OperatorPlot needs a two-hadron operator.";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Style                                                                     *)
(* -------------------------------------------------------------------------- *)

serifFont = "Times";
inkColor = RGBColor[0.12, 0.14, 0.16];
softColor = RGBColor[0.55, 0.57, 0.6];
cardBackground = RGBColor[0.985, 0.98, 0.968];
cardFrame = RGBColor[0.85, 0.84, 0.8];

(* colour of hadron k: blue, red, green, purple, ... *)
hadronColors = {RGBColor[0.13, 0.35, 0.65], RGBColor[0.72, 0.22, 0.16],
  RGBColor[0.16, 0.5, 0.3], RGBColor[0.45, 0.25, 0.6]};
hadronColor[k_Integer] := hadronColors[[Mod[k - 1, Length[hadronColors]] + 1]];

(* a light card around a picture *)
card[content_] := Framed[Style[content, 15, FontFamily -> serifFont],
  Background -> cardBackground, FrameStyle -> cardFrame, RoundingRadius -> 8,
  FrameMargins -> 16];

italic[x_, color_] := Style[x, color, Italic, FontFamily -> serifFont];
vectorP = italic[OverVector["p"], inkColor];


(* -------------------------------------------------------------------------- *)
(*  Pieces                                                                    *)
(* -------------------------------------------------------------------------- *)

(* -2 -> 2 with a bar; 3 -> 3 *)
digitForm[x_] := If[x < 0, OverBar[ToString[-x]], ToString[x]];

(* (2,1,-2) -> ( 2 1 2bar ) *)
momentumForm[p_List] := Style[
  Row[{"(", Row[Table[digitForm[x], {x, p}], "\[ThinSpace]"], ")"}],
  inkColor, FontFamily -> serifFont];

(* spin component as a superscript: 0 -> none, "x" -> x, 1/2 -> +1/2 *)
componentForm[0] := None;
componentForm[c_String] := c;
componentForm[m_] := If[m > 0, "+" <> ToString[m, InputForm], ToString[m, InputForm]];

(* letter_k^c(argument), the letter in the colour of hadron k *)
fieldForm[letter_, k_, c_, argument_] := Row[{
  italic[If[componentForm[c] === None, Subscript[letter, k],
    Subsuperscript[letter, k, componentForm[c]]], hadronColor[k]],
  Style[Row[{"(", argument, ")"}], inkColor]}];

(* a number without sign: 5, Sqrt[2] (as a formula) *)
magnitudeForm[x_] := If[IntegerQ[x], ToString[x], TraditionalForm[x]];

(* {sign, body} of a coefficient; body "" for modulus 1 *)
coefficientParts[c_] := Module[{re, im},
  re = Re[c];
  im = Im[c];
  Which[
    PossibleZeroQ[im],
      {If[re < 0, "\[Minus]", "+"], If[Abs[re] == 1, "", magnitudeForm[Abs[re]]]},
    PossibleZeroQ[re],
      {If[im < 0, "\[Minus]", "+"],
        Row[{If[Abs[im] == 1, "", magnitudeForm[Abs[im]]], italic["i", inkColor]}]},
    True,
      {"+", Row[{"(", If[re < 0, "\[Minus]", ""], magnitudeForm[Abs[re]],
        If[im < 0, " \[Minus] ", " + "], If[Abs[im] == 1, "", magnitudeForm[Abs[im]]],
        italic["i", inkColor], ")"}]}]
];

(* coefficient in a sum: the first term has no "+" *)
coefficientInSum[c_, first_] := Module[{sign, body},
  {sign, body} = coefficientParts[c];
  Row[{If[first, If[sign === "+", "", sign], Row[{" ", sign, " "}]], body}]
];

(* coefficient on its own (table): 1, -1, 5 i, (1 - i) *)
coefficientAlone[c_] := Module[{sign, body},
  {sign, body} = coefficientParts[c];
  If[body === "", body = "1"];
  Row[{If[sign === "+", "", sign], body}]
];

(* one-hadron key part {gamma, d1, ...} *)
oneHadronForm[parts_List] := Module[{gamma, derivatives},
  gamma = First[parts];
  derivatives = Table[italic[Subscript["D", d], inkColor], {d, Rest[parts]}];
  Row[Prepend[derivatives,
    italic[If[gamma[[2]] === 0, gamma[[1]], Superscript[gamma[[1]], gamma[[2]]]],
      hadronColor[1]]], " "]
];

oneHadronQ[op_Operator] := MatchQ[First[Keys[OperatorTerms[op]]][[1]],
  {_Integer, _Integer, _Integer}];

(* irrep name as printed: "H+" -> H^+, "G1-" -> G_1^-, "A1" -> A_1 *)
irrepForm[name_String] := Module[{letters, digits, sign, base},
  sign = If[MemberQ[{"+", "-"}, StringTake[name, -1]], StringTake[name, -1], ""];
  base = If[sign === "", name, StringDrop[name, -1]];
  letters = StringDelete[base, DigitCharacter];
  digits = StringDelete[base, LetterCharacter];
  sign = StringReplace[sign, "-" -> "\[Minus]"];
  Which[
    digits === "" && sign === "", letters,
    digits === "", Superscript[letters, sign],
    sign === "", Subscript[letters, digits],
    True, Subsuperscript[letters, digits, sign]]
];

(* grey title line: irrep, row, total momentum, shell, number of terms *)
titleForm[op_Operator] := Module[{irrep, keys, shells, parts},
  irrep = First[op]["Irrep"];
  keys = Keys[OperatorTerms[op]];
  parts = {irrepForm[irrep[[2]]], "row " <> ToString[irrep[[3]]],
    Row[{italic["P", softColor], " = ", momentumForm[irrep[[1]]]}]};
  If[! oneHadronQ[op],
    shells = DeleteDuplicates[Table[key[[1, 1]] . key[[1, 1]], {key, keys}]];
    If[Length[shells] === 1,
      AppendTo[parts, Row[{"|", vectorP, "|\.b2 = ", shells[[1]]}]]]];
  AppendTo[parts, ToString[Length[keys]] <> If[Length[keys] === 1, " term", " terms"]];
  Style[Row[parts, "  \[CenterDot]  "], softColor, 13]
];


(* -------------------------------------------------------------------------- *)
(*  OperatorForm: the card                                                    *)
(* -------------------------------------------------------------------------- *)

(* argument of hadron k of n in the group header: p (n = 2), p_k (n > 2); the  *)
(* last hadron gets P - (sum of the others)                                    *)
headerArgument[k_, n_, ptot_] := Module[{name, rest},
  name[j_] := If[n === 2, vectorP, Subscript[vectorP, j]];
  If[k < n, Return[name[k], Module]];
  rest = Row[Table[Row[{"\[Minus]", name[j]}], {j, n - 1}], " "];
  If[ptot === {0, 0, 0}, rest,
    Row[{momentumForm[ptot], " ",
      Row[Table[Row[{"\[Minus] ", name[j]}], {j, n - 1}], " "]}]]
];

(* header of a group: the fields with their components *)
groupHeader[op_Operator, components_List] := Module[{letters, n, ptot},
  letters = First[op]["Hadrons"][[All, 1]];
  n = Length[letters];
  ptot = First[op]["Irrep"][[1]];
  Style[Row[Table[fieldForm[letters[[k]], k, components[[k]],
    headerArgument[k, n, ptot]], {k, n}], " "], LineBreakWithin -> False]
];

(* the terms of a group: coefficient and the momenta of hadrons 1 ... n-1 *)
groupSum[terms_List] := Row[Table[
  Row[{coefficientInSum[terms[[j, 2]], j === 1],
    If[coefficientParts[terms[[j, 2]]][[2]] === "", "", "\[ThinSpace]"],
    Row[Table[momentumForm[part[[1]]], {part, Most[terms[[j, 1]]]}], "\[ThinSpace]"]}],
  {j, Length[terms]}]];

(* components of a term; groups sorted by the components, +1/2 before -1/2 *)
termComponents[term_] := Table[part[[2]], {part, term[[1]]}];
componentOrder[components_List] := Table[If[NumericQ[c], -c, c], {c, components}];

sortedGroups[terms_List] := SortBy[GatherBy[terms, termComponents],
  Function[g, componentOrder[termComponents[First[g]]]]];

hadronCard[op_Operator] := Module[{groups, rows},
  groups = sortedGroups[Normal[OperatorTerms[op]]];
  rows = Table[
    {groupHeader[op, termComponents[First[g]]], Style["\[RightArrow]", softColor],
      groupSum[g]},
    {g, groups}];
  card[Column[{titleForm[op],
    Grid[rows, Alignment -> {Left, Top}, Spacings -> {1.2, 1.4},
      ItemSize -> {{Automatic, Automatic, 46}}]}, Spacings -> 1.5]]
];

oneHadronCard[op_Operator] := Module[{terms},
  terms = Normal[OperatorTerms[op]];
  card[Column[{titleForm[op],
    Row[Table[
      Row[{coefficientInSum[terms[[j, 2]], j === 1], "\[ThinSpace]",
        oneHadronForm[terms[[j, 1, 2]]]}],
      {j, Length[terms]}]]}, Spacings -> 1.5]]
];

OperatorForm[op_Operator] := Which[
  OperatorTerms[op] === <||>, 0,
  oneHadronQ[op], oneHadronCard[op],
  True, hadronCard[op]];


(* -------------------------------------------------------------------------- *)
(*  OperatorTable                                                             *)
(* -------------------------------------------------------------------------- *)

(* header row: #, coefficient, then m_k (spin > 0) and p_k for every hadron *)
tableHeader[op_Operator] := Module[{hadrons, cells},
  hadrons = First[op]["Hadrons"];
  cells = {"#", "coefficient"};
  Do[
    If[hadrons[[k, 2]] =!= 0,
      AppendTo[cells, Row[{italic["m", inkColor],
        Subscript["", italic[hadrons[[k, 1]], hadronColor[k]]]}]]];
    AppendTo[cells,
      Row[{vectorP, Subscript["", italic[hadrons[[k, 1]], hadronColor[k]]]}]],
    {k, Length[hadrons]}];
  Table[Style[cell, Bold, inkColor], {cell, cells}]
];

tableRow[op_Operator, j_, key_, c_] := Module[{hadrons, cells},
  hadrons = First[op]["Hadrons"];
  cells = {j, coefficientAlone[c]};
  Do[
    If[hadrons[[k, 2]] =!= 0,
      AppendTo[cells, Style[componentForm[key[[k, 2]]], hadronColor[k]]]];
    AppendTo[cells, momentumForm[key[[k, 1]]]],
    {k, Length[hadrons]}];
  cells
];

OperatorTable[op_Operator] := Module[{terms, rows, stripes},
  If[OperatorTerms[op] === <||> || oneHadronQ[op], Return[OperatorForm[op], Module]];
  terms = Normal[OperatorTerms[op]];
  rows = Prepend[
    Table[tableRow[op, j, terms[[j, 1]], terms[[j, 2]]], {j, Length[terms]}],
    tableHeader[op]];
  stripes = Prepend[
    Table[If[OddQ[j], RGBColor[0.95, 0.955, 0.965], None], {j, Length[terms]}],
    RGBColor[0.88, 0.9, 0.93]];
  card[Column[{titleForm[op],
    Grid[rows, Alignment -> {Center, Center}, Spacings -> {2, 0.8},
      Background -> {None, stripes},
      Dividers -> {None, {2 -> RGBColor[0.6, 0.62, 0.66]}}]}, Spacings -> 1.2]]
];


(* -------------------------------------------------------------------------- *)
(*  OperatorPlot                                                              *)
(* -------------------------------------------------------------------------- *)

(* colour from the phase of c, radius from |c| (relative to the largest) *)
phaseColor[c_] := Hue[Mod[Arg[N[c]]/(2 Pi), 1], 0.75, 0.85];

termBall[c_, p_, largest_] := {phaseColor[c],
  Sphere[p, 0.12 + 0.18 Abs[N[c]]/largest]};

momentumPanel[op_Operator, group_List, range_, largest_] := Module[{axes, letters},
  letters = First[op]["Hadrons"][[All, 1]];
  axes = Table[Line[{-range u, range u}], {u, IdentityMatrix[3]}];
  Graphics3D[{
      {GrayLevel[0.85], axes},
      Table[termBall[term[[2]], term[[1, 1, 1]], largest], {term, group}]},
    Boxed -> True, BoxStyle -> GrayLevel[0.85], Lighting -> "Neutral",
    ViewPoint -> {2.4, -1.6, 1.3}, ImageSize -> 300,
    PlotRange -> range {{-1, 1}, {-1, 1}, {-1, 1}},
    PlotLabel -> Style[fieldForm[letters[[1]], 1, group[[1, 1, 1, 2]], vectorP], 15]]
];

phaseLegend = Row[{
  Style["colour = phase  ", softColor, 12],
  Graphics[Table[{Hue[x, 0.75, 0.85], Rectangle[{x, 0}, {x + 0.02, 0.06}]},
    {x, 0, 0.98, 0.02}], ImageSize -> 120],
  Style["   size = |coefficient|", softColor, 12]}];

OperatorPlot[op_Operator] := Module[{terms, groups, range, largest},
  If[OperatorTerms[op] === <||> || oneHadronQ[op] ||
      Length[First[op]["Hadrons"]] =!= 2,
    Message[DistillIrrep::plot]; Return[$Failed, Module]];
  terms = Normal[OperatorTerms[op]];
  groups = sortedGroups[terms];
  range = Max[Flatten[Table[Abs[term[[1, 1, 1]]], {term, terms}]]] + 0.6;
  largest = Max[Table[Abs[N[term[[2]]]], {term, terms}]];
  card[Column[{titleForm[op],
    Row[Table[momentumPanel[op, g, range, largest], {g, groups}], "  "],
    phaseLegend}, Alignment -> Center, Spacings -> 1.2]]
];


End[];
EndPackage[];
