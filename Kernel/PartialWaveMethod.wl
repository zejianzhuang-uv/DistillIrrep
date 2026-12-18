(* ::Package:: *)

(* ========================================================================== *)
(*  PartialWaveMethod: two-hadron operators of one partial wave (J, l, S),    *)
(*  total momentum zero. OpTion's PartialWaveOperatorProjected:               *)
(*                                                                            *)
(*  O(J, mJ) = Sum CG(l mL, S mS | J mJ) CG(s1 m1, s2 m2 | S mS)              *)
(*     Sum_{R in O} conj(Y_l^mL(R p)) [H1(R p) H2(-R p)                       *)
(*                                    + (-1)^l H1(-R p) H2(R p)] / 2          *)
(*  O(irrep, row) = Sum_mJ S[J, irrep][row, mJ] O(J, mJ)  (subduction)        *)
(*                                                                            *)
(*  Normalised as OpTion (compatibleNormalize in Project.wl).                 *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

PartialWaveOperator::usage = "PartialWaveOperator[irrep, row, p, {J, l, S}, " <>
  "{h1, h2}] gives the two-hadron operator at rest of the partial wave J, l, S in " <>
  "row `row` of the irrep (with parity, \"Hg\"): hadron 1 with momentum p, hadron 2 " <>
  "with -p, summed over the rotations of p (OpTion's PartialWaveOperatorProjected). " <>
  "An irrep that J does not contain, or a parity other than eta1 eta2 (-1)^l, gives " <>
  "an operator without terms.";

DistillIrrep::pwave = "{J, l, S} = `1` is not allowed for spins `2`: need " <>
  "|s1 - s2| <= S <= s1 + s2 and |l - S| <= J <= l + S.";
DistillIrrep::pwsub = "No subduction coefficients for J = `1` (J <= 4 and " <>
  "J = 1/2, 3/2, 5/2 are known).";

Begin["`Private`"];


(* polar and azimuthal angle of a non-zero vector (OpTion's choice on the z axis) *)
momentumAngles[p_] := If[p[[1]] =!= 0 || p[[2]] =!= 0,
  Rest[ToSphericalCoordinates[p]],
  If[p[[3]] > 0, {0, 0}, {Pi, 0}]];

(* O(J, mJ) before projection, in field[k, letter, s, m][p] (Project.wl) *)
partialWaveRaw[specs_, p_, J_, mJ_, l_, S_] := Module[
  {s1, s2, letter1, letter2, ope, orbitSum, q, angles},
  {letter1, s1} = {optionLetter[specs[[1]]], specs[[1, 2]]};
  {letter2, s2} = {optionLetter[specs[[2]]], specs[[2, 2]]};
  (* no orbital angular momentum without a relative momentum *)
  If[p === {0, 0, 0} && l =!= 0, Return[0]];
  ope = 0;
  Do[
    If[mL + mS === mJ && m1 + m2 === mS,
      (* sum over the 24 rotations of O *)
      orbitSum = 0;
      Do[
        q = RotationOf["Oh", i] . p;
        angles = If[q === {0, 0, 0}, {0, 0}, momentumAngles[q]];
        orbitSum += Conjugate[SphericalHarmonicY[l, mL, angles[[1]], angles[[2]]]] *
          (field[1, letter1, s1, m1][q] field[2, letter2, s2, m2][-q] +
            (-1)^l field[1, letter1, s1, m1][-q] field[2, letter2, s2, m2][q]) / 2,
        {i, 24}];
      ope += ClebschGordan[{l, mL}, {S, mS}, {J, mJ}] *
        ClebschGordan[{s1, m1}, {s2, m2}, {S, mS}] orbitSum],
    {mL, -l, l}, {mS, -S, S}, {m1, -s1, s1}, {m2, -s2, s2}];
  ope
];

(* triangle conditions of the two Clebsch-Gordan couplings *)
partialWaveAllowedQ[{J_, l_, S_}, {s1_, s2_}] :=
  IntegerQ[l] && l >= 0 && Abs[s1 - s2] <= S <= s1 + s2 && IntegerQ[s1 + s2 - S] &&
    Abs[l - S] <= J <= l + S && IntegerQ[l + S - J];

PartialWaveOperator[irrep_String, row_Integer, p_List, {J_, l_, S_}, hadrons_List] :=
  Module[{specs, base, etaIrrep, subduction, raw, emptyOperator},
    specs = Table[HadronSpec[h], {h, hadrons}];
    If[Length[specs] =!= 2 || MemberQ[specs, $Failed],
      Message[DistillIrrep::length]; Return[$Failed]];
    If[! partialWaveAllowedQ[{J, l, S}, specs[[All, 2]]],
      Message[DistillIrrep::pwave, {J, l, S}, specs[[All, 2]]]; Return[$Failed]];
    If[! MemberQ[DeleteDuplicates[Keys[subductionTable][[All, 1]]], J],
      Message[DistillIrrep::pwsub, J]; Return[$Failed]];
    {base, etaIrrep} = splitIrrep["OhD", irrep];
    If[etaIrrep === None || ! MemberQ[IrrepNames["OhD"], base],
      Message[DistillIrrep::irrep, irrep, "OhD"]; Return[$Failed]];
    emptyOperator = Operator[<|"Hadrons" -> specs, "Irrep" -> {{0, 0, 0}, irrep, row},
      "Terms" -> <||>|>];
    (* J does not contain the irrep, or the parity differs: no operator *)
    subduction = SubductionMatrix[{J, base}];
    If[MissingQ[subduction] || etaIrrep =!= specs[[1, 3]] specs[[2, 3]] (-1)^l,
      Return[emptyOperator]];
    If[row < 1 || row > Length[subduction],
      Message[DistillIrrep::row, row, irrep, Length[subduction]]; Return[$Failed]];
    (* subduction column 1 is mJ = J, the last one mJ = -J *)
    raw = Sum[subduction[[row, J - mJ + 1]] partialWaveRaw[specs, p, J, mJ, l, S],
      {mJ, -J, J}];
    Operator[<|"Hadrons" -> specs, "Irrep" -> {{0, 0, 0}, irrep, row},
      "Terms" -> compatibleNormalize[raw]|>]
  ];


End[];
EndPackage[];
