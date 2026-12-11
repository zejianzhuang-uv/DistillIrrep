(* ::Package:: *)

(* ========================================================================== *)
(*  Irreps: representation matrices of O, O^D and the little groups,          *)
(*  lattice Wigner D functions, subduction coefficients.                      *)
(*  Transcribed from OpTion (Groups/Representations.wl, Groups/WignerD.wl,    *)
(*  Groups/Subduction.wl). Element numbers are those of Groups.wl.            *)
(*  For O and O^D the irreps carry no parity label (parity enters the         *)
(*  projection); for little groups the "-" elements carry the parity.         *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

IrrepMatrix::usage = "IrrepMatrix[group, irrep, inv, i] gives the representation " <>
  "matrix (d x d, also for d = 1) of element i of the group. inv = 0 for the " <>
  "elements listed under \"+\" in LittleGroupElements, inv = 1 for those under \"-\". " <>
  "For \"Oh\" and \"OhD\" the irrep is given without parity and inv is ignored.";
IrrepDimension::usage = "IrrepDimension[group, irrep] gives the dimension of the irrep.";
IrrepNames::usage = "IrrepNames[group] gives the irreps of the group (without parity).";
WignerDLattice::usage = "WignerDLattice[j, m, mp, i, double] gives OpTion's lattice " <>
  "Wigner D function D^j_{m mp} of element i of O (double = False, OpTion's MyD) or " <>
  "of O^D (double = True, OpTion's MyDD), including OpTion's sign table.";
SubductionMatrix::usage = "SubductionMatrix[{J, irrep}] gives the subduction matrix " <>
  "from spin J to the irrep of O or O^D (rows: irrep rows, columns: m = J, ..., -J).";
SubductionLittle::usage = "SubductionLittle[group, irrep, r, etaTilde, lambda] gives " <>
  "the subduction coefficient of helicity lambda into row r of a little-group irrep.";

DistillIrrep::irrep = "`1` is not an irrep of `2`.";
DistillIrrep::element = "Element `1` (inv = `2`) is not in the little group `3`.";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Matrices used below                                                       *)
(* -------------------------------------------------------------------------- *)

sigma0 = IdentityMatrix[2];
sigma1 = PauliMatrix[1];
sigma2 = PauliMatrix[2];
sigma3 = PauliMatrix[3];

(* OpTion's PauliMatrix3d2: twice the spin-3/2 matrices *)
pauli32[1] = {{0, Sqrt[3], 0, 0}, {Sqrt[3], 0, 2, 0}, {0, 2, 0, Sqrt[3]},
  {0, 0, Sqrt[3], 0}};
pauli32[2] = I {{0, -Sqrt[3], 0, 0}, {Sqrt[3], 0, -2, 0}, {0, 2, 0, -Sqrt[3]},
  {0, 0, Sqrt[3], 0}};
pauli32[3] = {{3, 0, 0, 0}, {0, 1, 0, 0}, {0, 0, -1, 0}, {0, 0, 0, -3}};

(* OpTion's X[k] of the C3vD irrep E2 *)
xMatrix[1] = sigma0;
xMatrix[2] = -1/2 sigma0 + I Sqrt[3]/2 sigma2;
xMatrix[3] = -1/2 sigma0 - I Sqrt[3]/2 sigma2;
xMatrix[4] = -1/2 sigma3 - Sqrt[3]/2 sigma1;
xMatrix[5] = sigma3;
xMatrix[6] = -1/2 sigma3 + Sqrt[3]/2 sigma1;


(* -------------------------------------------------------------------------- *)
(*  Irreps and dimensions                                                     *)
(* -------------------------------------------------------------------------- *)

irrepTable = <|
  "Oh"     -> <|"A1" -> 1, "A2" -> 1, "E" -> 2, "T1" -> 3, "T2" -> 3|>,
  "OhD"    -> <|"A1" -> 1, "A2" -> 1, "E" -> 2, "T1" -> 3, "T2" -> 3,
                "G1" -> 2, "G2" -> 2, "H" -> 4|>,
  "C4v"    -> <|"A1" -> 1, "A2" -> 1, "B1" -> 1, "B2" -> 1, "E2" -> 2|>,
  "C2v"    -> <|"A1" -> 1, "A2" -> 1, "B1" -> 1, "B2" -> 1|>,
  "C3v"    -> <|"A1" -> 1, "A2" -> 1, "E2" -> 2|>,
  "C2nm0"  -> <|"A" -> 1, "B" -> 1|>,
  "C2nnm"  -> <|"A" -> 1, "B" -> 1|>,
  "C1"     -> <|"A" -> 1|>,
  "C4vD"   -> <|"A1" -> 1, "A2" -> 1, "B1" -> 1, "B2" -> 1, "E2" -> 2,
                "G1" -> 2, "G2" -> 2|>,
  "C2vD"   -> <|"A1" -> 1, "A2" -> 1, "B1" -> 1, "B2" -> 1, "G1" -> 2|>,
  "C3vD"   -> <|"A1" -> 1, "A2" -> 1, "E2" -> 2, "G1" -> 2, "K1" -> 1, "K2" -> 1|>,
  "C2nm0D" -> <|"A1" -> 1, "A2" -> 1, "K1" -> 1, "K2" -> 1|>,
  "C2nnmD" -> <|"A1" -> 1, "A2" -> 1, "K1" -> 1, "K2" -> 1|>,
  "C1D"    -> <|"A" -> 1, "K" -> 1|>
|>;

IrrepNames[group_String] := Keys[irrepTable[group]];

IrrepDimension[group_String, irrep_String] := Module[{dims},
  dims = Lookup[irrepTable, group, <||>];
  If[! KeyExistsQ[dims, irrep],
    Message[DistillIrrep::irrep, irrep, group]; Return[$Failed]];
  dims[irrep]
];


(* -------------------------------------------------------------------------- *)
(*  O and O^D                                                                 *)
(* -------------------------------------------------------------------------- *)

(* elements 10-21 (and 34-45 in O^D): the classes that change sign in A2, T2, G2 *)
oddClassQ[i_Integer] := 10 <= i <= 21 || 34 <= i <= 45;

(* E: one matrix per set of elements; O^D elements i and i + 24 share it *)
eMatrix[i_Integer] := Module[{k},
  k = If[i > 24, i - 24, i];
  Which[
    MemberQ[{1, 22, 23, 24}, k], sigma0,
    MemberQ[{14, 15, 18, 19}, k], sigma3,
    MemberQ[{2, 5, 6, 9}, k], -Cos[Pi/3] sigma0 + I Sin[Pi/3] sigma2,
    MemberQ[{3, 4, 7, 8}, k], -Cos[Pi/3] sigma0 - I Sin[Pi/3] sigma2,
    MemberQ[{10, 11, 16, 17}, k], -Cos[Pi/3] sigma3 - Sin[Pi/3] sigma1,
    MemberQ[{12, 13, 20, 21}, k], -Cos[Pi/3] sigma3 + Sin[Pi/3] sigma1]
];

(* spin 1/2 and spin 3/2: exp(-i/2 omega n.Sigma), as OpTion (MatrixExp) *)
spinMatrix[i_Integer, sigmas_List] := spinMatrix[i, sigmas] = Module[
  {elements, n, omega},
  elements = CubicGroupElements["OhD"];
  n = elements["Axis"][[i]];
  omega = elements["Angle"][[i]];
  Simplify[MatrixExp[-(I/2) (n[[1]] sigmas[[1]] + n[[2]] sigmas[[2]] + n[[3]] sigmas[[3]])
    omega]]
];

g1Matrix[i_Integer] := spinMatrix[i, {sigma1, sigma2, sigma3}];
hMatrix[i_Integer] := spinMatrix[i, {pauli32[1], pauli32[2], pauli32[3]}];

cubicMatrix[group_String, irrep_String, i_Integer] := Module[{sign},
  sign = If[oddClassQ[i], -1, 1];
  Switch[irrep,
    "A1", {{1}},
    "A2", {{sign}},
    "E", eMatrix[i],
    "T1", RotationOf[group, i],
    "T2", sign RotationOf[group, i],
    "G1", g1Matrix[i],
    "G2", sign g1Matrix[i],
    "H", hMatrix[i]]
];


(* -------------------------------------------------------------------------- *)
(*  Little groups: one matrix per element {inv, i}                            *)
(* -------------------------------------------------------------------------- *)

(* 1 for the elements in the list, -1 for the others *)
signIn[list_List, i_Integer] := If[MemberQ[list, i], 1, -1];

littleMatrix["C4v", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{If[inv === 0, 1, -1]}},
  "B1", {{signIn[{1, 24, 22, 23}, i]}},
  "B2", {{signIn[{1, 24, 22, 23}, i] If[inv === 1, -1, 1]}},
  "E2", Lookup[<|
    {0, 1} -> {{1, 0}, {0, 1}}, {0, 24} -> {{-1, 0}, {0, -1}},
    {0, 14} -> {{0, I}, {I, 0}}, {0, 15} -> {{0, -I}, {-I, 0}},
    {1, 22} -> {{1, 0}, {0, -1}}, {1, 23} -> {{-1, 0}, {0, 1}},
    {1, 19} -> {{0, -I}, {I, 0}}, {1, 18} -> {{0, I}, {-I, 0}}|>, Key[{inv, i}]]];

littleMatrix["C2v", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{If[inv === 0, 1, -1]}},
  "B1", {{signIn[{1, 22}, i]}},
  "B2", {{signIn[{1, 22}, i] If[inv === 1, -1, 1]}}];

littleMatrix["C3v", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{If[inv === 0, 1, -1]}},
  "E2", Lookup[<|
    {0, 1} -> {{1, 0}, {0, 1}},
    {0, 3} -> {{-1/2, -I Sqrt[3]/2}, {-I Sqrt[3]/2, -1/2}},
    {0, 2} -> {{-1/2, I Sqrt[3]/2}, {I Sqrt[3]/2, -1/2}},
    {1, 19} -> {{-1, 0}, {0, 1}},
    {1, 21} -> {{1/2, -I Sqrt[3]/2}, {I Sqrt[3]/2, -1/2}},
    {1, 17} -> {{1/2, I Sqrt[3]/2}, {-I Sqrt[3]/2, -1/2}}|>, Key[{inv, i}]]];

littleMatrix[group : ("C2nm0" | "C2nnm"), irrep_, inv_, i_] := Switch[irrep,
  "A", {{1}},
  "B", {{If[inv === 0, 1, -1]}}];

littleMatrix["C1", "A", inv_, i_] := {{1}};

littleMatrix["C4vD", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{signIn[{1, 48, 24, 15, 14, 38, 39, 25}, i]}},
  "B1", {{signIn[{1, 48, 24, 46, 47, 22, 23, 25}, i]}},
  "B2", {{signIn[{1, 48, 24, 42, 43, 18, 19, 25}, i]}},
  "E2", Which[
    MemberQ[{1, 25}, i], sigma0, MemberQ[{48, 24}, i], -sigma0,
    MemberQ[{15, 39}, i], I sigma3, MemberQ[{14, 38}, i], -I sigma3,
    MemberQ[{46, 22}, i], sigma1, MemberQ[{47, 23}, i], -sigma1,
    MemberQ[{42, 18}, i], -sigma2, MemberQ[{43, 19}, i], sigma2],
  (* G1, G2: the O^D matrix, with the sign flipped on the listed elements *)
  "G1", -signIn[{46, 47, 22, 23, 42, 43, 18, 19}, i] g1Matrix[i],
  "G2", -signIn[{15, 14, 38, 39, 42, 43, 18, 19}, i] g1Matrix[i]];

littleMatrix["C2vD", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{signIn[{1, 40, 16, 25}, i]}},
  "B1", {{signIn[{1, 46, 22, 25}, i]}},
  "B2", {{signIn[{1, 41, 17, 25}, i]}},
  "G1", g1Matrix[i]];

littleMatrix["C3vD", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{signIn[{1, 3, 2, 26, 27, 25}, i]}},
  "K1", {{Which[MemberQ[{1, 26, 27}, i], 1, MemberQ[{3, 2, 25}, i], -1,
    MemberQ[{41, 19, 21}, i], I, MemberQ[{43, 45, 17}, i], -I]}},
  "K2", {{Which[MemberQ[{1, 26, 27}, i], 1, MemberQ[{3, 2, 25}, i], -1,
    MemberQ[{43, 45, 17}, i], I, MemberQ[{41, 19, 21}, i], -I]}},
  "E2", Which[
    MemberQ[{1, 25}, i], xMatrix[1], MemberQ[{3, 27}, i], xMatrix[3],
    MemberQ[{2, 26}, i], xMatrix[2], MemberQ[{41, 17}, i], -xMatrix[4],
    MemberQ[{19, 43}, i], -xMatrix[5], MemberQ[{21, 45}, i], -xMatrix[6]],
  "G1", If[inv === 1, -1, 1] g1Matrix[i]];

littleMatrix["C2nm0D", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{signIn[{1, 25}, i]}},
  "K1", {{Lookup[<|1 -> 1, 25 -> -1, 48 -> I, 24 -> -I|>, i]}},
  "K2", {{Lookup[<|1 -> 1, 25 -> -1, 24 -> I, 48 -> -I|>, i]}}];

littleMatrix["C2nnmD", irrep_, inv_, i_] := Switch[irrep,
  "A1", {{1}},
  "A2", {{signIn[{1, 25}, i]}},
  "K1", {{Lookup[<|1 -> 1, 25 -> -1, 43 -> I, 19 -> -I|>, i]}},
  "K2", {{Lookup[<|1 -> 1, 25 -> -1, 19 -> I, 43 -> -I|>, i]}}];

littleMatrix["C1D", irrep_, inv_, i_] := Switch[irrep,
  "A", {{1}},
  "K", {{If[i === 1, 1, -1]}}];


(* -------------------------------------------------------------------------- *)
(*  IrrepMatrix                                                               *)
(* -------------------------------------------------------------------------- *)

IrrepMatrix[group_String, irrep_String, inv : (0 | 1), i_Integer] := Module[{members},
  If[IrrepDimension[group, irrep] === $Failed, Return[$Failed]];
  If[MemberQ[{"Oh", "OhD"}, group], Return[cubicMatrix[group, irrep, i]]];
  members = LittleGroupElements[group][If[inv === 0, "+", "-"]];
  If[! MemberQ[members, i],
    Message[DistillIrrep::element, i, inv, group]; Return[$Failed]];
  littleMatrix[group, irrep, inv, i]
];


(* -------------------------------------------------------------------------- *)
(*  Lattice Wigner D (OpTion's MyD and MyDD)                                  *)
(* -------------------------------------------------------------------------- *)

(* elements of O where OpTion's MyD keeps the sign for half-integer j *)
myDKeep = {1, 2, 3, 4, 8, 9, 10, 14, 15, 16, 20, 21, 22, 23, 28, 29, 30, 31, 36, 37,
  38, 39, 40, 41};

(* elements of O^D where OpTion's MyDD flips the sign for half-integer j *)
myDDFlip = Join[{2, 4, 12, 16, 18, 20, 21, 23, 24},
  {2, 4, 12, 16, 18, 20, 21, 23, 24} + 24];

eulerOf[group_String, i_Integer] := eulerOf[group, i] =
  Simplify[EulerAngles[RotationOf[group, i]]];

WignerDLattice[j_, m_, mp_, i_Integer, double : (True | False)] := Module[
  {sign, group, euler},
  If[double,
    group = "OhD";
    sign = If[! IntegerQ[j] && MemberQ[myDDFlip, i], -1, 1];
    If[! IntegerQ[j] && 25 <= i <= 48, sign = -sign],
    group = "Oh";
    sign = If[! IntegerQ[j] && ! MemberQ[myDKeep, i], -1, 1]];
  euler = eulerOf[group, i];
  sign WignerD[{j, m, mp}, -euler[[1]], -euler[[2]], -euler[[3]]]
];


(* -------------------------------------------------------------------------- *)
(*  Subduction (OpTion's subduction and subductionLittle)                     *)
(*  [HSC] Dudek et al., PRD 82 (2010) 034508; T1, T2 for J >= 3 as Prelovsek  *)
(*  et al., JHEP 2017, appendix B.4.                                          *)
(* -------------------------------------------------------------------------- *)

subductionTable = <|
  {0, "A1"} -> {{1}},
  {1, "T1"} -> {{-1/Sqrt[2], 0, 1/Sqrt[2]}, {1/Sqrt[2], 0, 1/Sqrt[2]}, {0, 1, 0}},
  {2, "T2"} -> {{0, 1/Sqrt[2], 0, 1/Sqrt[2], 0}, {0, 1/Sqrt[2], 0, -1/Sqrt[2], 0},
    {1/Sqrt[2], 0, 0, 0, -1/Sqrt[2]}},
  {2, "E"} -> {{0, 0, 1, 0, 0}, {1/Sqrt[2], 0, 0, 0, 1/Sqrt[2]}},
  {3, "T1"} -> {
    {Sqrt[5/16], 0, -Sqrt[3/16], 0, Sqrt[3/16], 0, -Sqrt[5/16]},
    {Sqrt[5/16], 0, Sqrt[3/16], 0, Sqrt[3/16], 0, Sqrt[5/16]},
    {0, 0, 0, -1, 0, 0, 0}},
  {3, "T2"} -> {
    {Sqrt[3/16], 0, Sqrt[5/16], 0, -Sqrt[5/16], 0, -Sqrt[3/16]},
    {-Sqrt[3/16], 0, Sqrt[5/16], 0, Sqrt[5/16], 0, -Sqrt[3/16]},
    {0, -1/Sqrt[2], 0, 0, 0, -1/Sqrt[2], 0}},
  {3, "A2"} -> {{0, 1/Sqrt[2], 0, 0, 0, -1/Sqrt[2], 0}},
  {4, "A1"} -> {{Sqrt[5/24], 0, 0, 0, Sqrt[7/12], 0, 0, 0, Sqrt[5/24]}},
  {4, "T1"} -> {
    {0, Sqrt[1/16], 0, Sqrt[7/16], 0, Sqrt[7/16], 0, 1/Sqrt[16], 0},
    {0, Sqrt[1/16], 0, -Sqrt[7/16], 0, Sqrt[7/16], 0, -1/Sqrt[16], 0},
    {1/Sqrt[2], 0, 0, 0, 0, 0, 0, 0, -1/Sqrt[2]}},
  {4, "T2"} -> {
    {0, Sqrt[7/16], 0, -Sqrt[1/16], 0, -Sqrt[1/16], 0, Sqrt[7/16], 0},
    {0, -Sqrt[7/16], 0, -Sqrt[1/16], 0, Sqrt[1/16], 0, Sqrt[7/16], 0},
    {0, 0, 1/Sqrt[2], 0, 0, 0, -1/Sqrt[2], 0, 0}},
  {4, "E"} -> {
    {Sqrt[7/24], 0, 0, 0, -Sqrt[5/12], 0, 0, 0, Sqrt[7/24]},
    {0, 0, 1/Sqrt[2], 0, 0, 0, 1/Sqrt[2], 0, 0}},
  {1/2, "G1"} -> {{1, 0}, {0, 1}},
  {3/2, "H"} -> IdentityMatrix[4],
  {5/2, "H"} -> {
    {0, Sqrt[1/6], 0, 0, 0, Sqrt[5/6]}, {0, 0, -1, 0, 0, 0}, {0, 0, 0, 1, 0, 0},
    {-Sqrt[5/6], 0, 0, 0, -Sqrt[1/6], 0}},
  {5/2, "G2"} -> {{Sqrt[1/6], 0, 0, 0, -Sqrt[5/6], 0},
    {0, -Sqrt[5/6], 0, 0, 0, Sqrt[1/6]}}
|>;

SubductionMatrix[key : {_, _String}] :=
  Lookup[subductionTable, Key[key], Missing["NoSubduction", key]];


(* helicity subduction for little groups: index sets {group, irrep, row, |lambda|} *)
subductionPlusSign = {{"C4v", "E2", 1, 1}, {"C4v", "B1", 1, 2}, {"C4v", "E2", 1, 3},
  {"C4v", "A1", 1, 4}, {"C2v", "B1", 1, 1}, {"C2v", "A1", 1, 2}, {"C2v", "B1", 1, 3},
  {"C2v", "A1", 1, 4}, {"C3v", "E2", 1, 1}, {"C3v", "A2", 1, 3}, {"C3v", "E2", 2, 4}};
subductionMinusSign = {{"C4v", "E2", 2, 1}, {"C4v", "B2", 1, 2}, {"C4v", "A2", 1, 4},
  {"C2v", "B2", 1, 1}, {"C2v", "A2", 1, 2}, {"C2v", "B2", 1, 3}, {"C2v", "A2", 1, 4},
  {"C3v", "E2", 2, 1}, {"C3v", "E2", 1, 2}, {"C3v", "A1", 1, 3}, {"C3v", "E2", 1, 4}};

SubductionLittle[group_String, irrep_String, r_Integer, etaTilde_, lambda_] := Module[
  {indices, up, down},
  indices = {group, irrep, r, Abs[lambda]};
  up = KroneckerDelta[Sign[lambda], 1];
  down = KroneckerDelta[Sign[lambda], -1];
  Which[
    MemberQ[{{"C4v", "A1", 1, 0}, {"C2v", "A1", 1, 0}, {"C3v", "A1", 1, 0}}, indices] &&
      etaTilde === 1, 1,
    MemberQ[{{"C4v", "A2", 1, 0}, {"C2v", "A2", 1, 0}, {"C3v", "A2", 1, 0}}, indices] &&
      etaTilde === -1, 1,
    MemberQ[subductionPlusSign, indices], (up + etaTilde down)/Sqrt[2],
    MemberQ[subductionMinusSign, indices], (up - etaTilde down)/Sqrt[2],
    indices === {"C4v", "E2", 2, 3}, (-up + etaTilde down)/Sqrt[2],
    indices === {"C3v", "E2", 2, 2}, (-up - etaTilde down)/Sqrt[2],
    True, 0]
];


End[];
EndPackage[];
