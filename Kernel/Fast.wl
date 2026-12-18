(* ::Package:: *)

(* ========================================================================== *)
(*  Fast mode: transition operators on a momentum orbit (the method of mhi,   *)
(*  Detmold et al.), in exact arithmetic.                                     *)
(*                                                                            *)
(*  For one orbit of momentum tuples, the basis states are                    *)
(*  |p_1 ... p_n ; m_1 ... m_n> (m = spherical spin component), and every     *)
(*  group element g acts as a matrix D(g):                                    *)
(*    D(g)|p, m> = (prod eta_k if g has parity)                               *)
(*                 sum_m' |R p, m'> prod_k conj(D^{s_k}_{m'_k m_k}(g))        *)
(*  (the same action as the compatibility projection). With                   *)
(*    T_mu = (d / |G|) sum_g Gamma_{mu 1}(g) D(g)                             *)
(*  (OpTion's convention, no complex conjugate on Gamma):                     *)
(*    multiplicity = rank of T_1,                                             *)
(*    copy kappa   = v_kappa, a row-reduced basis of the column space of T_1, *)
(*    row mu of copy kappa = T_mu . v_kappa.                                  *)
(*  One small exact linear-algebra problem per orbit replaces one symbolic    *)
(*  projection and one rank test per seed.                                    *)
(* ========================================================================== *)

BeginPackage["DistillIrrep`"];

OrbitRepresentation::usage = "OrbitRepresentation[ptot, moms, hadrons] gives " <>
  "{basisKeys, dList}: the basis states {momenta, spin components} of the orbit of " <>
  "moms under the little group of ptot, and the matrix D(g) of every group element " <>
  "(elements without parity first, then with parity, in LittleGroupElements order).";
TransitionOperators::usage = "TransitionOperators[group, irrep, dList] gives the " <>
  "matrices T_mu = (d/|G|) sum_g Gamma_{mu 1}(g) D(g), mu = 1 ... d.";

DistillIrrep::dlist = "Expected `1` matrices D(g) for `2`, got `3`.";

Begin["`Private`"];


(* -------------------------------------------------------------------------- *)
(*  Orbit and its representation                                              *)
(* -------------------------------------------------------------------------- *)

(* group elements as {index, +1 or -1 (parity)} in LittleGroupElements order *)
signedElements[group_] := Module[{elements},
  elements = LittleGroupElements[group];
  Join[Table[{i, 1}, {i, elements["+"]}], Table[{i, -1}, {i, elements["-"]}]]
];

(* momentum tuples of the orbit of moms, moms first *)
orbitMomenta[group_, moms_] := DeleteDuplicates[Prepend[
  Table[
    With[{rotation = RotationOf["OhD", element[[1]]]},
      Table[element[[2]] rotation . p, {p, moms}]],
    {element, signedElements[group]}],
  moms]];

(* conj(D^s_{m' m}(g)) as a matrix over m', m = -s ... s; ComplexExpand turns  *)
(* phases like E^(I Pi/4) into algebraic numbers, so zero tests are exact     *)
spinMatrix[s_, i_, double_] := spinMatrix[s, i, double] = Table[
  Simplify[ComplexExpand[Conjugate[WignerDLattice[s, mp, m, i, double]]]],
  {mp, -s, s}, {m, -s, s}];

(* orbit: the momentum tuples of one orbit (orbitMomenta), computed once *)
orbitRepresentation[group_, orbit_, specs_, wignerDouble_] := Module[
  {spins, etas, spinTuples, keys, index, n, dList},
  spins = specs[[All, 2]];
  etas = specs[[All, 3]];
  spinTuples = Tuples[Table[Range[-s, s], {s, spins}]];
  keys = Flatten[Table[{mt, st}, {mt, orbit}, {st, spinTuples}], 1];
  index = AssociationThread[keys -> Range[Length[keys]]];
  n = Length[keys];
  dList = Table[
    Module[{i, sign, rotation, matrices, eta, rules},
      {i, sign} = element;
      rotation = RotationOf["OhD", i];
      matrices = Table[spinMatrix[s, i, wignerDouble], {s, spins}];
      eta = If[sign === -1, Apply[Times, etas], 1];
      rules = Flatten[Table[
        Module[{outMoms, coefficient},
          outMoms = Table[sign rotation . p, {p, key[[1]]}];
          Table[
            coefficient = eta Product[
              matrices[[k]][[out[[k]] + spins[[k]] + 1,
                key[[2, k]] + spins[[k]] + 1]],
              {k, Length[spins]}];
            If[coefficient === 0, Nothing,
              {index[{outMoms, out}], index[key]} -> coefficient],
            {out, spinTuples}]],
        {key, keys}], 1];
      SparseArray[rules, {n, n}]],
    {element, signedElements[group]}];
  {keys, dList}
];

OrbitRepresentation[ptot_List, moms_List, hadrons_List] := Module[{specs, double, group},
  specs = Table[HadronSpec[h], {h, hadrons}];
  If[MemberQ[specs, $Failed], Return[$Failed]];
  If[Total[moms] =!= ptot, Message[DistillIrrep::ptot, moms, ptot]; Return[$Failed]];
  double = ! IntegerQ[Total[specs[[All, 2]]]];
  group = LittleGroup[ptot, double];
  If[group === $Failed, Return[$Failed]];
  orbitRepresentation[group, orbitMomenta[group, moms], specs,
    Length[hadrons] =!= 2 || double]
];


(* -------------------------------------------------------------------------- *)
(*  Transition operators                                                      *)
(* -------------------------------------------------------------------------- *)

simplifyMatrix[m_SparseArray] := SparseArray[
  Table[rule[[1]] -> Simplify[rule[[2]]], {rule, Most[ArrayRules[m]]}], Dimensions[m]];

TransitionOperators[group_String, irrep_String, dList_List] := Module[
  {base, eta, elements, dimension, order},
  {base, eta} = splitIrrep[group, irrep];
  If[eta === None || ! MemberQ[IrrepNames[group], base],
    Message[DistillIrrep::irrep, irrep, group]; Return[$Failed]];
  elements = signedElements[group];
  If[Length[dList] =!= Length[elements],
    Message[DistillIrrep::dlist, Length[elements], group, Length[dList]];
    Return[$Failed]];
  dimension = IrrepDimension[group, base];
  order = Length[elements];
  Table[
    simplifyMatrix[(dimension / order) Sum[
      If[elements[[a, 2]] === 1,
        IrrepMatrix[group, base, 0, elements[[a, 1]]][[mu, 1]],
        eta IrrepMatrix[group, base, 1, elements[[a, 1]]][[mu, 1]]] dList[[a]],
      {a, order}]],
    {mu, dimension}]
];


(* -------------------------------------------------------------------------- *)
(*  Operators of one orbit                                                    *)
(* -------------------------------------------------------------------------- *)

(* coefficient vector over the basis states -> term table (Cartesian keys),   *)
(* scaled so that the first coefficient is 1                                  *)
vectorTerms[vector_, keys_, specs_] := Module[{expression, table},
  expression = Sum[
    If[PossibleZeroQ[vector[[j]]], 0,
      vector[[j]] Product[
        field[k, optionLetter[specs[[k]]], specs[[k, 2]], keys[[j, 2, k]]][keys[[j, 1, k]]],
        {k, Length[specs]}]],
    {j, Length[keys]}];
  table = Select[Map[Simplify, componentTerms[toComponents[expression]]],
    Function[c, ! PossibleZeroQ[c]]];
  If[table === <||>, table, Map[Simplify, table / First[table]]]
];

orbitOperators[group_, irrep_, row_, orbit_, specs_, wignerDouble_] := Module[
  {keys, dList, transitions, copies},
  {keys, dList} = orbitRepresentation[group, orbit, specs, wignerDouble];
  transitions = TransitionOperators[group, irrep, dList];
  (* copies: row-reduced basis of the column space of T_1 *)
  copies = Select[
    RowReduce[Transpose[Normal[transitions[[1]]]],
      ZeroTest -> Function[x, PossibleZeroQ[x]]],
    Function[v, ! AllTrue[v, PossibleZeroQ]]];
  Table[vectorTerms[Normal[transitions[[row]]] . v, keys, specs], {v, copies}]
];


(* -------------------------------------------------------------------------- *)
(*  AllOperators, "Mode" -> "Fast"                                            *)
(* -------------------------------------------------------------------------- *)

fastAllOperators[ptot_, irrep_, row_, MaxMomSq_, hadrons_, parallel_] := Module[
  {specs, seeds, check, group, wignerDouble, covered, representatives, project, tables},
  specs = Table[HadronSpec[h], {h, hadrons}];
  seeds = seedList[ptot, MaxMomSq, specs];
  If[seeds === {}, Return[{}]];
  check = projectionSetup[ptot, irrep, row, seeds[[1, 1]], hadrons, seeds[[1, 2]]];
  If[check === $Failed, Return[$Failed]];
  group = check["Group"];
  wignerDouble = Length[hadrons] =!= 2 || check["Double"];
  (* the orbits, in seed order, each computed once *)
  covered = <||>;
  representatives = {};
  Do[
    If[! KeyExistsQ[covered, seed[[1]]],
      With[{orbit = orbitMomenta[group, seed[[1]]]},
        AppendTo[representatives, orbit];
        Do[covered[mt] = True, {mt, orbit}]]],
    {seed, seeds}];
  project = With[{g = group, ir = irrep, r = row, s = specs, w = wignerDouble},
    Function[orbit, orbitOperators[g, ir, r, orbit, s, w]]];
  tables = If[TrueQ[parallel],
    prepareSubkernels[];
    ParallelMap[project, representatives, Method -> "FinestGrained"],
    Map[project, representatives]];
  Table[
    Operator[<|"Hadrons" -> specs, "Irrep" -> {ptot, irrep, row}, "Terms" -> table|>],
    {table, Flatten[tables, 1]}]
];


End[];
EndPackage[];
