(* --------------------------------------------------------------------
 * Copyright (c) - 2017--2021 - Xavier Allamigeon <xavier.allamigeon at inria.fr>
 * Copyright (c) - 2017--2021 - Ricardo D. Katz <katz@cifasis-conicet.gov.ar>
 * Copyright (c) - 2019--2021 - Pierre-Yves Strub <pierre-yves@strub.nu>
 *
 * Distributed under the terms of the CeCILL-B-V1 license
 * -------------------------------------------------------------------- *)

(* -------------------------------------------------------------------- *)
From mathcomp Require Import boot ssralg ssrnum matrix vector order.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Lemma ord1_eq0 (i: 'I_1) : (i = ord0).
Proof.
apply/ord_inj => /=.
by move: (ltn_ord i); rewrite ltnS leqn0 => /eqP.
Qed.

Lemma intro_existsT (T: Type) (P: T -> Prop) (b: bool) (H: reflect (exists x, P x) b) (x: T):
  P x -> b.
Proof.
by move => Hx; apply/H; exists x.
Qed.

Section EnumValMap.

Context {p : nat} (S : {set 'I_p}) (T : Type) (f : 'I_p -> T).

Lemma enum_val_map : [seq f (enum_val i) | i <- enum 'I_#|S|] = [seq f i | i in S].
Proof.
move: (erefl #|S|); case: {2}#|S|=> [S0| n Ssn].
- have ->: enum 'I_#|S| = [::] by rewrite [enum _]size0nil ?size_enum_ord.
  rewrite (cards0_eq S0) /=.
  by apply/esym/size0nil; rewrite size_map -cardE cards0.
- have ltnS: (0 < #|S|)%nat by rewrite Ssn ltnS leq0n.
  have ord0S := Ordinal ltnS.
  pose f0 := f (enum_val ord0S).
  apply: (eq_from_nth (x0:=f0)).
  + by rewrite /image_mem !size_map -enumT ?size_enum_ord -cardE.
  + move=> i; rewrite size_map size_enum_ord=> i_ltnS.
    rewrite !(nth_map (enum_val ord0S)) -?cardE //.
    rewrite (nth_map ord0S) ?size_enum_ord //.
    congr f.
    transitivity (nth (enum_val ord0S) (enum S) (nth ord0S (enum 'I_#|S|) i)).
    * exact: enum_val_nth.
    * by rewrite (nth_enum_ord _ i_ltnS).
Qed.

End EnumValMap.
