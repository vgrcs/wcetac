
(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Grammar for the declared numeric assembly syntax. Semantic support and
   layout are checked separately by AssemblyLayout. Every statement ends at
   a newline or semicolon; an explicit final end token consumes the input. *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import AssemblySyntax.
Import ListNotations.


From Coq Require Extraction.
From Coq.Lists Require List.
From Coq.PArith Require Import BinPos.
From Coq.NArith Require Import BinNat.
From MenhirLib Require Main.
From MenhirLib Require Version.
Import List.ListNotations.

Definition version_check : unit := MenhirLib.Version.require_20260209.

Unset Elimination Schemes.

Inductive token : Type :=
| STOP : (unit)%type -> token
| RBRACKET : (unit)%type -> token
| NAME : (string)%type -> token
| LBRACKET : (unit)%type -> token
| INTEGER : (Z)%type -> token
| HASH : (unit)%type -> token
| EOL : (unit)%type -> token
| EOF : (unit)%type -> token
| COMMA : (unit)%type -> token
| COLON : (unit)%type -> token.

Module Import Gram <: MenhirLib.Grammar.T.

Local Obligation Tactic := let x := fresh in intro x; case x; reflexivity.

Inductive terminal' : Set :=
| COLON't
| COMMA't
| EOF't
| EOL't
| HASH't
| INTEGER't
| LBRACKET't
| NAME't
| RBRACKET't
| STOP't.
Definition terminal := terminal'.

Global Program Instance terminalNum : MenhirLib.Alphabet.Numbered terminal :=
  { inj := fun x => match x return _ with
    | COLON't => 1%positive
    | COMMA't => 2%positive
    | EOF't => 3%positive
    | EOL't => 4%positive
    | HASH't => 5%positive
    | INTEGER't => 6%positive
    | LBRACKET't => 7%positive
    | NAME't => 8%positive
    | RBRACKET't => 9%positive
    | STOP't => 10%positive
    end;
    surj := (fun n => match n return _ with
    | 1%positive => COLON't
    | 2%positive => COMMA't
    | 3%positive => EOF't
    | 4%positive => EOL't
    | 5%positive => HASH't
    | 6%positive => INTEGER't
    | 7%positive => LBRACKET't
    | 8%positive => NAME't
    | 9%positive => RBRACKET't
    | 10%positive => STOP't
    | _ => COLON't
    end)%Z;
    inj_bound := 10%positive }.
Global Instance TerminalAlph : MenhirLib.Alphabet.Alphabet terminal := _.

Inductive nonterminal' : Set :=
| argument'nt
| arguments'nt
| document'nt
| lines'nt
| operands'nt
| statement'nt.
Definition nonterminal := nonterminal'.

Global Program Instance nonterminalNum : MenhirLib.Alphabet.Numbered nonterminal :=
  { inj := fun x => match x return _ with
    | argument'nt => 1%positive
    | arguments'nt => 2%positive
    | document'nt => 3%positive
    | lines'nt => 4%positive
    | operands'nt => 5%positive
    | statement'nt => 6%positive
    end;
    surj := (fun n => match n return _ with
    | 1%positive => argument'nt
    | 2%positive => arguments'nt
    | 3%positive => document'nt
    | 4%positive => lines'nt
    | 5%positive => operands'nt
    | 6%positive => statement'nt
    | _ => argument'nt
    end)%Z;
    inj_bound := 6%positive }.
Global Instance NonTerminalAlph : MenhirLib.Alphabet.Alphabet nonterminal := _.

Include MenhirLib.Grammar.Symbol.

Definition terminal_semantic_type (t:terminal) : Type:=
  match t with
  | STOP't => (unit)%type
  | RBRACKET't => (unit)%type
  | NAME't => (string)%type
  | LBRACKET't => (unit)%type
  | INTEGER't => (Z)%type
  | HASH't => (unit)%type
  | EOL't => (unit)%type
  | EOF't => (unit)%type
  | COMMA't => (unit)%type
  | COLON't => (unit)%type
  end.

Definition nonterminal_semantic_type (nt:nonterminal) : Type:=
  match nt with
  | statement'nt => (asm_statement)%type
  | operands'nt => (list asm_operand)%type
  | lines'nt => (list asm_statement)%type
  | document'nt => (list asm_statement)%type
  | arguments'nt => (list asm_operand)%type
  | argument'nt => (asm_operand)%type
  end.

Definition symbol_semantic_type (s:symbol) : Type:=
  match s with
  | T t => terminal_semantic_type t
  | NT nt => nonterminal_semantic_type nt
  end.

Definition token := token.

Definition token_term (tok : token) : terminal :=
  match tok with
  | STOP _ => STOP't
  | RBRACKET _ => RBRACKET't
  | NAME _ => NAME't
  | LBRACKET _ => LBRACKET't
  | INTEGER _ => INTEGER't
  | HASH _ => HASH't
  | EOL _ => EOL't
  | EOF _ => EOF't
  | COMMA _ => COMMA't
  | COLON _ => COLON't
  end.

Definition token_sem (tok : token) : symbol_semantic_type (T (token_term tok)) :=
  match tok with
  | STOP x => x
  | RBRACKET x => x
  | NAME x => x
  | LBRACKET x => x
  | INTEGER x => x
  | HASH x => x
  | EOL x => x
  | EOF x => x
  | COMMA x => x
  | COLON x => x
  end.

Inductive production' : Set :=
| Prod'statement'1
| Prod'statement'0
| Prod'operands'1
| Prod'operands'0
| Prod'lines'2
| Prod'lines'1
| Prod'lines'0
| Prod'document'0
| Prod'arguments'1
| Prod'arguments'0
| Prod'argument'6
| Prod'argument'5
| Prod'argument'4
| Prod'argument'3
| Prod'argument'2
| Prod'argument'1
| Prod'argument'0.
Definition production := production'.

Global Program Instance productionNum : MenhirLib.Alphabet.Numbered production :=
  { inj := fun x => match x return _ with
    | Prod'statement'1 => 1%positive
    | Prod'statement'0 => 2%positive
    | Prod'operands'1 => 3%positive
    | Prod'operands'0 => 4%positive
    | Prod'lines'2 => 5%positive
    | Prod'lines'1 => 6%positive
    | Prod'lines'0 => 7%positive
    | Prod'document'0 => 8%positive
    | Prod'arguments'1 => 9%positive
    | Prod'arguments'0 => 10%positive
    | Prod'argument'6 => 11%positive
    | Prod'argument'5 => 12%positive
    | Prod'argument'4 => 13%positive
    | Prod'argument'3 => 14%positive
    | Prod'argument'2 => 15%positive
    | Prod'argument'1 => 16%positive
    | Prod'argument'0 => 17%positive
    end;
    surj := (fun n => match n return _ with
    | 1%positive => Prod'statement'1
    | 2%positive => Prod'statement'0
    | 3%positive => Prod'operands'1
    | 4%positive => Prod'operands'0
    | 5%positive => Prod'lines'2
    | 6%positive => Prod'lines'1
    | 7%positive => Prod'lines'0
    | 8%positive => Prod'document'0
    | 9%positive => Prod'arguments'1
    | 10%positive => Prod'arguments'0
    | 11%positive => Prod'argument'6
    | 12%positive => Prod'argument'5
    | 13%positive => Prod'argument'4
    | 14%positive => Prod'argument'3
    | 15%positive => Prod'argument'2
    | 16%positive => Prod'argument'1
    | 17%positive => Prod'argument'0
    | _ => Prod'statement'1
    end)%Z;
    inj_bound := 17%positive }.
Global Instance ProductionAlph : MenhirLib.Alphabet.Alphabet production := _.

Definition prod_contents (p:production) :
  { p:nonterminal * list symbol &
    MenhirLib.Grammar.arrows_right
      (symbol_semantic_type (NT (fst p)))
      (List.map symbol_semantic_type (snd p)) }
 :=
  let box := existT (fun p =>
    MenhirLib.Grammar.arrows_right
      (symbol_semantic_type (NT (fst p)))
      (List.map symbol_semantic_type (snd p)) )
  in
  match p with
  | Prod'argument'0 => box
    (argument'nt, [T NAME't]%list)
    (fun _1 =>
( AsmName _1 )
)
  | Prod'argument'1 => box
    (argument'nt, [T INTEGER't]%list)
    (fun _1 =>
( AsmInteger _1 )
)
  | Prod'argument'2 => box
    (argument'nt, [T INTEGER't; T HASH't]%list)
    (fun _2 _1 =>
( AsmImmediate _2 )
)
  | Prod'argument'3 => box
    (argument'nt, [T INTEGER't; T HASH't; T NAME't]%list)
    (fun _3 _2 _1 =>
( AsmShift _1 (AsmImmediate _3) )
)
  | Prod'argument'4 => box
    (argument'nt, [T NAME't; T NAME't]%list)
    (fun _2 _1 =>
( AsmShift _1 (AsmName _2) )
)
  | Prod'argument'5 => box
    (argument'nt, [T RBRACKET't; T NAME't; T LBRACKET't]%list)
    (fun _3 _2 _1 =>
( AsmAddress _2 0 )
)
  | Prod'argument'6 => box
    (argument'nt, [T RBRACKET't; T INTEGER't; T HASH't; T COMMA't; T NAME't; T LBRACKET't]%list)
    (fun _6 _5 _4 _3 _2 _1 =>
( AsmAddress _2 _5 )
)
  | Prod'arguments'0 => box
    (arguments'nt, [NT argument'nt]%list)
    (fun _1 =>
( [_1] )
)
  | Prod'arguments'1 => box
    (arguments'nt, [NT arguments'nt; T COMMA't; NT argument'nt]%list)
    (fun _3 _2 _1 =>
( _1 :: _3 )
)
  | Prod'document'0 => box
    (document'nt, [T EOF't; NT lines'nt]%list)
    (fun _2 _1 =>
( _1 )
)
  | Prod'lines'0 => box
    (lines'nt, []%list)
    (
( [] )
)
  | Prod'lines'1 => box
    (lines'nt, [NT lines'nt; T EOL't]%list)
    (fun _2 _1 =>
( _2 )
)
  | Prod'lines'2 => box
    (lines'nt, [NT lines'nt; T EOL't; NT statement'nt]%list)
    (fun _3 _2 _1 =>
( _1 :: _3 )
)
  | Prod'operands'0 => box
    (operands'nt, []%list)
    (
( [] )
)
  | Prod'operands'1 => box
    (operands'nt, [NT arguments'nt]%list)
    (fun _1 =>
( _1 )
)
  | Prod'statement'0 => box
    (statement'nt, [T COLON't; T NAME't]%list)
    (fun _2 _1 =>
( AsmLabel _1 )
)
  | Prod'statement'1 => box
    (statement'nt, [NT operands'nt; T NAME't]%list)
    (fun _2 _1 =>
( AsmCommand _1 _2 )
)
  end.

Definition prod_lhs (p:production) :=
  fst (projT1 (prod_contents p)).
Definition prod_rhs_rev (p:production) :=
  snd (projT1 (prod_contents p)).
Definition prod_action (p:production) :=
  projT2 (prod_contents p).

Include MenhirLib.Grammar.Defs.

End Gram.

Module Aut <: MenhirLib.Automaton.T.

Local Obligation Tactic := let x := fresh in intro x; case x; reflexivity.

Module Gram := Gram.
Module GramDefs := Gram.

Definition nullable_nterm (nt:nonterminal) : bool :=
  match nt with
  | statement'nt => false
  | operands'nt => true
  | lines'nt => true
  | document'nt => false
  | arguments'nt => false
  | argument'nt => false
  end.

Definition first_nterm (nt:nonterminal) : list terminal :=
  match nt with
  | statement'nt => [NAME't]%list
  | operands'nt => [NAME't; LBRACKET't; INTEGER't; HASH't]%list
  | lines'nt => [NAME't; EOL't]%list
  | document'nt => [NAME't; EOL't; EOF't]%list
  | arguments'nt => [NAME't; LBRACKET't; INTEGER't; HASH't]%list
  | argument'nt => [NAME't; LBRACKET't; INTEGER't; HASH't]%list
  end.

Inductive noninitstate' : Set :=
| Nis'28
| Nis'27
| Nis'26
| Nis'25
| Nis'24
| Nis'23
| Nis'22
| Nis'21
| Nis'20
| Nis'19
| Nis'18
| Nis'17
| Nis'16
| Nis'15
| Nis'14
| Nis'13
| Nis'12
| Nis'11
| Nis'10
| Nis'9
| Nis'8
| Nis'7
| Nis'6
| Nis'5
| Nis'4
| Nis'3
| Nis'2
| Nis'1.
Definition noninitstate := noninitstate'.

Global Program Instance noninitstateNum : MenhirLib.Alphabet.Numbered noninitstate :=
  { inj := fun x => match x return _ with
    | Nis'28 => 1%positive
    | Nis'27 => 2%positive
    | Nis'26 => 3%positive
    | Nis'25 => 4%positive
    | Nis'24 => 5%positive
    | Nis'23 => 6%positive
    | Nis'22 => 7%positive
    | Nis'21 => 8%positive
    | Nis'20 => 9%positive
    | Nis'19 => 10%positive
    | Nis'18 => 11%positive
    | Nis'17 => 12%positive
    | Nis'16 => 13%positive
    | Nis'15 => 14%positive
    | Nis'14 => 15%positive
    | Nis'13 => 16%positive
    | Nis'12 => 17%positive
    | Nis'11 => 18%positive
    | Nis'10 => 19%positive
    | Nis'9 => 20%positive
    | Nis'8 => 21%positive
    | Nis'7 => 22%positive
    | Nis'6 => 23%positive
    | Nis'5 => 24%positive
    | Nis'4 => 25%positive
    | Nis'3 => 26%positive
    | Nis'2 => 27%positive
    | Nis'1 => 28%positive
    end;
    surj := (fun n => match n return _ with
    | 1%positive => Nis'28
    | 2%positive => Nis'27
    | 3%positive => Nis'26
    | 4%positive => Nis'25
    | 5%positive => Nis'24
    | 6%positive => Nis'23
    | 7%positive => Nis'22
    | 8%positive => Nis'21
    | 9%positive => Nis'20
    | 10%positive => Nis'19
    | 11%positive => Nis'18
    | 12%positive => Nis'17
    | 13%positive => Nis'16
    | 14%positive => Nis'15
    | 15%positive => Nis'14
    | 16%positive => Nis'13
    | 17%positive => Nis'12
    | 18%positive => Nis'11
    | 19%positive => Nis'10
    | 20%positive => Nis'9
    | 21%positive => Nis'8
    | 22%positive => Nis'7
    | 23%positive => Nis'6
    | 24%positive => Nis'5
    | 25%positive => Nis'4
    | 26%positive => Nis'3
    | 27%positive => Nis'2
    | 28%positive => Nis'1
    | _ => Nis'28
    end)%Z;
    inj_bound := 28%positive }.
Global Instance NonInitStateAlph : MenhirLib.Alphabet.Alphabet noninitstate := _.

Definition last_symb_of_non_init_state (noninitstate:noninitstate) : symbol :=
  match noninitstate with
  | Nis'1 => T NAME't
  | Nis'2 => T NAME't
  | Nis'3 => T NAME't
  | Nis'4 => T HASH't
  | Nis'5 => T INTEGER't
  | Nis'6 => T LBRACKET't
  | Nis'7 => T NAME't
  | Nis'8 => T RBRACKET't
  | Nis'9 => T COMMA't
  | Nis'10 => T HASH't
  | Nis'11 => T INTEGER't
  | Nis'12 => T RBRACKET't
  | Nis'13 => T INTEGER't
  | Nis'14 => T HASH't
  | Nis'15 => T INTEGER't
  | Nis'16 => T COLON't
  | Nis'17 => NT operands'nt
  | Nis'18 => NT arguments'nt
  | Nis'19 => NT argument'nt
  | Nis'20 => T COMMA't
  | Nis'21 => NT arguments'nt
  | Nis'22 => T EOL't
  | Nis'23 => NT statement'nt
  | Nis'24 => T EOL't
  | Nis'25 => NT lines'nt
  | Nis'26 => NT lines'nt
  | Nis'27 => NT lines'nt
  | Nis'28 => T EOF't
  end.

Inductive initstate' : Set :=
| Init'0.
Definition initstate := initstate'.

Global Program Instance initstateNum : MenhirLib.Alphabet.Numbered initstate :=
  { inj := fun x => match x return _ with
    | Init'0 => 1%positive
    end;
    surj := (fun n => match n return _ with
    | 1%positive => Init'0
    | _ => Init'0
    end)%Z;
    inj_bound := 1%positive }.
Global Instance InitStateAlph : MenhirLib.Alphabet.Alphabet initstate := _.

Include MenhirLib.Automaton.Types.

Definition start_nt (init:initstate) : nonterminal :=
  match init with
  | Init'0 => document'nt
  end.

Definition action_table (state:state) : action :=
  match state with
  | Init Init'0 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'1 (eq_refl _)
    | EOL't => Shift_act Nis'22 (eq_refl _)
    | EOF't => Reduce_act Prod'lines'0
    | _ => Fail_act
    end)
  | Ninit Nis'1 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'2 (eq_refl _)
    | LBRACKET't => Shift_act Nis'6 (eq_refl _)
    | INTEGER't => Shift_act Nis'13 (eq_refl _)
    | HASH't => Shift_act Nis'14 (eq_refl _)
    | EOL't => Reduce_act Prod'operands'0
    | COLON't => Shift_act Nis'16 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'2 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'3 (eq_refl _)
    | HASH't => Shift_act Nis'4 (eq_refl _)
    | EOL't => Reduce_act Prod'argument'0
    | COMMA't => Reduce_act Prod'argument'0
    | _ => Fail_act
    end)
  | Ninit Nis'3 => Default_reduce_act Prod'argument'4
  | Ninit Nis'4 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | INTEGER't => Shift_act Nis'5 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'5 => Default_reduce_act Prod'argument'3
  | Ninit Nis'6 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'7 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'7 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | RBRACKET't => Shift_act Nis'8 (eq_refl _)
    | COMMA't => Shift_act Nis'9 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'8 => Default_reduce_act Prod'argument'5
  | Ninit Nis'9 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | HASH't => Shift_act Nis'10 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'10 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | INTEGER't => Shift_act Nis'11 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'11 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | RBRACKET't => Shift_act Nis'12 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'12 => Default_reduce_act Prod'argument'6
  | Ninit Nis'13 => Default_reduce_act Prod'argument'1
  | Ninit Nis'14 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | INTEGER't => Shift_act Nis'15 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'15 => Default_reduce_act Prod'argument'2
  | Ninit Nis'16 => Default_reduce_act Prod'statement'0
  | Ninit Nis'17 => Default_reduce_act Prod'statement'1
  | Ninit Nis'18 => Default_reduce_act Prod'operands'1
  | Ninit Nis'19 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | EOL't => Reduce_act Prod'arguments'0
    | COMMA't => Shift_act Nis'20 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'20 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'2 (eq_refl _)
    | LBRACKET't => Shift_act Nis'6 (eq_refl _)
    | INTEGER't => Shift_act Nis'13 (eq_refl _)
    | HASH't => Shift_act Nis'14 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'21 => Default_reduce_act Prod'arguments'1
  | Ninit Nis'22 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'1 (eq_refl _)
    | EOL't => Shift_act Nis'22 (eq_refl _)
    | EOF't => Reduce_act Prod'lines'0
    | _ => Fail_act
    end)
  | Ninit Nis'23 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | EOL't => Shift_act Nis'24 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'24 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | NAME't => Shift_act Nis'1 (eq_refl _)
    | EOL't => Shift_act Nis'22 (eq_refl _)
    | EOF't => Reduce_act Prod'lines'0
    | _ => Fail_act
    end)
  | Ninit Nis'25 => Default_reduce_act Prod'lines'2
  | Ninit Nis'26 => Default_reduce_act Prod'lines'1
  | Ninit Nis'27 => Lookahead_act (fun terminal:terminal =>
    match terminal return lookahead_action terminal with
    | EOF't => Shift_act Nis'28 (eq_refl _)
    | _ => Fail_act
    end)
  | Ninit Nis'28 => Default_reduce_act Prod'document'0
  end.

Definition goto_table (state:state) (nt:nonterminal) :=
  match state, nt return option { s:noninitstate | NT nt = last_symb_of_non_init_state s } with
  | Init Init'0, statement'nt => Some (exist _ Nis'23 (eq_refl _))
  | Init Init'0, lines'nt => Some (exist _ Nis'27 (eq_refl _))
  | Init Init'0, document'nt => None  | Ninit Nis'1, operands'nt => Some (exist _ Nis'17 (eq_refl _))
  | Ninit Nis'1, arguments'nt => Some (exist _ Nis'18 (eq_refl _))
  | Ninit Nis'1, argument'nt => Some (exist _ Nis'19 (eq_refl _))
  | Ninit Nis'20, arguments'nt => Some (exist _ Nis'21 (eq_refl _))
  | Ninit Nis'20, argument'nt => Some (exist _ Nis'19 (eq_refl _))
  | Ninit Nis'22, statement'nt => Some (exist _ Nis'23 (eq_refl _))
  | Ninit Nis'22, lines'nt => Some (exist _ Nis'26 (eq_refl _))
  | Ninit Nis'24, statement'nt => Some (exist _ Nis'23 (eq_refl _))
  | Ninit Nis'24, lines'nt => Some (exist _ Nis'25 (eq_refl _))
  | _, _ => None
  end.

Definition past_symb_of_non_init_state (noninitstate:noninitstate) : list symbol :=
  match noninitstate with
  | Nis'1 => []%list
  | Nis'2 => []%list
  | Nis'3 => [T NAME't]%list
  | Nis'4 => [T NAME't]%list
  | Nis'5 => [T HASH't; T NAME't]%list
  | Nis'6 => []%list
  | Nis'7 => [T LBRACKET't]%list
  | Nis'8 => [T NAME't; T LBRACKET't]%list
  | Nis'9 => [T NAME't; T LBRACKET't]%list
  | Nis'10 => [T COMMA't; T NAME't; T LBRACKET't]%list
  | Nis'11 => [T HASH't; T COMMA't; T NAME't; T LBRACKET't]%list
  | Nis'12 => [T INTEGER't; T HASH't; T COMMA't; T NAME't; T LBRACKET't]%list
  | Nis'13 => []%list
  | Nis'14 => []%list
  | Nis'15 => [T HASH't]%list
  | Nis'16 => [T NAME't]%list
  | Nis'17 => [T NAME't]%list
  | Nis'18 => []%list
  | Nis'19 => []%list
  | Nis'20 => [NT argument'nt]%list
  | Nis'21 => [T COMMA't; NT argument'nt]%list
  | Nis'22 => []%list
  | Nis'23 => []%list
  | Nis'24 => [NT statement'nt]%list
  | Nis'25 => [T EOL't; NT statement'nt]%list
  | Nis'26 => [T EOL't]%list
  | Nis'27 => []%list
  | Nis'28 => [NT lines'nt]%list
  end.
Extract Constant past_symb_of_non_init_state => "fun _ -> assert false".

Definition state_set_1 (s:state) : bool :=
  match s with
  | Init Init'0 | Ninit Nis'22 | Ninit Nis'24 => true
  | _ => false
  end.
Extract Inlined Constant state_set_1 => "assert false".

Definition state_set_2 (s:state) : bool :=
  match s with
  | Ninit Nis'1 | Ninit Nis'20 => true
  | _ => false
  end.
Extract Inlined Constant state_set_2 => "assert false".

Definition state_set_3 (s:state) : bool :=
  match s with
  | Ninit Nis'2 => true
  | _ => false
  end.
Extract Inlined Constant state_set_3 => "assert false".

Definition state_set_4 (s:state) : bool :=
  match s with
  | Ninit Nis'4 => true
  | _ => false
  end.
Extract Inlined Constant state_set_4 => "assert false".

Definition state_set_5 (s:state) : bool :=
  match s with
  | Ninit Nis'6 => true
  | _ => false
  end.
Extract Inlined Constant state_set_5 => "assert false".

Definition state_set_6 (s:state) : bool :=
  match s with
  | Ninit Nis'7 => true
  | _ => false
  end.
Extract Inlined Constant state_set_6 => "assert false".

Definition state_set_7 (s:state) : bool :=
  match s with
  | Ninit Nis'9 => true
  | _ => false
  end.
Extract Inlined Constant state_set_7 => "assert false".

Definition state_set_8 (s:state) : bool :=
  match s with
  | Ninit Nis'10 => true
  | _ => false
  end.
Extract Inlined Constant state_set_8 => "assert false".

Definition state_set_9 (s:state) : bool :=
  match s with
  | Ninit Nis'11 => true
  | _ => false
  end.
Extract Inlined Constant state_set_9 => "assert false".

Definition state_set_10 (s:state) : bool :=
  match s with
  | Ninit Nis'14 => true
  | _ => false
  end.
Extract Inlined Constant state_set_10 => "assert false".

Definition state_set_11 (s:state) : bool :=
  match s with
  | Ninit Nis'1 => true
  | _ => false
  end.
Extract Inlined Constant state_set_11 => "assert false".

Definition state_set_12 (s:state) : bool :=
  match s with
  | Ninit Nis'19 => true
  | _ => false
  end.
Extract Inlined Constant state_set_12 => "assert false".

Definition state_set_13 (s:state) : bool :=
  match s with
  | Ninit Nis'20 => true
  | _ => false
  end.
Extract Inlined Constant state_set_13 => "assert false".

Definition state_set_14 (s:state) : bool :=
  match s with
  | Ninit Nis'23 => true
  | _ => false
  end.
Extract Inlined Constant state_set_14 => "assert false".

Definition state_set_15 (s:state) : bool :=
  match s with
  | Ninit Nis'24 => true
  | _ => false
  end.
Extract Inlined Constant state_set_15 => "assert false".

Definition state_set_16 (s:state) : bool :=
  match s with
  | Ninit Nis'22 => true
  | _ => false
  end.
Extract Inlined Constant state_set_16 => "assert false".

Definition state_set_17 (s:state) : bool :=
  match s with
  | Init Init'0 => true
  | _ => false
  end.
Extract Inlined Constant state_set_17 => "assert false".

Definition state_set_18 (s:state) : bool :=
  match s with
  | Ninit Nis'27 => true
  | _ => false
  end.
Extract Inlined Constant state_set_18 => "assert false".

Definition past_state_of_non_init_state (s:noninitstate) : list (state -> bool) :=
  match s with
  | Nis'1 => [state_set_1]%list
  | Nis'2 => [state_set_2]%list
  | Nis'3 => [state_set_3; state_set_2]%list
  | Nis'4 => [state_set_3; state_set_2]%list
  | Nis'5 => [state_set_4; state_set_3; state_set_2]%list
  | Nis'6 => [state_set_2]%list
  | Nis'7 => [state_set_5; state_set_2]%list
  | Nis'8 => [state_set_6; state_set_5; state_set_2]%list
  | Nis'9 => [state_set_6; state_set_5; state_set_2]%list
  | Nis'10 => [state_set_7; state_set_6; state_set_5; state_set_2]%list
  | Nis'11 => [state_set_8; state_set_7; state_set_6; state_set_5; state_set_2]%list
  | Nis'12 => [state_set_9; state_set_8; state_set_7; state_set_6; state_set_5; state_set_2]%list
  | Nis'13 => [state_set_2]%list
  | Nis'14 => [state_set_2]%list
  | Nis'15 => [state_set_10; state_set_2]%list
  | Nis'16 => [state_set_11; state_set_1]%list
  | Nis'17 => [state_set_11; state_set_1]%list
  | Nis'18 => [state_set_11]%list
  | Nis'19 => [state_set_2]%list
  | Nis'20 => [state_set_12; state_set_2]%list
  | Nis'21 => [state_set_13; state_set_12; state_set_2]%list
  | Nis'22 => [state_set_1]%list
  | Nis'23 => [state_set_1]%list
  | Nis'24 => [state_set_14; state_set_1]%list
  | Nis'25 => [state_set_15; state_set_14; state_set_1]%list
  | Nis'26 => [state_set_16; state_set_1]%list
  | Nis'27 => [state_set_17]%list
  | Nis'28 => [state_set_18; state_set_17]%list
  end.
Extract Constant past_state_of_non_init_state => "fun _ -> assert false".

Definition items_of_state (s:state): list item := []%list.
Extract Constant items_of_state => "fun _ -> assert false".

Definition N_of_state (s:state) : N :=
  match s with
  | Init Init'0 => 0%N
  | Ninit Nis'1 => 1%N
  | Ninit Nis'2 => 2%N
  | Ninit Nis'3 => 3%N
  | Ninit Nis'4 => 4%N
  | Ninit Nis'5 => 5%N
  | Ninit Nis'6 => 6%N
  | Ninit Nis'7 => 7%N
  | Ninit Nis'8 => 8%N
  | Ninit Nis'9 => 9%N
  | Ninit Nis'10 => 10%N
  | Ninit Nis'11 => 11%N
  | Ninit Nis'12 => 12%N
  | Ninit Nis'13 => 13%N
  | Ninit Nis'14 => 14%N
  | Ninit Nis'15 => 15%N
  | Ninit Nis'16 => 16%N
  | Ninit Nis'17 => 17%N
  | Ninit Nis'18 => 18%N
  | Ninit Nis'19 => 19%N
  | Ninit Nis'20 => 20%N
  | Ninit Nis'21 => 21%N
  | Ninit Nis'22 => 22%N
  | Ninit Nis'23 => 23%N
  | Ninit Nis'24 => 24%N
  | Ninit Nis'25 => 25%N
  | Ninit Nis'26 => 26%N
  | Ninit Nis'27 => 27%N
  | Ninit Nis'28 => 28%N
  end.
End Aut.

Module MenhirLibParser.
Include MenhirLib.Main.Make Aut.
End MenhirLibParser.
Theorem safe:
  MenhirLibParser.safe_validator tt = true.
Proof eq_refl true<:MenhirLibParser.safe_validator tt = true.

Definition document : nat -> MenhirLibParser.Inter.buffer -> MenhirLibParser.Inter.parse_result (list asm_statement)%type := MenhirLibParser.parse safe Aut.Init'0.

Theorem document_correct (log_fuel : nat) (buffer : MenhirLibParser.Inter.buffer):
  match document log_fuel buffer with
  | MenhirLibParser.Inter.Parsed_pr sem buffer_new =>
      exists word (tree : Gram.parse_tree (NT document'nt) word),
        buffer = MenhirLibParser.Inter.app_buf word buffer_new /\
        Gram.pt_sem tree = sem
  | _ => True
  end.
Proof. apply MenhirLibParser.parse_correct with (init:=Aut.Init'0). Qed.

