%{
(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Grammar for the declared numeric assembly syntax. Semantic support and
   layout are checked separately by AssemblyLayout. Every statement ends at
   a newline or semicolon; an explicit final end token consumes the input. *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import AssemblySyntax.
Import ListNotations.
%}
%token <string> NAME
%token <Z> INTEGER
%token HASH COMMA COLON EOL EOF STOP LBRACKET RBRACKET
%start <list asm_statement> document
%type <list asm_statement> lines
%type <asm_statement> statement
%type <list asm_operand> operands
%type <list asm_operand> arguments
%type <asm_operand> argument
%%
document : lines EOF { $1 }
lines :
  { [] }
| EOL lines { $2 }
| statement EOL lines { $1 :: $3 }
statement :
  NAME COLON { AsmLabel $1 }
| NAME operands { AsmCommand $1 $2 }
operands :
  { [] }
| arguments { $1 }
arguments :
  argument { [$1] }
| argument COMMA arguments { $1 :: $3 }
argument :
  NAME { AsmName $1 }
| INTEGER { AsmInteger $1 }
| HASH INTEGER { AsmImmediate $2 }
| NAME HASH INTEGER { AsmShift $1 (AsmImmediate $3) }
| NAME NAME { AsmShift $1 (AsmName $2) }

| LBRACKET NAME RBRACKET { AsmAddress $2 0 }
| LBRACKET NAME COMMA HASH INTEGER RBRACKET { AsmAddress $2 $5 }
