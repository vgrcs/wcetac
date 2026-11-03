/* Project smoke grammar, BSD-3-Clause. */
%{
From Stdlib Require Import List ZArith.
Import ListNotations.
%}
%token <Z> INTEGER
%token END
%start <list Z> document
%type <list Z> words
%%
document : words END { $1 }
words : { [] } | INTEGER words { $1 :: $2 }
