(* SPDX-License-Identifier: BSD-3-Clause
   Versioned, bounded text transport. No OCaml Marshal or executable payloads.
   This decoder is runtime glue, not an extracted verified decoder. *)
type row = { pc:string; zero:bool; signed:int; unsigned:int; registers:(string*string) list }
type alternative = { flag:bool; rows:row list; terms:(int*string) list;
  forms:(string * (int*string) list) list option; offsets:(string*string) list; upper:string; ranks:(string*string) list; cap:string }
type evidence = { source:string; sites:string list; initial:(int*string*string) list;
  total:bool; alternatives:alternative list }
let read_file path =
  let ch=open_in_bin path in Fun.protect ~finally:(fun () -> close_in_noerr ch) (fun () ->
    let n=in_channel_length ch in if n>33554432 then failwith "input exceeds byte budget";
    really_input_string ch n)
let hex s = let b=Buffer.create (2*String.length s) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s; Buffer.contents b
let unhex s =
  if String.length s mod 2 <> 0 then failwith "invalid source encoding";
  String.init (String.length s/2) (fun i -> Char.chr (int_of_string ("0x"^String.sub s (2*i) 2)))
let write path e =
  let ch=open_out_bin path in Fun.protect ~finally:(fun () -> close_out ch) (fun () ->
    let token s=output_string ch s;output_char ch '\n' in
    let int n=token (string_of_int n) in let bool b=int (if b then 1 else 0) in
    let list f xs=int (List.length xs);List.iter f xs in
    let pair (a,b)=token a;token b in
    let v2=List.exists (fun a -> a.forms<>None) e.alternatives in
    token (if v2 then "WCETAC-ORDER-EVIDENCE-2" else "WCETAC-ORDER-EVIDENCE-1");token "word32-ordering-v1";
    token ("x"^hex e.source);bool e.total;list token e.sites;
    list (fun (r,l,h)->int r;token l;token h) e.initial;
    list (fun a -> bool a.flag;
      list (fun r ->token r.pc;bool r.zero;int r.signed;int r.unsigned;list pair r.registers) a.rows;
      if v2 then (match a.forms with None -> failwith "mixed evidence profiles" | Some fs ->
        list (fun (p,ts)->token p;list (fun (r,c)->int r;token c) ts) fs);
      list (fun (r,c)->int r;token c) a.terms;list pair a.offsets;token a.upper;
      list pair a.ranks;token a.cap) e.alternatives)
let read path =
  let raw=read_file path in
  let tokens=ref (String.split_on_char '\n' raw |> List.filter (fun s -> s<>"")) in
  let take ()=match !tokens with x::xs->tokens:=xs;x | []->failwith "truncated evidence" in
  let integer ()=let s=take () in if String.length s>10000 then failwith "integer exceeds budget";
    if s="" || not (String.for_all (fun c -> c>='0' && c<='9') (if s.[0]='-' then String.sub s 1 (String.length s-1) else s))
    then failwith "invalid integer"; ignore(Big_int_Z.big_int_of_string s);s in
  let small ()=int_of_string (integer ()) in
  let bool ()=match small () with 0->false | 1->true | _->failwith "invalid boolean" in
  let list f = let n=small () in if n<0 || n>100000 then failwith "list exceeds budget";
    List.init n (fun _ -> f ()) in
  let pair ()=let a=integer () in let b=integer () in a,b in
  let v2=match take () with "WCETAC-ORDER-EVIDENCE-1"->false | "WCETAC-ORDER-EVIDENCE-2"->true | _->failwith "unsupported evidence version" in
  if take ()<>"word32-ordering-v1" then failwith "wrong semantic profile";
  let src=take () in if String.length src=0 || src.[0]<>'x' then failwith "invalid source encoding";
  let source=unhex (String.sub src 1 (String.length src-1)) in
  let total=bool () in let sites=list integer in
  let initial=list (fun () -> let r=small () in let l=integer () in let h=integer () in r,l,h) in
  let alternatives=list (fun () -> let flag=bool () in
    let rows=list (fun () -> let pc=integer () in let zero=bool () in
      let signed=small () in let unsigned=small () in let registers=list pair in
      {pc;zero;signed;unsigned;registers}) in
    let forms=if v2 then Some (list (fun () -> let p=integer () in
      let ts=list (fun () -> let r=small () in let c=integer () in r,c) in p,ts)) else None in
    let terms=list (fun () -> let r=small () in let c=integer () in r,c) in
    let offsets=list pair in let upper=integer () in let ranks=list pair in let cap=integer () in
    {flag;rows;forms;terms;offsets;upper;ranks;cap}) in
  if !tokens<>[] then failwith "trailing evidence";
  {source;sites;initial;total;alternatives}
