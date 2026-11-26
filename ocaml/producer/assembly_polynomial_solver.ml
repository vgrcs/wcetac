(* SPDX-License-Identifier: BSD-3-Clause; untrusted process adapter. *)
open Big_int_Z
open Assembly_polynomial_search
let solve script system =
 let input=Filename.temp_file "polynomial-template" ".txt" in
 let output=Filename.temp_file "polynomial-proposal" ".txt" in
 Fun.protect ~finally:(fun ()->Sys.remove input;Sys.remove output) (fun () ->
 let ch=open_out input in
 Printf.fprintf ch "%d\n%s\n" (Array.length system.objective)
   (String.concat " " (Array.to_list (Array.map string_of_big_int system.objective)));
 List.iter (fun (rhs,terms)->Printf.fprintf ch "%s %s\n" (string_of_big_int rhs)
   (String.concat " " (List.map (fun (i,c)->string_of_int i^":"^string_of_big_int c) terms))) system.equations;
 close_out ch;
 let status=Sys.command ("python3 "^Filename.quote script^" "^Filename.quote input^" > "^Filename.quote output) in
 if status<>0 then None else
 let ch=open_in output in let line=try input_line ch with End_of_file->"Unknown" in close_in ch;
 if line="Unknown" then None else try Some(Array.of_list(List.map big_int_of_string (String.split_on_char ' ' line))) with _->None)
