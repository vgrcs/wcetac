
type __ = Obj.t

(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y

(** val length : 'a1 list -> Big_int_Z.big_int **)

let rec length = function
| [] -> Big_int_Z.zero_big_int
| _ :: l' -> Big_int_Z.succ_big_int (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)

type comparison =
| Eq
| Lt
| Gt

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

type ('a, 'p) sigT =
| ExistT of 'a * 'p

(** val projT1 : ('a1, 'a2) sigT -> 'a1 **)

let projT1 = function
| ExistT (a, _) -> a

(** val projT2 : ('a1, 'a2) sigT -> 'a2 **)

let projT2 = function
| ExistT (_, h) -> h



type uint =
| Nil
| D0 of uint
| D1 of uint
| D2 of uint
| D3 of uint
| D4 of uint
| D5 of uint
| D6 of uint
| D7 of uint
| D8 of uint
| D9 of uint

type signed_int =
| Pos of uint
| Neg of uint

type uint0 =
| Nil0
| D10 of uint0
| D11 of uint0
| D12 of uint0
| D13 of uint0
| D14 of uint0
| D15 of uint0
| D16 of uint0
| D17 of uint0
| D18 of uint0
| D19 of uint0
| Da of uint0
| Db of uint0
| Dc of uint0
| Dd of uint0
| De of uint0
| Df of uint0

type uint1 =
| UIntDecimal of uint
| UIntHexadecimal of uint0

module Coq__1 = struct
 (** val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

 let rec add = Big_int_Z.add_big_int
end
include Coq__1

(** val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec mul = Big_int_Z.mult_big_int

(** val sub : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec sub = (fun n m -> Big_int_Z.max_big_int Big_int_Z.zero_big_int
  (Big_int_Z.sub_big_int n m))

(** val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

let rec eqb n0 m =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ ->
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> true)
      (fun _ -> false)
      m)
    (fun n' ->
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> false)
      (fun m' -> eqb n' m')
      m)
    n0

(** val tail_add :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec tail_add n0 m =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> m)
    (fun n1 -> tail_add n1 (Big_int_Z.succ_big_int m))
    n0

(** val tail_addmul :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int **)

let rec tail_addmul r n0 m =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> r)
    (fun n1 -> tail_addmul (tail_add m r) n1 m)
    n0

(** val tail_mul :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let tail_mul n0 m =
  tail_addmul Big_int_Z.zero_big_int n0 m

(** val of_uint_acc : uint -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec of_uint_acc d acc =
  match d with
  | Nil -> acc
  | D0 d0 ->
    of_uint_acc d0
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc)
  | D1 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc))
  | D2 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc)))
  | D3 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc))))
  | D4 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc)))))
  | D5 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc))))))
  | D6 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc)))))))
  | D7 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc))))))))
  | D8 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc)))))))))
  | D9 d0 ->
    of_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))) acc))))))))))

(** val of_uint : uint -> Big_int_Z.big_int **)

let of_uint d =
  of_uint_acc d Big_int_Z.zero_big_int

(** val of_hex_uint_acc : uint0 -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec of_hex_uint_acc d acc =
  match d with
  | Nil0 -> acc
  | D10 d0 ->
    of_hex_uint_acc d0
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)
  | D11 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))
  | D12 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))
  | D13 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))
  | D14 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))
  | D15 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))
  | D16 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))))
  | D17 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))))
  | D18 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))))))
  | D19 d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))))))
  | Da d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))))))))
  | Db d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))))))))
  | Dc d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))))))))))
  | Dd d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))))))))))
  | De d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc)))))))))))))))
  | Df d0 ->
    of_hex_uint_acc d0 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      (tail_mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))) acc))))))))))))))))

(** val of_hex_uint : uint0 -> Big_int_Z.big_int **)

let of_hex_uint d =
  of_hex_uint_acc d Big_int_Z.zero_big_int

(** val of_num_uint : uint1 -> Big_int_Z.big_int **)

let of_num_uint = function
| UIntDecimal d0 -> of_uint d0
| UIntHexadecimal d0 -> of_hex_uint d0

(** val eqb0 : bool -> bool -> bool **)

let eqb0 b1 b2 =
  if b1 then b2 else if b2 then false else true

(** val gmax : ('a1 -> 'a1 -> comparison) -> 'a1 -> 'a1 -> 'a1 **)

let gmax cmp x y =
  match cmp x y with
  | Lt -> y
  | _ -> x

module Nat =
 struct
  (** val pred : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pred n0 =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> n0)
      (fun u -> u)
      n0

  (** val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec eqb = Big_int_Z.eq_big_int

  (** val leb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec leb = Big_int_Z.le_big_int

  (** val ltb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let ltb = Big_int_Z.lt_big_int

  (** val log2_iter :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
      Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec log2_iter k p q0 r =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> p)
      (fun k' ->
      (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
        (fun _ ->
        log2_iter k' (Big_int_Z.succ_big_int p) (Big_int_Z.succ_big_int q0) q0)
        (fun r' -> log2_iter k' p (Big_int_Z.succ_big_int q0) r')
        r)
      k

  (** val log2 : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let log2 n0 =
    log2_iter (pred n0) Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int) Big_int_Z.zero_big_int

  (** val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec eq_dec = Big_int_Z.eq_big_int
 end

module Pos =
 struct
  (** val succ : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec succ x =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p -> Big_int_Z.mult_int_big_int 2 (succ p))
      (fun p ->
      (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      p)
      (fun _ -> Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
      x

  (** val add :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec add x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add_carry p q0))
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add p q0))
        (fun _ -> Big_int_Z.mult_int_big_int 2 (succ p))
        y)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add p q0))
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add p q0))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x)) p)
        y)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (succ q0))
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        q0)
        (fun _ -> Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
        y)
      x

  (** val add_carry :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  and add_carry x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add_carry p q0))
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add_carry p q0))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (succ p))
        y)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add_carry p q0))
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add p q0))
        (fun _ -> Big_int_Z.mult_int_big_int 2 (succ p))
        y)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (succ q0))
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (succ q0))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        Big_int_Z.unit_big_int)
        y)
      x

  (** val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec pred_double x =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 p))
      (fun p ->
      (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (pred_double p))
      (fun _ -> Big_int_Z.unit_big_int)
      x

  (** val pred_N : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pred_N x =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      (fun p -> (pred_double p))
      (fun _ -> Big_int_Z.zero_big_int)
      x

  (** val mul :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec mul x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p -> add y (Big_int_Z.mult_int_big_int 2 (mul p y)))
      (fun p -> Big_int_Z.mult_int_big_int 2 (mul p y))
      (fun _ -> y)
      x

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Big_int_Z.big_int -> 'a1 **)

  let rec iter f x n0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val div2 : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let div2 p =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 -> p0)
      (fun p0 -> p0)
      (fun _ -> Big_int_Z.unit_big_int)
      p

  (** val div2_up : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let div2_up p =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 -> succ p0)
      (fun p0 -> p0)
      (fun _ -> Big_int_Z.unit_big_int)
      p

  (** val compare_cont :
      comparison -> Big_int_Z.big_int -> Big_int_Z.big_int -> comparison **)

  let rec compare_cont r x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> compare_cont r p q0)
        (fun q0 -> compare_cont Gt p q0)
        (fun _ -> Gt)
        y)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> compare_cont Lt p q0)
        (fun q0 -> compare_cont r p q0)
        (fun _ -> Gt)
        y)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> Lt)
        (fun _ -> Lt)
        (fun _ -> r)
        y)
      x

  (** val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison **)

  let compare =
    compare_cont Eq

  (** val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec eqb p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> eqb p0 q1)
        (fun _ -> false)
        (fun _ -> false)
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> false)
        (fun q1 -> eqb p0 q1)
        (fun _ -> false)
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> false)
        (fun _ -> false)
        (fun _ -> true)
        q0)
      p

  (** val coq_Nsucc_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_Nsucc_double x =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p ->
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x)) p))
      x

  (** val coq_Ndouble : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_Ndouble n0 =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      n0

  (** val coq_lor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec coq_lor p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (coq_lor p0 q1))
        (fun q1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (coq_lor p0 q1))
        (fun _ -> p)
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (coq_lor p0 q1))
        (fun q1 -> Big_int_Z.mult_int_big_int 2 (coq_lor p0 q1))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        p0)
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> q0)
        (fun q1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        q1)
        (fun _ -> q0)
        q0)
      p

  (** val coq_land :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec coq_land p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Nsucc_double (coq_land p0 q1))
        (fun q1 -> coq_Ndouble (coq_land p0 q1))
        (fun _ -> Big_int_Z.unit_big_int)
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (coq_land p0 q1))
        (fun q1 -> coq_Ndouble (coq_land p0 q1))
        (fun _ -> Big_int_Z.zero_big_int)
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> Big_int_Z.unit_big_int)
        (fun _ -> Big_int_Z.zero_big_int)
        (fun _ -> Big_int_Z.unit_big_int)
        q0)
      p

  (** val ldiff :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec ldiff p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun q1 -> coq_Nsucc_double (ldiff p0 q1))
        (fun _ -> (Big_int_Z.mult_int_big_int 2 p0))
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun _ -> p)
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> Big_int_Z.zero_big_int)
        (fun _ -> Big_int_Z.unit_big_int)
        (fun _ -> Big_int_Z.zero_big_int)
        q0)
      p

  (** val coq_lxor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec coq_lxor p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (coq_lxor p0 q1))
        (fun q1 -> coq_Nsucc_double (coq_lxor p0 q1))
        (fun _ -> (Big_int_Z.mult_int_big_int 2 p0))
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Nsucc_double (coq_lxor p0 q1))
        (fun q1 -> coq_Ndouble (coq_lxor p0 q1))
        (fun _ ->
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        p0))
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> (Big_int_Z.mult_int_big_int 2 q1))
        (fun q1 ->
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        q1))
        (fun _ -> Big_int_Z.zero_big_int)
        q0)
      p

  (** val iter_op : ('a1 -> 'a1 -> 'a1) -> Big_int_Z.big_int -> 'a1 -> 'a1 **)

  let rec iter_op op p a =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 -> op a (iter_op op p0 (op a a)))
      (fun p0 -> iter_op op p0 (op a a))
      (fun _ -> a)
      p

  (** val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let to_nat x =
    iter_op Coq__1.add x (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)

  (** val of_succ_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec of_succ_nat n0 =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun x -> succ (of_succ_nat x))
      n0
 end

module Coq_Pos =
 struct
  (** val succ : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec succ = Big_int_Z.succ_big_int

  (** val add :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec add = Big_int_Z.add_big_int

  (** val add_carry :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  and add_carry x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add_carry p q0))
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add_carry p q0))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (succ p))
        y)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (add_carry p q0))
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (add p q0))
        (fun _ -> Big_int_Z.mult_int_big_int 2 (succ p))
        y)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        (succ q0))
        (fun q0 -> Big_int_Z.mult_int_big_int 2 (succ q0))
        (fun _ ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        Big_int_Z.unit_big_int)
        y)
      x

  (** val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec pred_double x =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 p))
      (fun p ->
      (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (pred_double p))
      (fun _ -> Big_int_Z.unit_big_int)
      x

  (** val pred_N : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pred_N x =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      (fun p -> (pred_double p))
      (fun _ -> Big_int_Z.zero_big_int)
      x

  (** val mul :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec mul = Big_int_Z.mult_big_int

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Big_int_Z.big_int -> 'a1 **)

  let rec iter f x n0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val compare_cont :
      comparison -> Big_int_Z.big_int -> Big_int_Z.big_int -> comparison **)

  let rec compare_cont = (fun c x y -> let s = Big_int_Z.compare_big_int x y in
  if s = 0 then c else if s < 0 then Lt else Gt)

  (** val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison **)

  let compare = (fun x y -> let s = Big_int_Z.compare_big_int x y in
  if s = 0 then Eq else if s < 0 then Lt else Gt)

  (** val coq_Nsucc_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_Nsucc_double x =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p ->
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x)) p))
      x

  (** val coq_Ndouble : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_Ndouble n0 =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      n0

  (** val ldiff :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec ldiff p q0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun q1 -> coq_Nsucc_double (ldiff p0 q1))
        (fun _ -> (Big_int_Z.mult_int_big_int 2 p0))
        q0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun q1 -> coq_Ndouble (ldiff p0 q1))
        (fun _ -> p)
        q0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> Big_int_Z.zero_big_int)
        (fun _ -> Big_int_Z.unit_big_int)
        (fun _ -> Big_int_Z.zero_big_int)
        q0)
      p

  (** val size : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec size p =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 -> succ (size p0))
      (fun p0 -> succ (size p0))
      (fun _ -> Big_int_Z.unit_big_int)
      p

  (** val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec testbit p n0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> true)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun p0 ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> false)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun _ ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> true)
        (fun _ -> false)
        n0)
      p

  (** val of_uint_acc : uint -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec of_uint_acc d acc =
    match d with
    | Nil -> acc
    | D0 l ->
      of_uint_acc l
        (mul (Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc)
    | D1 l ->
      of_uint_acc l
        (add Big_int_Z.unit_big_int
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D2 l ->
      of_uint_acc l
        (add (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D3 l ->
      of_uint_acc l
        (add
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int)
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D4 l ->
      of_uint_acc l
        (add (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D5 l ->
      of_uint_acc l
        (add
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D6 l ->
      of_uint_acc l
        (add (Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D7 l ->
      of_uint_acc l
        (add
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D8 l ->
      of_uint_acc l
        (add (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))
    | D9 l ->
      of_uint_acc l
        (add
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int)))
          (mul (Big_int_Z.mult_int_big_int 2
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc))

  (** val of_uint : uint -> Big_int_Z.big_int **)

  let rec of_uint = function
  | Nil -> Big_int_Z.zero_big_int
  | D0 l -> of_uint l
  | D1 l -> (of_uint_acc l Big_int_Z.unit_big_int)
  | D2 l ->
    (of_uint_acc l (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
  | D3 l ->
    (of_uint_acc l
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int))
  | D4 l ->
    (of_uint_acc l (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
  | D5 l ->
    (of_uint_acc l
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
  | D6 l ->
    (of_uint_acc l (Big_int_Z.mult_int_big_int 2
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int)))
  | D7 l ->
    (of_uint_acc l
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int)))
  | D8 l ->
    (of_uint_acc l (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      Big_int_Z.unit_big_int))))
  | D9 l ->
    (of_uint_acc l
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      Big_int_Z.unit_big_int))))

  (** val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let rec eq_dec p x0 =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        (fun _ -> false)
        x0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> false)
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        x0)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> false)
        (fun _ -> false)
        (fun _ -> true)
        x0)
      p
 end

module N =
 struct
  (** val succ_pos : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let succ_pos n0 =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p -> Pos.succ p)
      n0

  (** val coq_lor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_lor n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> m)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> n0)
        (fun q0 -> (Pos.coq_lor p q0))
        m)
      n0

  (** val coq_land :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_land n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> Big_int_Z.zero_big_int)
        (fun q0 -> Pos.coq_land p q0)
        m)
      n0

  (** val ldiff :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let ldiff n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> n0)
        (fun q0 -> Pos.ldiff p q0)
        m)
      n0

  (** val coq_lxor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_lxor n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> m)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> n0)
        (fun q0 -> Pos.coq_lxor p q0)
        m)
      n0
 end

module Coq_N =
 struct
  (** val succ_pos : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let succ_pos n0 =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p -> Pos.succ p)
      n0

  (** val coq_lor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_lor n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> m)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> n0)
        (fun q0 -> (Pos.coq_lor p q0))
        m)
      n0

  (** val coq_land :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_land n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> Big_int_Z.zero_big_int)
        (fun q0 -> Pos.coq_land p q0)
        m)
      n0

  (** val ldiff :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let ldiff n0 m =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p ->
      (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
        (fun _ -> n0)
        (fun q0 -> Pos.ldiff p q0)
        m)
      n0

  (** val add :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let add = Big_int_Z.add_big_int

  (** val mul :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let mul = Big_int_Z.mult_big_int

  (** val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let testbit a n0 =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> false)
      (fun p -> Coq_Pos.testbit p n0)
      a

  (** val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let to_nat a =
    (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p -> Pos.to_nat p)
      a

  (** val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let of_nat n0 =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun n' -> (Pos.of_succ_nat n'))
      n0
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val seq :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int list **)

let rec seq start len =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Big_int_Z.succ_big_int start) len0))
    len

(** val nth : Big_int_Z.big_int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n0 l default =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> match l with
              | [] -> default
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default
              | _ :: l' -> nth m l' default)
    n0

(** val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool **)

let rec in_dec h a = function
| [] -> false
| y :: l0 -> let s = h y a in if s then true else in_dec h a l0

(** val nth_error : 'a1 list -> Big_int_Z.big_int -> 'a1 option **)

let rec nth_error l n0 =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n1 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n1)
    n0

(** val rev_append : 'a1 list -> 'a1 list -> 'a1 list **)

let rec rev_append l l' =
  match l with
  | [] -> l'
  | a :: l0 -> rev_append l0 (a :: l')

(** val concat : 'a1 list list -> 'a1 list **)

let rec concat = function
| [] -> []
| x :: l0 -> app x (concat l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

(** val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec nodup decA = function
| [] -> []
| x :: xs -> if in_dec decA x xs then nodup decA xs else x :: (nodup decA xs)

module Z =
 struct
  (** val double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let double x =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      (fun p -> Big_int_Z.minus_big_int (Big_int_Z.mult_int_big_int 2 p))
      x

  (** val succ_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let succ_double x =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p ->
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      p))
      (fun p -> Big_int_Z.minus_big_int (Pos.pred_double p))
      x

  (** val mul :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let mul x y =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun x' ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> Big_int_Z.zero_big_int)
        (fun y' -> (Pos.mul x' y'))
        (fun y' -> Big_int_Z.minus_big_int (Pos.mul x' y'))
        y)
      (fun x' ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> Big_int_Z.zero_big_int)
        (fun y' -> Big_int_Z.minus_big_int (Pos.mul x' y'))
        (fun y' -> (Pos.mul x' y'))
        y)
      x

  (** val pow_pos :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pow_pos z0 =
    Pos.iter (mul z0) Big_int_Z.unit_big_int

  (** val pow :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pow x y =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p -> pow_pos x p)
      (fun _ -> Big_int_Z.zero_big_int)
      y

  (** val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let of_nat n0 =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun n1 -> (Pos.of_succ_nat n1))
      n0
 end

module Coq_Z =
 struct
  (** val double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let double x =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p -> (Big_int_Z.mult_int_big_int 2 p))
      (fun p -> Big_int_Z.minus_big_int (Big_int_Z.mult_int_big_int 2 p))
      x

  (** val succ_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let succ_double x =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p ->
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      p))
      (fun p -> Big_int_Z.minus_big_int (Pos.pred_double p))
      x

  (** val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pred_double x =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.minus_big_int Big_int_Z.unit_big_int)
      (fun p -> (Pos.pred_double p))
      (fun p -> Big_int_Z.minus_big_int
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x)) p))
      x

  (** val pos_sub :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let rec pos_sub x y =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> double (pos_sub p q0))
        (fun q0 -> succ_double (pos_sub p q0))
        (fun _ -> (Big_int_Z.mult_int_big_int 2 p))
        y)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> pred_double (pos_sub p q0))
        (fun q0 -> double (pos_sub p q0))
        (fun _ -> (Pos.pred_double p))
        y)
      (fun _ ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun q0 -> Big_int_Z.minus_big_int (Big_int_Z.mult_int_big_int 2
        q0))
        (fun q0 -> Big_int_Z.minus_big_int (Pos.pred_double q0))
        (fun _ -> Big_int_Z.zero_big_int)
        y)
      x

  (** val add :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let add = Big_int_Z.add_big_int

  (** val opp : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let opp = Big_int_Z.minus_big_int

  (** val sub :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let sub = Big_int_Z.sub_big_int

  (** val mul :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let mul = Big_int_Z.mult_big_int

  (** val pow_pos :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pow_pos z0 =
    Pos.iter (mul z0) Big_int_Z.unit_big_int

  (** val pow :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pow x y =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p -> pow_pos x p)
      (fun _ -> Big_int_Z.zero_big_int)
      y

  (** val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison **)

  let compare = (fun x y -> let s = Big_int_Z.compare_big_int x y in
  if s = 0 then Eq else if s < 0 then Lt else Gt)

  (** val leb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let leb x y =
    match compare x y with
    | Gt -> false
    | _ -> true

  (** val ltb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let ltb x y =
    match compare x y with
    | Lt -> true
    | _ -> false

  (** val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let eqb = Big_int_Z.eq_big_int

  (** val max :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let max = Big_int_Z.max_big_int

  (** val min :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let min = Big_int_Z.min_big_int

  (** val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let to_nat = (fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)

  (** val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let of_nat = (fun n -> n)

  (** val of_N : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let of_N = (fun p -> p)

  (** val to_pos : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let to_pos z0 =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.unit_big_int)
      (fun p -> p)
      (fun _ -> Big_int_Z.unit_big_int)
      z0

  (** val pos_div_eucl :
      Big_int_Z.big_int -> Big_int_Z.big_int ->
      Big_int_Z.big_int * Big_int_Z.big_int **)

  let rec pos_div_eucl a b =
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' =
        add (mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) r)
          Big_int_Z.unit_big_int
      in
      if ltb r' b
      then ((mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) q0),
             r')
      else ((add
              (mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) q0)
              Big_int_Z.unit_big_int),
             (sub r' b)))
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) r in
      if ltb r' b
      then ((mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) q0),
             r')
      else ((add
              (mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) q0)
              Big_int_Z.unit_big_int),
             (sub r' b)))
      (fun _ ->
      if leb (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) b
      then (Big_int_Z.zero_big_int, Big_int_Z.unit_big_int)
      else (Big_int_Z.unit_big_int, Big_int_Z.zero_big_int))
      a

  (** val div_eucl :
      Big_int_Z.big_int -> Big_int_Z.big_int ->
      Big_int_Z.big_int * Big_int_Z.big_int **)

  let div_eucl = Big_int_Z.(fun x y ->
  match sign_big_int y with
  | 0 -> (zero_big_int, x)
  | 1 -> quomod_big_int x y
  | _ -> let (q, r) = quomod_big_int (add_int_big_int (-1) x) y in
          (add_int_big_int (-1) q, add_big_int (add_int_big_int 1 y) r))

  (** val div :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let div = Big_int_Z.(fun x y ->
  match sign_big_int y with
  | 0 -> zero_big_int
  | 1 -> div_big_int x y
  | _ -> add_int_big_int (-1) (div_big_int (add_int_big_int (-1) x) y))

  (** val modulo :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let modulo = Big_int_Z.(fun x y ->
  match sign_big_int y with
  | 0 -> x
  | 1 -> mod_big_int x y
  | _ -> add_big_int y (add_int_big_int 1 (mod_big_int (add_int_big_int (-1) x) y)))

  (** val div2 : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let div2 z0 =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> (Pos.div2 p))
        (fun _ -> (Pos.div2 p))
        (fun _ -> Big_int_Z.zero_big_int)
        p)
      (fun p -> Big_int_Z.minus_big_int (Pos.div2_up p))
      z0

  (** val shiftl :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let shiftl = Big_int_Z.(fun x y ->
  let y = int_of_big_int y in
  if y < 0 then shift_right_big_int x (-y)
  else shift_left_big_int x y)

  (** val shiftr :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let shiftr = Big_int_Z.(fun x y ->
  let y = int_of_big_int y in
  if y < 0 then shift_left_big_int x (-y)
  else shift_right_big_int x y)

  (** val coq_lor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_lor a b =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> (Pos.coq_lor a0 b0))
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.ldiff (Pos.pred_N b0) a0)))
        b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.ldiff (Pos.pred_N a0) b0)))
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.coq_land (Pos.pred_N a0) (Pos.pred_N b0))))
        b)
      a

  (** val coq_land :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_land a b =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> Big_int_Z.zero_big_int)
        (fun b0 -> of_N (Pos.coq_land a0 b0))
        (fun b0 -> of_N (N.ldiff a0 (Pos.pred_N b0)))
        b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> Big_int_Z.zero_big_int)
        (fun b0 -> of_N (N.ldiff b0 (Pos.pred_N a0)))
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.coq_lor (Pos.pred_N a0) (Pos.pred_N b0))))
        b)
      a

  (** val coq_lxor :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let coq_lxor a b =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> of_N (Pos.coq_lxor a0 b0))
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.coq_lxor a0 (Pos.pred_N b0))))
        b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> Big_int_Z.minus_big_int
        (N.succ_pos (N.coq_lxor (Pos.pred_N a0) b0)))
        (fun b0 -> of_N (N.coq_lxor (Pos.pred_N a0) (Pos.pred_N b0)))
        b)
      a

  (** val pred : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let pred = Big_int_Z.pred_big_int

  (** val of_uint : uint -> Big_int_Z.big_int **)

  let of_uint d =
    of_N (Coq_Pos.of_uint d)

  (** val of_int : signed_int -> Big_int_Z.big_int **)

  let of_int = function
  | Pos d0 -> of_uint d0
  | Neg d0 -> opp (of_uint d0)

  (** val odd : Big_int_Z.big_int -> bool **)

  let odd z0 =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> false)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      z0

  (** val log2 : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let log2 z0 =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p -> (Coq_Pos.size p))
        (fun p -> (Coq_Pos.size p))
        (fun _ -> Big_int_Z.zero_big_int)
        p0)
      (fun _ -> Big_int_Z.zero_big_int)
      z0

  (** val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let testbit a n0 =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> odd a)
      (fun p ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> false)
        (fun a0 -> Coq_Pos.testbit a0 p)
        (fun a0 -> negb (Coq_N.testbit (Coq_Pos.pred_N a0) p))
        a)
      (fun _ -> false)
      n0

  (** val ldiff :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let ldiff a b =
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Big_int_Z.zero_big_int)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> of_N (Coq_Pos.ldiff a0 b0))
        (fun b0 -> of_N (Coq_N.coq_land a0 (Coq_Pos.pred_N b0)))
        b)
      (fun a0 ->
      (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
        (fun _ -> a)
        (fun b0 -> Big_int_Z.minus_big_int
        (Coq_N.succ_pos (Coq_N.coq_lor (Coq_Pos.pred_N a0) b0)))
        (fun b0 ->
        of_N (Coq_N.ldiff (Coq_Pos.pred_N b0) (Coq_Pos.pred_N a0)))
        b)
      a

  (** val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

  let eq_dec = Big_int_Z.eq_big_int

  (** val setbit :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let setbit a n0 =
    coq_lor a (shiftl Big_int_Z.unit_big_int n0)

  (** val clearbit :
      Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

  let clearbit a n0 =
    ldiff a (shiftl Big_int_Z.unit_big_int n0)

  (** val lnot : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let lnot a =
    pred (opp a)

  (** val ones : Big_int_Z.big_int -> Big_int_Z.big_int **)

  let ones n0 =
    pred (shiftl Big_int_Z.unit_big_int n0)
 end

type ('program, 'annotation) invariant_interface = { initial_annotation : 
                                                     ('program -> 'annotation);
                                                     annotation_admitted : 
                                                     ('annotation -> bool);
                                                     annotation_included : 
                                                     ('annotation ->
                                                     'annotation -> bool);
                                                     derived_successors : 
                                                     ('program -> 'annotation
                                                     -> 'annotation option
                                                     list option) }

type 'annotation invariant_evidence = { annotation_count : Big_int_Z.big_int;
                                        entry_reference : Big_int_Z.big_int;
                                        annotation_at : (Big_int_Z.big_int ->
                                                        'annotation option);
                                        coverage_at : (Big_int_Z.big_int ->
                                                      Big_int_Z.big_int
                                                      option list option) }

(** val bounded_annotation :
    'a1 invariant_evidence -> Big_int_Z.big_int -> 'a1 option **)

let bounded_annotation e i =
  if Nat.ltb i e.annotation_count then e.annotation_at i else None

(** val check_coverage :
    ('a1 -> 'a1 -> bool) -> 'a1 invariant_evidence -> 'a1 option list ->
    Big_int_Z.big_int option list -> bool **)

let rec check_coverage included e outputs references =
  match outputs with
  | [] -> (match references with
           | [] -> true
           | _ :: _ -> false)
  | o :: outputs' ->
    (match o with
     | Some output ->
       (match references with
        | [] -> false
        | o0 :: references' ->
          (match o0 with
           | Some reference ->
             (match bounded_annotation e reference with
              | Some upper ->
                (&&) (included output upper)
                  (check_coverage included e outputs' references')
              | None -> false)
           | None -> false))
     | None ->
       (match references with
        | [] -> false
        | o0 :: references' ->
          (match o0 with
           | Some _ -> false
           | None -> check_coverage included e outputs' references')))

(** val check_annotation :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
    Big_int_Z.big_int -> bool **)

let check_annotation ops p e i =
  match bounded_annotation e i with
  | Some a ->
    (match e.coverage_at i with
     | Some references ->
       (&&) (ops.annotation_admitted a)
         (match ops.derived_successors p a with
          | Some outputs ->
            check_coverage ops.annotation_included e outputs references
          | None -> false)
     | None -> false)
  | None -> false

(** val check_invariant :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence -> bool **)

let check_invariant ops p e =
  match bounded_annotation e e.entry_reference with
  | Some entry ->
    (&&) (ops.annotation_included (ops.initial_annotation p) entry)
      (forallb (check_annotation ops p e)
        (seq Big_int_Z.zero_big_int e.annotation_count))
  | None -> false

(** val lsl0 : Uint63.t -> Uint63.t -> Uint63.t **)

let lsl0 = Uint63.l_sl

(** val lsr0 : Uint63.t -> Uint63.t -> Uint63.t **)

let lsr0 = Uint63.l_sr

(** val land0 : Uint63.t -> Uint63.t -> Uint63.t **)

let land0 = Uint63.l_and

(** val lor0 : Uint63.t -> Uint63.t -> Uint63.t **)

let lor0 = Uint63.l_or

(** val sub0 : Uint63.t -> Uint63.t -> Uint63.t **)

let sub0 = Uint63.sub

(** val eqb1 : Uint63.t -> Uint63.t -> bool **)

let eqb1 = Uint63.equal

(** val ltb0 : Uint63.t -> Uint63.t -> bool **)

let ltb0 = Uint63.lt

(** val size0 : Big_int_Z.big_int **)

let size0 =
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val is_zero : Uint63.t -> bool **)

let is_zero i =
  eqb1 i (Uint63.of_int (0))

(** val is_even : Uint63.t -> bool **)

let is_even i =
  is_zero (land0 i (Uint63.of_int (1)))

(** val to_Z_rec : Big_int_Z.big_int -> Uint63.t -> Big_int_Z.big_int **)

let rec to_Z_rec n0 i =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> Big_int_Z.zero_big_int)
    (fun n1 ->
    if is_even i
    then Z.double (to_Z_rec n1 (lsr0 i (Uint63.of_int (1))))
    else Z.succ_double (to_Z_rec n1 (lsr0 i (Uint63.of_int (1)))))
    n0

(** val to_Z : Uint63.t -> Big_int_Z.big_int **)

let to_Z =
  to_Z_rec size0

(** val of_pos_rec : Big_int_Z.big_int -> Big_int_Z.big_int -> Uint63.t **)

let rec of_pos_rec n0 p =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> (Uint63.of_int (0)))
    (fun n1 ->
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      lor0 (lsl0 (of_pos_rec n1 p0) (Uint63.of_int (1))) (Uint63.of_int (1)))
      (fun p0 -> lsl0 (of_pos_rec n1 p0) (Uint63.of_int (1)))
      (fun _ -> (Uint63.of_int (1)))
      p)
    n0

(** val of_pos : Big_int_Z.big_int -> Uint63.t **)

let of_pos =
  of_pos_rec size0

(** val of_Z : Big_int_Z.big_int -> Uint63.t **)

let of_Z z0 =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> (Uint63.of_int (0)))
    (fun p -> of_pos p)
    (fun p -> sub0 (Uint63.of_int (0)) (of_pos p))
    z0

(** val wB : Big_int_Z.big_int **)

let wB =
  Z.pow (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) (Z.of_nat size0)

type 'a array = 'a Parray.t

(** val make : Uint63.t -> 'a1 -> 'a1 array **)

let make = Parray.make

(** val get : 'a1 array -> Uint63.t -> 'a1 **)

let get = Parray.get

(** val set : 'a1 array -> Uint63.t -> 'a1 -> 'a1 array **)

let set = Parray.set

(** val length0 : 'a1 array -> Uint63.t **)

let length0 = Parray.length

(** val count_array_index : Big_int_Z.big_int -> Uint63.t **)

let count_array_index i =
  of_Z (Coq_Z.of_nat i)

(** val count_array_length : 'a1 array -> Big_int_Z.big_int **)

let count_array_length a =
  Coq_Z.to_nat (to_Z (length0 a))

(** val count_array_get : 'a1 array -> Big_int_Z.big_int -> 'a1 **)

let count_array_get a i =
  get a (count_array_index i)

(** val count_array_dimension_ok : Big_int_Z.big_int -> bool **)

let count_array_dimension_ok n0 =
  Coq_Z.ltb (Coq_Z.of_nat n0) wB

(** val count_array_set :
    'a1 array -> Big_int_Z.big_int -> 'a1 -> 'a1 array **)

let count_array_set a i x =
  set a (count_array_index i) x

(** val count_array_fill :
    'a1 list -> Big_int_Z.big_int -> 'a1 array -> 'a1 array **)

let rec count_array_fill xs index a =
  match xs with
  | [] -> a
  | x :: rest ->
    count_array_fill rest (Big_int_Z.succ_big_int index)
      (count_array_set a index x)

(** val count_array_of_list : 'a1 -> 'a1 list -> 'a1 array option **)

let count_array_of_list default xs =
  if count_array_dimension_ok (length xs)
  then let a = make (count_array_index (length xs)) default in
       if Nat.eqb (count_array_length a) (length xs)
       then Some (count_array_fill xs Big_int_Z.zero_big_int a)
       else None
  else None

(** val count_scan_with_work :
    ('a1 -> bool * Big_int_Z.big_int) -> 'a1 list -> bool * Big_int_Z.big_int **)

let rec count_scan_with_work f = function
| [] -> (true, Big_int_Z.zero_big_int)
| x :: rest ->
  let here = f x in
  let later = count_scan_with_work f rest in
  (((&&) (fst here) (fst later)), (add (snd here) (snd later)))

type 'a immutable_invariant_arrays = { invariant_array_entry : Big_int_Z.big_int;
                                       invariant_array_annotations : 
                                       'a option array;
                                       invariant_array_coverage : Big_int_Z.big_int
                                                                  option list
                                                                  option array }

(** val invariant_array_lookup :
    'a1 option array -> Big_int_Z.big_int -> 'a1 option **)

let invariant_array_lookup a i =
  if Nat.ltb i (count_array_length a) then count_array_get a i else None

(** val invariant_array_evidence :
    'a1 immutable_invariant_arrays -> 'a1 invariant_evidence **)

let invariant_array_evidence a =
  { annotation_count = (count_array_length a.invariant_array_annotations);
    entry_reference = a.invariant_array_entry; annotation_at =
    (invariant_array_lookup a.invariant_array_annotations); coverage_at =
    (invariant_array_lookup a.invariant_array_coverage) }

(** val invariant_array_shape_ok : 'a1 immutable_invariant_arrays -> bool **)

let invariant_array_shape_ok a =
  (&&)
    (count_array_dimension_ok
      (count_array_length a.invariant_array_annotations))
    (Nat.eqb (count_array_length a.invariant_array_coverage)
      (count_array_length a.invariant_array_annotations))

type invariant_result =
| InvariantValid
| InvariantInvalid
| InvariantUnsupported

type invariant_local_work = { local_rows : Big_int_Z.big_int;
                              local_references : Big_int_Z.big_int;
                              local_lookups : Big_int_Z.big_int;
                              local_initializations : Big_int_Z.big_int;
                              local_admissions : Big_int_Z.big_int;
                              local_transfers : Big_int_Z.big_int;
                              local_inclusions : Big_int_Z.big_int }

(** val local_work_zero : invariant_local_work **)

let local_work_zero =
  { local_rows = Big_int_Z.zero_big_int; local_references =
    Big_int_Z.zero_big_int; local_lookups = Big_int_Z.zero_big_int;
    local_initializations = Big_int_Z.zero_big_int; local_admissions =
    Big_int_Z.zero_big_int; local_transfers = Big_int_Z.zero_big_int;
    local_inclusions = Big_int_Z.zero_big_int }

(** val local_work_add :
    invariant_local_work -> invariant_local_work -> invariant_local_work **)

let local_work_add a b =
  { local_rows = (add a.local_rows b.local_rows); local_references =
    (add a.local_references b.local_references); local_lookups =
    (add a.local_lookups b.local_lookups); local_initializations =
    (add a.local_initializations b.local_initializations); local_admissions =
    (add a.local_admissions b.local_admissions); local_transfers =
    (add a.local_transfers b.local_transfers); local_inclusions =
    (add a.local_inclusions b.local_inclusions) }

(** val local_work_units : invariant_local_work -> Big_int_Z.big_int **)

let local_work_units work =
  add
    (add
      (add
        (add
          (add (add work.local_rows work.local_references) work.local_lookups)
          work.local_initializations)
        work.local_admissions)
      work.local_transfers)
    work.local_inclusions

(** val coverage_detailed :
    ('a1 -> 'a1 -> bool) -> 'a1 invariant_evidence -> 'a1 option list ->
    Big_int_Z.big_int option list -> bool * invariant_local_work **)

let rec coverage_detailed included e outputs refs =
  match outputs with
  | [] ->
    (match refs with
     | [] -> (true, local_work_zero)
     | _ :: _ -> (false, local_work_zero))
  | y :: os ->
    (match y with
     | Some output ->
       (match refs with
        | [] -> (false, local_work_zero)
        | y0 :: rs ->
          (match y0 with
           | Some reference ->
             (match bounded_annotation e reference with
              | Some upper ->
                let head = included output upper in
                let (valid, work) = coverage_detailed included e os rs in
                (((&&) head valid),
                (local_work_add { local_rows = Big_int_Z.zero_big_int;
                  local_references = (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int); local_lookups =
                  (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
                  local_initializations = Big_int_Z.zero_big_int;
                  local_admissions = Big_int_Z.zero_big_int;
                  local_transfers = Big_int_Z.zero_big_int;
                  local_inclusions = (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int) } work))
              | None ->
                (false, { local_rows = Big_int_Z.zero_big_int;
                  local_references = (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int); local_lookups =
                  (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
                  local_initializations = Big_int_Z.zero_big_int;
                  local_admissions = Big_int_Z.zero_big_int;
                  local_transfers = Big_int_Z.zero_big_int;
                  local_inclusions = Big_int_Z.zero_big_int }))
           | None ->
             (false, { local_rows = Big_int_Z.zero_big_int;
               local_references = (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int); local_lookups =
               Big_int_Z.zero_big_int; local_initializations =
               Big_int_Z.zero_big_int; local_admissions =
               Big_int_Z.zero_big_int; local_transfers =
               Big_int_Z.zero_big_int; local_inclusions =
               Big_int_Z.zero_big_int })))
     | None ->
       (match refs with
        | [] -> (false, local_work_zero)
        | o :: rs ->
          (match o with
           | Some _ ->
             (false, { local_rows = Big_int_Z.zero_big_int;
               local_references = (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int); local_lookups =
               Big_int_Z.zero_big_int; local_initializations =
               Big_int_Z.zero_big_int; local_admissions =
               Big_int_Z.zero_big_int; local_transfers =
               Big_int_Z.zero_big_int; local_inclusions =
               Big_int_Z.zero_big_int })
           | None ->
             let (valid, work) = coverage_detailed included e os rs in
             (valid,
             (local_work_add { local_rows = Big_int_Z.zero_big_int;
               local_references = (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int); local_lookups =
               Big_int_Z.zero_big_int; local_initializations =
               Big_int_Z.zero_big_int; local_admissions =
               Big_int_Z.zero_big_int; local_transfers =
               Big_int_Z.zero_big_int; local_inclusions =
               Big_int_Z.zero_big_int } work)))))

(** val annotation_detailed :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
    Big_int_Z.big_int -> invariant_result * invariant_local_work **)

let annotation_detailed ops p e i =
  match bounded_annotation e i with
  | Some a ->
    (match e.coverage_at i with
     | Some refs ->
       if ops.annotation_admitted a
       then (match ops.derived_successors p a with
             | Some outputs ->
               let (valid, work) =
                 coverage_detailed ops.annotation_included e outputs refs
               in
               ((if valid then InvariantValid else InvariantInvalid),
               (local_work_add { local_rows = (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int); local_references =
                 Big_int_Z.zero_big_int; local_lookups =
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int)); local_initializations =
                 Big_int_Z.zero_big_int; local_admissions =
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
                 local_transfers = (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int); local_inclusions =
                 Big_int_Z.zero_big_int } work))
             | None ->
               (InvariantUnsupported, { local_rows = (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int); local_references =
                 Big_int_Z.zero_big_int; local_lookups =
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int)); local_initializations =
                 Big_int_Z.zero_big_int; local_admissions =
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
                 local_transfers = (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int); local_inclusions =
                 Big_int_Z.zero_big_int }))
       else (InvariantInvalid, { local_rows = (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int); local_references =
              Big_int_Z.zero_big_int; local_lookups = (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int Big_int_Z.zero_big_int));
              local_initializations = Big_int_Z.zero_big_int;
              local_admissions = (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int); local_transfers =
              Big_int_Z.zero_big_int; local_inclusions =
              Big_int_Z.zero_big_int })
     | None ->
       (InvariantInvalid, { local_rows = (Big_int_Z.succ_big_int
         Big_int_Z.zero_big_int); local_references = Big_int_Z.zero_big_int;
         local_lookups = (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         Big_int_Z.zero_big_int)); local_initializations =
         Big_int_Z.zero_big_int; local_admissions = Big_int_Z.zero_big_int;
         local_transfers = Big_int_Z.zero_big_int; local_inclusions =
         Big_int_Z.zero_big_int }))
  | None ->
    (InvariantInvalid, { local_rows = (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int); local_references = Big_int_Z.zero_big_int;
      local_lookups = (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)); local_initializations =
      Big_int_Z.zero_big_int; local_admissions = Big_int_Z.zero_big_int;
      local_transfers = Big_int_Z.zero_big_int; local_inclusions =
      Big_int_Z.zero_big_int })

(** val rows_detailed :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
    Big_int_Z.big_int -> Big_int_Z.big_int ->
    invariant_result * invariant_local_work **)

let rec rows_detailed ops p e start count =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> (InvariantValid, local_work_zero))
    (fun remaining ->
    let (result, work) = annotation_detailed ops p e start in
    (match result with
     | InvariantValid ->
       let (tail, tail_work) =
         rows_detailed ops p e (Big_int_Z.succ_big_int start) remaining
       in
       (tail, (local_work_add work tail_work))
     | _ -> (result, work)))
    count

(** val invariant_detailed :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
    invariant_result * invariant_local_work **)

let invariant_detailed ops p e =
  match bounded_annotation e e.entry_reference with
  | Some entry ->
    let initial = ops.initial_annotation p in
    if ops.annotation_included initial entry
    then let (result, work) =
           rows_detailed ops p e Big_int_Z.zero_big_int e.annotation_count
         in
         (result,
         (local_work_add { local_rows = Big_int_Z.zero_big_int;
           local_references = Big_int_Z.zero_big_int; local_lookups =
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
           local_initializations = (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int); local_admissions =
           Big_int_Z.zero_big_int; local_transfers = Big_int_Z.zero_big_int;
           local_inclusions = (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int) } work))
    else (InvariantInvalid, { local_rows = Big_int_Z.zero_big_int;
           local_references = Big_int_Z.zero_big_int; local_lookups =
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
           local_initializations = (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int); local_admissions =
           Big_int_Z.zero_big_int; local_transfers = Big_int_Z.zero_big_int;
           local_inclusions = (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int) })
  | None ->
    (InvariantInvalid, { local_rows = Big_int_Z.zero_big_int;
      local_references = Big_int_Z.zero_big_int; local_lookups =
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
      local_initializations = Big_int_Z.zero_big_int; local_admissions =
      Big_int_Z.zero_big_int; local_transfers = Big_int_Z.zero_big_int;
      local_inclusions = Big_int_Z.zero_big_int })

(** val invariant_array_detailed :
    ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 immutable_invariant_arrays
    -> invariant_result * invariant_local_work **)

let invariant_array_detailed ops p arrays =
  if invariant_array_shape_ok arrays
  then invariant_detailed ops p (invariant_array_evidence arrays)
  else (InvariantInvalid, local_work_zero)

type timing_operation_work = { timing_successors : Big_int_Z.big_int;
                               timing_terminals : Big_int_Z.big_int;
                               timing_charges : Big_int_Z.big_int }

(** val timing_operation_zero : timing_operation_work **)

let timing_operation_zero =
  { timing_successors = Big_int_Z.zero_big_int; timing_terminals =
    Big_int_Z.zero_big_int; timing_charges = Big_int_Z.zero_big_int }

(** val timing_operation_add :
    timing_operation_work -> timing_operation_work -> timing_operation_work **)

let timing_operation_add a b =
  { timing_successors = (add a.timing_successors b.timing_successors);
    timing_terminals = (add a.timing_terminals b.timing_terminals);
    timing_charges = (add a.timing_charges b.timing_charges) }

type validation_work = { validation_shape : Big_int_Z.big_int;
                         validation_preparation : Big_int_Z.big_int;
                         validation_entry_checks : Big_int_Z.big_int;
                         validation_pipeline : Big_int_Z.big_int;
                         validation_values : Big_int_Z.big_int;
                         validation_count_rows : Big_int_Z.big_int;
                         validation_timing_rows : Big_int_Z.big_int;
                         validation_capacity_edges : Big_int_Z.big_int;
                         validation_lp : Big_int_Z.big_int;
                         validation_pipeline_detail : invariant_local_work;
                         validation_values_detail : invariant_local_work;
                         validation_timing_detail : timing_operation_work }

(** val validationWork :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    validation_work **)

let validationWork shape preparation entry pipeline values count timing capacity lp =
  { validation_shape = shape; validation_preparation = preparation;
    validation_entry_checks = entry; validation_pipeline = pipeline;
    validation_values = values; validation_count_rows = count;
    validation_timing_rows = timing; validation_capacity_edges = capacity;
    validation_lp = lp; validation_pipeline_detail = local_work_zero;
    validation_values_detail = local_work_zero; validation_timing_detail =
    timing_operation_zero }

(** val validation_record_invariants :
    invariant_local_work -> invariant_local_work -> validation_work ->
    validation_work **)

let validation_record_invariants pipeline values w =
  { validation_shape = w.validation_shape; validation_preparation =
    w.validation_preparation; validation_entry_checks =
    w.validation_entry_checks; validation_pipeline = w.validation_pipeline;
    validation_values = w.validation_values; validation_count_rows =
    w.validation_count_rows; validation_timing_rows =
    w.validation_timing_rows; validation_capacity_edges =
    w.validation_capacity_edges; validation_lp = w.validation_lp;
    validation_pipeline_detail = pipeline; validation_values_detail = values;
    validation_timing_detail = w.validation_timing_detail }

(** val validation_record_timing :
    timing_operation_work -> validation_work -> validation_work **)

let validation_record_timing timing w =
  { validation_shape = w.validation_shape; validation_preparation =
    w.validation_preparation; validation_entry_checks =
    w.validation_entry_checks; validation_pipeline = w.validation_pipeline;
    validation_values = w.validation_values; validation_count_rows =
    w.validation_count_rows; validation_timing_rows =
    w.validation_timing_rows; validation_capacity_edges =
    w.validation_capacity_edges; validation_lp = w.validation_lp;
    validation_pipeline_detail = w.validation_pipeline_detail;
    validation_values_detail = w.validation_values_detail;
    validation_timing_detail = timing }

(** val validation_zero : validation_work **)

let validation_zero =
  validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int

(** val validation_add :
    validation_work -> validation_work -> validation_work **)

let validation_add a b =
  { validation_shape = (add a.validation_shape b.validation_shape);
    validation_preparation =
    (add a.validation_preparation b.validation_preparation);
    validation_entry_checks =
    (add a.validation_entry_checks b.validation_entry_checks);
    validation_pipeline = (add a.validation_pipeline b.validation_pipeline);
    validation_values = (add a.validation_values b.validation_values);
    validation_count_rows =
    (add a.validation_count_rows b.validation_count_rows);
    validation_timing_rows =
    (add a.validation_timing_rows b.validation_timing_rows);
    validation_capacity_edges =
    (add a.validation_capacity_edges b.validation_capacity_edges);
    validation_lp = (add a.validation_lp b.validation_lp);
    validation_pipeline_detail =
    (local_work_add a.validation_pipeline_detail b.validation_pipeline_detail);
    validation_values_detail =
    (local_work_add a.validation_values_detail b.validation_values_detail);
    validation_timing_detail =
    (timing_operation_add a.validation_timing_detail
      b.validation_timing_detail) }

(** val validation_charge :
    validation_work -> ('a1 * validation_work) -> 'a1 * validation_work **)

let validation_charge work result =
  ((fst result), (validation_add work (snd result)))

type consumer_work = { consumer_documents : Big_int_Z.big_int;
                       consumer_decoding : Big_int_Z.big_int;
                       consumer_budget : Big_int_Z.big_int;
                       consumer_binding : Big_int_Z.big_int;
                       consumer_validation : validation_work }

(** val consumer_zero : consumer_work **)

let consumer_zero =
  { consumer_documents = Big_int_Z.zero_big_int; consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }

(** val consumer_add : consumer_work -> consumer_work -> consumer_work **)

let consumer_add a b =
  { consumer_documents = (add a.consumer_documents b.consumer_documents);
    consumer_decoding = (add a.consumer_decoding b.consumer_decoding);
    consumer_budget = (add a.consumer_budget b.consumer_budget);
    consumer_binding = (add a.consumer_binding b.consumer_binding);
    consumer_validation =
    (validation_add a.consumer_validation b.consumer_validation) }

(** val consumer_charge :
    consumer_work -> ('a1 * consumer_work) -> 'a1 * consumer_work **)

let consumer_charge work result =
  ((fst result), (consumer_add work (snd result)))

(** val zero : char **)

let zero = '\000'

(** val one : char **)

let one = '\001'

(** val shift : bool -> char -> char **)

let shift = fun b c -> Char.chr (((Char.code c) lsl 1) land 255 + if b then 1 else 0)

(** val ascii_of_pos : Big_int_Z.big_int -> char **)

let ascii_of_pos =
  let rec loop n0 p =
    (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
      (fun _ -> zero)
      (fun n' ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p' -> shift true (loop n' p'))
        (fun p' -> shift false (loop n' p'))
        (fun _ -> one)
        p)
      n0
  in loop (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       Big_int_Z.zero_big_int))))))))

(** val ascii_of_N : Big_int_Z.big_int -> char **)

let ascii_of_N n0 =
  (fun fO fp n -> if Big_int_Z.sign_big_int n <= 0 then fO () else fp n)
    (fun _ -> zero)
    (fun p -> ascii_of_pos p)
    n0

(** val ascii_of_nat : Big_int_Z.big_int -> char **)

let ascii_of_nat a =
  ascii_of_N (Coq_N.of_nat a)

(** val n_of_digits : bool list -> Big_int_Z.big_int **)

let rec n_of_digits = function
| [] -> Big_int_Z.zero_big_int
| b :: l' ->
  Coq_N.add (if b then Big_int_Z.unit_big_int else Big_int_Z.zero_big_int)
    (Coq_N.mul (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
      (n_of_digits l'))

(** val n_of_ascii : char -> Big_int_Z.big_int **)

let n_of_ascii a =
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun a0 a1 a2 a3 a4 a5 a6 a7 ->
    n_of_digits
      (a0 :: (a1 :: (a2 :: (a3 :: (a4 :: (a5 :: (a6 :: (a7 :: [])))))))))
    a

(** val nat_of_ascii : char -> Big_int_Z.big_int **)

let nat_of_ascii a =
  Coq_N.to_nat (n_of_ascii a)

(** val eqb2 : char list -> char list -> bool **)

let rec eqb2 s1 s2 =
  match s1 with
  | [] -> (match s2 with
           | [] -> true
           | _::_ -> false)
  | c1::s1' ->
    (match s2 with
     | [] -> false
     | c2::s2' -> if (=) c1 c2 then eqb2 s1' s2' else false)

(** val length1 : char list -> Big_int_Z.big_int **)

let rec length1 = function
| [] -> Big_int_Z.zero_big_int
| _::s' -> Big_int_Z.succ_big_int (length1 s')

(** val string_of_list_ascii : char list -> char list **)

let rec string_of_list_ascii = function
| [] -> []
| ch :: s0 -> ch::(string_of_list_ascii s0)

type register_name =
| R0
| R1
| R2
| R3
| R4
| R5
| R6
| R7
| R8
| R9
| R10
| R11
| R12
| R13
| R14
| R15
| CPSR
| FP
| IP
| SP
| LR
| PC
| SL

(** val register_tag : register_name -> Big_int_Z.big_int **)

let register_tag = function
| R0 -> Big_int_Z.zero_big_int
| R1 -> Big_int_Z.succ_big_int Big_int_Z.zero_big_int
| R2 -> Big_int_Z.succ_big_int (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
| R3 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))
| R4 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
| R5 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
| R6 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))
| R7 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
| R8 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))
| R9 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))
| R10 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))
| R11 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))
| R12 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))
| R13 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))))))))
| R14 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))))
| R15 ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))
| CPSR ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))))))))
| FP ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))
| IP ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))))))))
| SP ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))))))))))))))
| LR ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))))))))))
| PC ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))))))
| SL ->
  Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))))))))))))))

(** val canonical_register : register_name -> register_name **)

let canonical_register r = match r with
| FP -> R11
| IP -> R12
| SP -> R13
| LR -> R14
| PC -> R15
| SL -> R10
| _ -> r

(** val register_key : register_name -> Big_int_Z.big_int **)

let register_key r =
  register_tag (canonical_register r)

(** val register_eqb : register_name -> register_name -> bool **)

let register_eqb r s =
  Nat.eqb (register_key r) (register_key s)

type 'a register_file = Big_int_Z.big_int -> 'a

(** val register_read : 'a1 register_file -> register_name -> 'a1 **)

let register_read file r =
  file (register_key r)

(** val register_write :
    'a1 register_file -> register_name -> 'a1 -> 'a1 register_file **)

let register_write file r value key =
  if Nat.eqb key (register_key r) then value else file key

type pc_operand_error =
| MissingOccurrence
| UnsupportedOccurrenceAddress

type pc_operand_result =
| PcOperand of Big_int_Z.big_int
| PcUnknown of pc_operand_error

type instruction_occurrence = { occurrence_number : Big_int_Z.big_int;
                                occurrence_address : Big_int_Z.big_int }

(** val occurrence_pc : instruction_occurrence option -> pc_operand_result **)

let occurrence_pc = function
| Some o ->
  let address = o.occurrence_address in
  if (&&)
       ((&&) (Coq_Z.leb Big_int_Z.zero_big_int address)
         (Coq_Z.leb address
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           (Big_int_Z.mult_int_big_int 2
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
           Big_int_Z.unit_big_int)))))))))))))))))))))))))))))))))
       (Coq_Z.eqb
         (Coq_Z.modulo address (Big_int_Z.mult_int_big_int 2
           (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
         Big_int_Z.zero_big_int)
  then PcOperand
         (Coq_Z.add address (Big_int_Z.mult_int_big_int 2
           (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
  else PcUnknown UnsupportedOccurrenceAddress
| None -> PcUnknown MissingOccurrence

type q = { qnum : Big_int_Z.big_int; qden : Big_int_Z.big_int }

(** val inject_Z : Big_int_Z.big_int -> q **)

let inject_Z x =
  { qnum = x; qden = Big_int_Z.unit_big_int }

(** val qcompare : q -> q -> comparison **)

let qcompare p q0 =
  Coq_Z.compare (Coq_Z.mul p.qnum q0.qden) (Coq_Z.mul q0.qnum p.qden)

(** val qeq_bool : q -> q -> bool **)

let qeq_bool x y =
  Coq_Z.eqb (Coq_Z.mul x.qnum y.qden) (Coq_Z.mul y.qnum x.qden)

(** val qle_bool : q -> q -> bool **)

let qle_bool x y =
  Coq_Z.leb (Coq_Z.mul x.qnum y.qden) (Coq_Z.mul y.qnum x.qden)

(** val qplus : q -> q -> q **)

let qplus x y =
  { qnum = (Coq_Z.add (Coq_Z.mul x.qnum y.qden) (Coq_Z.mul y.qnum x.qden));
    qden = (Coq_Pos.mul x.qden y.qden) }

(** val qmult : q -> q -> q **)

let qmult x y =
  { qnum = (Coq_Z.mul x.qnum y.qnum); qden = (Coq_Pos.mul x.qden y.qden) }

(** val qopp : q -> q **)

let qopp x =
  { qnum = (Coq_Z.opp x.qnum); qden = x.qden }

(** val qminus : q -> q -> q **)

let qminus x y =
  qplus x (qopp y)

(** val qinv : q -> q **)

let qinv x =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> { qnum = Big_int_Z.zero_big_int; qden =
    Big_int_Z.unit_big_int })
    (fun p -> { qnum = x.qden; qden = p })
    (fun p -> { qnum = (Big_int_Z.minus_big_int x.qden); qden = p })
    x.qnum

(** val qdiv : q -> q -> q **)

let qdiv x y =
  qmult x (qinv y)

(** val qmax : q -> q -> q **)

let qmax =
  gmax qcompare

(** val word_modulus : Big_int_Z.big_int **)

let word_modulus =
  (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int))))))))))))))))))))))))))))))))

(** val word_minimum : Big_int_Z.big_int **)

let word_minimum =
  Big_int_Z.minus_big_int (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int)))))))))))))))))))))))))))))))

(** val word_maximum : Big_int_Z.big_int **)

let word_maximum =
  ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))))))))

(** val word_unsigned : Big_int_Z.big_int -> Big_int_Z.big_int **)

let word_unsigned x =
  Coq_Z.modulo x word_modulus

(** val word_to_signed : Big_int_Z.big_int -> Big_int_Z.big_int **)

let word_to_signed bits =
  if Coq_Z.ltb word_maximum bits then Coq_Z.sub bits word_modulus else bits

(** val word_wrap : Big_int_Z.big_int -> Big_int_Z.big_int **)

let word_wrap x =
  Coq_Z.add (Coq_Z.modulo (Coq_Z.sub x word_minimum) word_modulus)
    word_minimum

(** val word_bucket : Big_int_Z.big_int -> Big_int_Z.big_int **)

let word_bucket x =
  Coq_Z.div (Coq_Z.sub x word_minimum) word_modulus

type signed_interval = { interval_lower : Big_int_Z.big_int;
                         interval_upper : Big_int_Z.big_int }

(** val interval_join :
    signed_interval -> signed_interval -> signed_interval **)

let interval_join a b =
  { interval_lower = (Coq_Z.min a.interval_lower b.interval_lower);
    interval_upper = (Coq_Z.max a.interval_upper b.interval_upper) }

(** val machine_range :
    Big_int_Z.big_int -> Big_int_Z.big_int -> signed_interval option **)

let machine_range lower upper =
  if Coq_Z.leb lower upper
  then if Coq_Z.eqb (word_bucket lower) (word_bucket upper)
       then Some { interval_lower = (word_wrap lower); interval_upper =
              (word_wrap upper) }
       else Some { interval_lower = word_minimum; interval_upper =
              word_maximum }
  else None

(** val interval_add :
    signed_interval -> signed_interval -> signed_interval option **)

let interval_add a b =
  machine_range (Coq_Z.add a.interval_lower b.interval_lower)
    (Coq_Z.add a.interval_upper b.interval_upper)

(** val interval_sub :
    signed_interval -> signed_interval -> signed_interval option **)

let interval_sub a b =
  machine_range (Coq_Z.sub a.interval_lower b.interval_upper)
    (Coq_Z.sub a.interval_upper b.interval_lower)

(** val interval_product_lower :
    signed_interval -> signed_interval -> Big_int_Z.big_int **)

let interval_product_lower a b =
  Coq_Z.min (Coq_Z.mul a.interval_lower b.interval_lower)
    (Coq_Z.min (Coq_Z.mul a.interval_lower b.interval_upper)
      (Coq_Z.min (Coq_Z.mul a.interval_upper b.interval_lower)
        (Coq_Z.mul a.interval_upper b.interval_upper)))

(** val interval_product_upper :
    signed_interval -> signed_interval -> Big_int_Z.big_int **)

let interval_product_upper a b =
  Coq_Z.max (Coq_Z.mul a.interval_lower b.interval_lower)
    (Coq_Z.max (Coq_Z.mul a.interval_lower b.interval_upper)
      (Coq_Z.max (Coq_Z.mul a.interval_upper b.interval_lower)
        (Coq_Z.mul a.interval_upper b.interval_upper)))

(** val interval_mul :
    signed_interval -> signed_interval -> signed_interval option **)

let interval_mul a b =
  machine_range (interval_product_lower a b) (interval_product_upper a b)

(** val interval_complement : signed_interval -> signed_interval **)

let interval_complement a =
  { interval_lower =
    (Coq_Z.sub (Big_int_Z.minus_big_int Big_int_Z.unit_big_int)
      a.interval_upper);
    interval_upper =
    (Coq_Z.sub (Big_int_Z.minus_big_int Big_int_Z.unit_big_int)
      a.interval_lower) }

type bit_masks = { must_bits : Big_int_Z.big_int; may_bits : Big_int_Z.big_int }

(** val masks_join : bit_masks -> bit_masks -> bit_masks **)

let masks_join a b =
  { must_bits = (Coq_Z.coq_land a.must_bits b.must_bits); may_bits =
    (Coq_Z.coq_lor a.may_bits b.may_bits) }

(** val masks_and : bit_masks -> bit_masks -> bit_masks **)

let masks_and a b =
  { must_bits = (Coq_Z.coq_land a.must_bits b.must_bits); may_bits =
    (Coq_Z.coq_land a.may_bits b.may_bits) }

(** val masks_or : bit_masks -> bit_masks -> bit_masks **)

let masks_or a b =
  { must_bits = (Coq_Z.coq_lor a.must_bits b.must_bits); may_bits =
    (Coq_Z.coq_lor a.may_bits b.may_bits) }

(** val masks_xor : bit_masks -> bit_masks -> bit_masks **)

let masks_xor a b =
  { must_bits =
    (Coq_Z.coq_lor (Coq_Z.coq_land a.must_bits (Coq_Z.lnot b.may_bits))
      (Coq_Z.coq_land (Coq_Z.lnot a.may_bits) b.must_bits));
    may_bits =
    (Coq_Z.coq_lor (Coq_Z.coq_land a.may_bits (Coq_Z.lnot b.must_bits))
      (Coq_Z.coq_land (Coq_Z.lnot a.must_bits) b.may_bits)) }

(** val differing_width :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let differing_width lo hi =
  let delta = Coq_Z.coq_lxor lo hi in
  if Coq_Z.eqb delta Big_int_Z.zero_big_int
  then Big_int_Z.zero_big_int
  else Coq_Z.add (Coq_Z.log2 delta) Big_int_Z.unit_big_int

(** val piece_masks : Big_int_Z.big_int -> Big_int_Z.big_int -> bit_masks **)

let piece_masks lo hi =
  let varying = Coq_Z.ones (differing_width lo hi) in
  { must_bits = (Coq_Z.coq_land lo (Coq_Z.lnot varying)); may_bits =
  (Coq_Z.coq_lor hi varying) }

(** val interval_known_bits : signed_interval -> bit_masks **)

let interval_known_bits a =
  if (&&) (Coq_Z.ltb a.interval_lower Big_int_Z.zero_big_int)
       (Coq_Z.leb Big_int_Z.zero_big_int a.interval_upper)
  then masks_join
         (piece_masks Big_int_Z.zero_big_int (word_unsigned a.interval_upper))
         (piece_masks (word_unsigned a.interval_lower)
           (Coq_Z.sub word_modulus Big_int_Z.unit_big_int))
  else piece_masks (word_unsigned a.interval_lower)
         (word_unsigned a.interval_upper)

type bit_operation =
| BitsAnd
| BitsOr
| BitsXor

(** val apply_bit_masks :
    bit_operation -> bit_masks -> bit_masks -> bit_masks **)

let apply_bit_masks op a b =
  match op with
  | BitsAnd -> masks_and a b
  | BitsOr -> masks_or a b
  | BitsXor -> masks_xor a b

(** val interval_bit_masks :
    bit_operation -> signed_interval -> signed_interval -> bit_masks **)

let interval_bit_masks op a b =
  apply_bit_masks op (interval_known_bits a) (interval_known_bits b)

(** val masks_signed_hull : bit_masks -> signed_interval **)

let masks_signed_hull a =
  { interval_lower =
    (word_to_signed
      (if Coq_Z.testbit a.may_bits
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            Big_int_Z.unit_big_int))))
       then Coq_Z.setbit a.must_bits
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              Big_int_Z.unit_big_int))))
       else a.must_bits));
    interval_upper =
    (word_to_signed
      (if Coq_Z.testbit a.must_bits
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
            Big_int_Z.unit_big_int))))
       then a.may_bits
       else Coq_Z.clearbit a.may_bits
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
              Big_int_Z.unit_big_int)))))) }

(** val interval_bitwise :
    bit_operation -> signed_interval -> signed_interval -> signed_interval **)

let interval_bitwise op a b =
  masks_signed_hull (interval_bit_masks op a b)

(** val interval_bic :
    signed_interval -> signed_interval -> signed_interval **)

let interval_bic a b =
  interval_bitwise BitsAnd a (interval_complement b)

(** val shift_admitted : Big_int_Z.big_int -> bool **)

let shift_admitted amount =
  (&&) (Coq_Z.leb Big_int_Z.zero_big_int amount)
    (Coq_Z.leb amount
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int))))))))

(** val interval_lsl :
    signed_interval -> Big_int_Z.big_int -> signed_interval option **)

let interval_lsl a amount =
  if shift_admitted amount
  then if Coq_Z.leb (Big_int_Z.mult_int_big_int 2
            (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
            (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
            Big_int_Z.unit_big_int))))) amount
       then Some { interval_lower = Big_int_Z.zero_big_int; interval_upper =
              Big_int_Z.zero_big_int }
       else machine_range
              (Coq_Z.mul a.interval_lower
                (Coq_Z.pow (Big_int_Z.mult_int_big_int 2
                  Big_int_Z.unit_big_int) amount))
              (Coq_Z.mul a.interval_upper
                (Coq_Z.pow (Big_int_Z.mult_int_big_int 2
                  Big_int_Z.unit_big_int) amount))
  else None

(** val interval_asr :
    signed_interval -> Big_int_Z.big_int -> signed_interval option **)

let interval_asr a amount =
  if shift_admitted amount
  then Some { interval_lower =
         (Coq_Z.shiftr a.interval_lower
           (Coq_Z.min
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             Big_int_Z.unit_big_int)))) amount));
         interval_upper =
         (Coq_Z.shiftr a.interval_upper
           (Coq_Z.min
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
             Big_int_Z.unit_big_int)))) amount)) }
  else None

(** val lsr_piece :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    signed_interval **)

let lsr_piece lower upper amount =
  { interval_lower = (Coq_Z.shiftr lower amount); interval_upper =
    (Coq_Z.shiftr upper amount) }

(** val interval_lsr :
    signed_interval -> Big_int_Z.big_int -> signed_interval option **)

let interval_lsr a amount =
  if shift_admitted amount
  then if Coq_Z.eqb amount Big_int_Z.zero_big_int
       then Some a
       else if Coq_Z.leb (Big_int_Z.mult_int_big_int 2
                 (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                 (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                 Big_int_Z.unit_big_int))))) amount
            then Some { interval_lower = Big_int_Z.zero_big_int;
                   interval_upper = Big_int_Z.zero_big_int }
            else if (&&) (Coq_Z.ltb a.interval_lower Big_int_Z.zero_big_int)
                      (Coq_Z.leb Big_int_Z.zero_big_int a.interval_upper)
                 then Some
                        (interval_join
                          (lsr_piece Big_int_Z.zero_big_int
                            (word_unsigned a.interval_upper) amount)
                          (lsr_piece (word_unsigned a.interval_lower)
                            (Coq_Z.sub word_modulus Big_int_Z.unit_big_int)
                            amount))
                 else Some
                        (lsr_piece (word_unsigned a.interval_lower)
                          (word_unsigned a.interval_upper) amount)
  else None

type shift_operation =
| ShiftLSL
| ShiftLSR
| ShiftASR

(** val interval_shift :
    shift_operation -> signed_interval -> Big_int_Z.big_int ->
    signed_interval option **)

let interval_shift op a amount =
  match op with
  | ShiftLSL -> interval_lsl a amount
  | ShiftLSR -> interval_lsr a amount
  | ShiftASR -> interval_asr a amount

(** val register_amounts : signed_interval -> Big_int_Z.big_int list **)

let register_amounts counts =
  if Coq_Z.leb
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int)))))))
       (Coq_Z.sub counts.interval_upper counts.interval_lower)
  then map Coq_Z.of_nat
         (seq Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  else nodup Coq_Z.eq_dec
         (map (fun n0 ->
           Coq_Z.modulo (Coq_Z.add counts.interval_lower (Coq_Z.of_nat n0))
             (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
             (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
             (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
             (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
             Big_int_Z.unit_big_int)))))))))
           (seq Big_int_Z.zero_big_int
             (Coq_Z.to_nat
               (Coq_Z.add
                 (Coq_Z.sub counts.interval_upper counts.interval_lower)
                 Big_int_Z.unit_big_int))))

(** val shift_collect :
    shift_operation -> signed_interval -> Big_int_Z.big_int list ->
    signed_interval option **)

let rec shift_collect op a = function
| [] -> None
| amount :: rest ->
  (match interval_shift op a amount with
   | Some current ->
     (match rest with
      | [] -> Some current
      | _ :: _ ->
        (match shift_collect op a rest with
         | Some following -> Some (interval_join current following)
         | None -> None))
   | None -> None)

(** val interval_register_shift :
    shift_operation -> signed_interval -> signed_interval -> signed_interval
    option **)

let interval_register_shift op a counts =
  shift_collect op a (register_amounts counts)

(** val immediate_shift_admitted :
    shift_operation -> Big_int_Z.big_int -> bool **)

let immediate_shift_admitted op amount =
  match op with
  | ShiftLSL ->
    (&&) (Coq_Z.leb Big_int_Z.zero_big_int amount)
      (Coq_Z.leb amount
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
        Big_int_Z.unit_big_int)))))
  | _ ->
    (&&) (Coq_Z.leb Big_int_Z.unit_big_int amount)
      (Coq_Z.leb amount (Big_int_Z.mult_int_big_int 2
        (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
        (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
        Big_int_Z.unit_big_int))))))

(** val interval_immediate_shift :
    shift_operation -> signed_interval -> Big_int_Z.big_int ->
    signed_interval option **)

let interval_immediate_shift op a amount =
  if immediate_shift_admitted op amount
  then interval_shift op a amount
  else None

type machine_word_operand =
| MachineRegister of register_name
| MachineConstant of Big_int_Z.big_int

type machine_binary =
| MachineAdd
| MachineSub
| MachineRsb
| MachineMul
| MachineAnd
| MachineOr
| MachineXor
| MachineBic

type machine_numeric_instruction =
| MachineBinary of machine_binary * register_name * register_name
   * machine_word_operand
| MachineMove of register_name * machine_word_operand
| MachineComplement of register_name * machine_word_operand
| MachineImmediateShift of shift_operation * register_name * register_name
   * Big_int_Z.big_int
| MachineRegisterShift of shift_operation * register_name * register_name
   * register_name
| MachineMultiplyLong of register_name * register_name * register_name
   * register_name

(** val machine_numeric_register : register_name -> bool **)

let machine_numeric_register name =
  negb (register_eqb name CPSR)

(** val machine_operand_admitted : machine_word_operand -> bool **)

let machine_operand_admitted = function
| MachineRegister name -> machine_numeric_register name
| MachineConstant _ -> true

(** val machine_numeric_admitted : machine_numeric_instruction -> bool **)

let machine_numeric_admitted = function
| MachineBinary (operation, destination, lhs, rhs) ->
  (&&)
    ((&&)
      ((&&) (machine_numeric_register destination)
        (machine_numeric_register lhs))
      (machine_operand_admitted rhs))
    (match operation with
     | MachineMul ->
       (match rhs with
        | MachineRegister _ -> true
        | MachineConstant _ -> false)
     | _ -> true)
| MachineMove (destination, source) ->
  (&&) (machine_numeric_register destination)
    (machine_operand_admitted source)
| MachineComplement (destination, source) ->
  (&&) (machine_numeric_register destination)
    (machine_operand_admitted source)
| MachineImmediateShift (operation, destination, source, amount) ->
  (&&)
    ((&&) (machine_numeric_register destination)
      (machine_numeric_register source))
    (immediate_shift_admitted operation amount)
| MachineRegisterShift (operation, destination, source, amount) ->
  (&&)
    ((&&)
      ((&&) (machine_numeric_register destination)
        (machine_numeric_register source))
      (machine_numeric_register amount))
    (match operation with
     | ShiftLSR -> false
     | _ -> true)
| MachineMultiplyLong (low, high, lhs, rhs) ->
  (&&)
    ((&&)
      ((&&)
        ((&&) (machine_numeric_register low) (machine_numeric_register high))
        (machine_numeric_register lhs))
      (machine_numeric_register rhs))
    (negb (register_eqb low high))

(** val machine_operand_names : machine_word_operand -> register_name list **)

let machine_operand_names = function
| MachineRegister name -> name :: []
| MachineConstant _ -> []

(** val machine_source_names :
    machine_numeric_instruction -> register_name list **)

let machine_source_names = function
| MachineBinary (_, _, lhs, rhs) -> lhs :: (machine_operand_names rhs)
| MachineMove (_, source) -> machine_operand_names source
| MachineComplement (_, source) -> machine_operand_names source
| MachineImmediateShift (_, _, source, _) -> source :: []
| MachineRegisterShift (_, _, source, amount) -> source :: (amount :: [])
| MachineMultiplyLong (_, _, lhs, rhs) -> lhs :: (rhs :: [])

(** val machine_write_names :
    machine_numeric_instruction -> register_name list **)

let machine_write_names = function
| MachineBinary (_, destination, _, _) -> destination :: []
| MachineMove (destination, _) -> destination :: []
| MachineComplement (destination, _) -> destination :: []
| MachineImmediateShift (_, destination, _, _) -> destination :: []
| MachineRegisterShift (_, destination, _, _) -> destination :: []
| MachineMultiplyLong (low, high, _, _) -> low :: (high :: [])

(** val machine_register_keys :
    register_name list -> Big_int_Z.big_int list **)

let machine_register_keys names =
  nodup Nat.eq_dec (map register_key names)

(** val machine_dependency_keys :
    machine_numeric_instruction -> Big_int_Z.big_int list **)

let machine_dependency_keys instruction =
  machine_register_keys
    (app (machine_write_names instruction) (machine_source_names instruction))

(** val machine_interval_valid : signed_interval -> bool **)

let machine_interval_valid a =
  (&&)
    ((&&) (Coq_Z.leb word_minimum a.interval_lower)
      (Coq_Z.leb a.interval_lower a.interval_upper))
    (Coq_Z.leb a.interval_upper word_maximum)

(** val machine_singleton : Big_int_Z.big_int -> signed_interval **)

let machine_singleton x =
  { interval_lower = (word_wrap x); interval_upper = (word_wrap x) }

(** val machine_read_abstract :
    instruction_occurrence option -> signed_interval register_file ->
    register_name -> signed_interval option **)

let machine_read_abstract occurrence file name =
  if register_eqb name CPSR
  then None
  else if register_eqb name R15
       then (match occurrence_pc occurrence with
             | PcOperand word -> Some (machine_singleton word)
             | PcUnknown _ -> None)
       else let result = register_read file name in
            if machine_interval_valid result then Some result else None

(** val machine_operand_abstract :
    instruction_occurrence option -> signed_interval register_file ->
    machine_word_operand -> signed_interval option **)

let machine_operand_abstract occurrence file = function
| MachineRegister name -> machine_read_abstract occurrence file name
| MachineConstant word -> Some (machine_singleton word)

(** val machine_binary_abstract :
    machine_binary -> signed_interval -> signed_interval -> signed_interval
    option **)

let machine_binary_abstract operation a b =
  match operation with
  | MachineAdd -> interval_add a b
  | MachineSub -> interval_sub a b
  | MachineRsb -> interval_sub b a
  | MachineMul -> interval_mul a b
  | MachineAnd -> Some (interval_bitwise BitsAnd a b)
  | MachineOr -> Some (interval_bitwise BitsOr a b)
  | MachineXor -> Some (interval_bitwise BitsXor a b)
  | MachineBic -> Some (interval_bic a b)

(** val machine_high_product :
    signed_interval -> signed_interval -> signed_interval **)

let machine_high_product a b =
  { interval_lower = (Coq_Z.div (interval_product_lower a b) word_modulus);
    interval_upper = (Coq_Z.div (interval_product_upper a b) word_modulus) }

type 'a machine_results = (register_name * 'a) list

(** val machine_eval_abstract :
    instruction_occurrence option -> signed_interval register_file ->
    machine_numeric_instruction -> signed_interval machine_results option **)

let machine_eval_abstract occurrence file instruction =
  if machine_numeric_admitted instruction
  then (match instruction with
        | MachineBinary (operation, destination, lhs, rhs) ->
          (match machine_read_abstract occurrence file lhs with
           | Some a ->
             (match machine_operand_abstract occurrence file rhs with
              | Some b ->
                option_map (fun c -> (destination, c) :: [])
                  (machine_binary_abstract operation a b)
              | None -> None)
           | None -> None)
        | MachineMove (destination, source) ->
          option_map (fun a -> (destination, a) :: [])
            (machine_operand_abstract occurrence file source)
        | MachineComplement (destination, source) ->
          option_map (fun a -> (destination, (interval_complement a)) :: [])
            (machine_operand_abstract occurrence file source)
        | MachineImmediateShift (operation, destination, source, amount) ->
          (match machine_read_abstract occurrence file source with
           | Some a ->
             option_map (fun c -> (destination, c) :: [])
               (interval_immediate_shift operation a amount)
           | None -> None)
        | MachineRegisterShift (operation, destination, source, amount) ->
          (match machine_read_abstract occurrence file source with
           | Some a ->
             (match machine_read_abstract occurrence file amount with
              | Some b ->
                option_map (fun c -> (destination, c) :: [])
                  (interval_register_shift operation a b)
              | None -> None)
           | None -> None)
        | MachineMultiplyLong (low, high, lhs, rhs) ->
          (match machine_read_abstract occurrence file lhs with
           | Some a ->
             (match machine_read_abstract occurrence file rhs with
              | Some b ->
                option_map (fun c -> (low, c) :: ((high,
                  (machine_high_product a b)) :: [])) (interval_mul a b)
              | None -> None)
           | None -> None))
  else None

(** val machine_commit :
    'a1 register_file -> 'a1 machine_results -> 'a1 register_file **)

let rec machine_commit file = function
| [] -> file
| p :: rest ->
  let (name, value) = p in
  machine_commit (register_write file name value) rest

(** val uint_of_char : char -> uint option -> uint option **)

let uint_of_char a = function
| Some d0 ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then if b0
         then if b1
              then if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D7 d0)
                             else None
                        else None
              else if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D3 d0)
                             else None
                        else None
         else if b1
              then if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D5 d0)
                             else None
                        else None
              else if b2
                   then if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D9 d0)
                             else None
                        else None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D1 d0)
                             else None
                        else None
    else if b0
         then if b1
              then if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D6 d0)
                             else None
                        else None
              else if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D2 d0)
                             else None
                        else None
         else if b1
              then if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D4 d0)
                             else None
                        else None
              else if b2
                   then if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D8 d0)
                             else None
                        else None
                   else if b3
                        then if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some (D0 d0)
                             else None
                        else None)
    a
| None -> None

module NilEmpty =
 struct
  (** val uint_of_string : char list -> uint option **)

  let rec uint_of_string = function
  | [] -> Some Nil
  | a::s0 -> uint_of_char a (uint_of_string s0)
 end

module NilZero =
 struct
  (** val uint_of_string : char list -> uint option **)

  let uint_of_string s = match s with
  | [] -> None
  | _::_ -> NilEmpty.uint_of_string s

  (** val int_of_string : char list -> signed_int option **)

  let int_of_string s = match s with
  | [] -> None
  | a::s' ->
    if (=) a '-'
    then option_map (fun x -> Neg x) (uint_of_string s')
    else option_map (fun x -> Pos x) (uint_of_string s)
 end

(** val wire_has_tokens_with_work :
    Big_int_Z.big_int -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int **)

let rec wire_has_tokens_with_work count tokens =
  if Coq_Z.leb count Big_int_Z.zero_big_int
  then (true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
  else (match tokens with
        | [] -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
        | _ :: rest ->
          let (ok, work) =
            wire_has_tokens_with_work
              (Coq_Z.sub count Big_int_Z.unit_big_int) rest
          in
          (ok, (Big_int_Z.succ_big_int work)))

type flow_edge = { flow_source : Big_int_Z.big_int;
                   flow_target : Big_int_Z.big_int;
                   flow_capacity : Big_int_Z.big_int;
                   flow_cost : Big_int_Z.big_int }

type flow_graph = { flow_vertices : Big_int_Z.big_int;
                    flow_entry : Big_int_Z.big_int;
                    flow_exit : Big_int_Z.big_int; flow_edges : flow_edge list }

type flow_witness = { flow_columns : Big_int_Z.big_int list;
                      flow_primal : q list; flow_potential : q list;
                      flow_lower : q list; flow_upper : q list;
                      flow_claimed : q }

(** val flow_supply : flow_graph -> Big_int_Z.big_int -> q **)

let flow_supply g v =
  qminus
    (if Nat.eqb v g.flow_entry
     then { qnum = Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int }
     else { qnum = Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int })
    (if Nat.eqb v g.flow_exit
     then { qnum = Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int }
     else { qnum = Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int })

type array_construction_work = { construction_list_nodes : Big_int_Z.big_int;
                                 construction_writes : Big_int_Z.big_int;
                                 construction_requested_slots : Big_int_Z.big_int }

(** val construction_length :
    'a1 list -> Big_int_Z.big_int * Big_int_Z.big_int **)

let rec construction_length = function
| [] ->
  (Big_int_Z.zero_big_int, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| _ :: rest ->
  let (size1, work) = construction_length rest in
  ((Big_int_Z.succ_big_int size1), (Big_int_Z.succ_big_int work))

(** val construction_fill :
    'a1 list -> Big_int_Z.big_int -> 'a1 array -> 'a1
    array * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let rec construction_fill xs index array0 =
  match xs with
  | [] ->
    (array0, ((Big_int_Z.succ_big_int Big_int_Z.zero_big_int),
      Big_int_Z.zero_big_int))
  | value :: rest ->
    let (next, p) =
      construction_fill rest (Big_int_Z.succ_big_int index)
        (count_array_set array0 index value)
    in
    let (nodes, writes) = p in
    (next, ((Big_int_Z.succ_big_int nodes), (Big_int_Z.succ_big_int writes)))

(** val count_array_of_list_work :
    'a1 -> 'a1 list -> 'a1 array option * array_construction_work **)

let count_array_of_list_work default xs =
  let (size1, length_work) = construction_length xs in
  if count_array_dimension_ok size1
  then let array0 = make (count_array_index size1) default in
       if Nat.eqb (count_array_length array0) size1
       then let (next, p) = construction_fill xs Big_int_Z.zero_big_int array0
            in
            let (fill_work, writes) = p in
            ((Some next), { construction_list_nodes =
            (add length_work fill_work); construction_writes = writes;
            construction_requested_slots = size1 })
       else (None, { construction_list_nodes = length_work;
              construction_writes = Big_int_Z.zero_big_int;
              construction_requested_slots = size1 })
  else (None, { construction_list_nodes = length_work; construction_writes =
         Big_int_Z.zero_big_int; construction_requested_slots =
         Big_int_Z.zero_big_int })

(** val construction_zero : array_construction_work **)

let construction_zero =
  { construction_list_nodes = Big_int_Z.zero_big_int; construction_writes =
    Big_int_Z.zero_big_int; construction_requested_slots =
    Big_int_Z.zero_big_int }

(** val construction_add :
    array_construction_work -> array_construction_work ->
    array_construction_work **)

let construction_add a b =
  { construction_list_nodes =
    (add a.construction_list_nodes b.construction_list_nodes);
    construction_writes = (add a.construction_writes b.construction_writes);
    construction_requested_slots =
    (add a.construction_requested_slots b.construction_requested_slots) }

(** val construction_map :
    ('a1 -> 'a2) -> 'a1 list -> 'a2 list * Big_int_Z.big_int **)

let rec construction_map f = function
| [] -> ([], (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| x :: rest ->
  let (ys, work) = construction_map f rest in
  (((f x) :: ys), (Big_int_Z.succ_big_int work))

(** val flow_columns_shape_work :
    Big_int_Z.big_int -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int **)

let rec flow_columns_shape_work edge_count = function
| [] -> (true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| column :: rest ->
  let (valid, work) = flow_columns_shape_work edge_count rest in
  (((&&) ((&&) (Nat.ltb column edge_count) (count_array_dimension_ok column))
     valid),
  (Big_int_Z.succ_big_int work))

(** val flow_input_shape_work :
    flow_graph -> flow_witness -> bool * Big_int_Z.big_int **)

let flow_input_shape_work g w =
  let (edges, we) = construction_length g.flow_edges in
  let (columns, wc) = construction_length w.flow_columns in
  let (primal, wx) = construction_length w.flow_primal in
  let (potential, wp) = construction_length w.flow_potential in
  let (lower, wl) = construction_length w.flow_lower in
  let (upper, wu) = construction_length w.flow_upper in
  let (valid, wv) = flow_columns_shape_work edges w.flow_columns in
  (((&&)
     ((&&)
       ((&&)
         ((&&) ((&&) (Nat.eqb columns edges) (Nat.eqb primal edges))
           (Nat.eqb potential g.flow_vertices))
         (Nat.eqb lower edges))
       (Nat.eqb upper edges))
     valid),
  (add (add (add (add (add (add we wc) wx) wp) wl) wu) wv))

(** val flow_array_index : Big_int_Z.big_int -> Uint63.t **)

let flow_array_index i =
  of_Z (Coq_Z.of_nat i)

(** val flow_array_length : 'a1 array -> Big_int_Z.big_int **)

let flow_array_length a =
  Coq_Z.to_nat (to_Z (length0 a))

(** val flow_array_get : 'a1 array -> Big_int_Z.big_int -> 'a1 **)

let flow_array_get a i =
  get a (flow_array_index i)

type flow_array_witness = { flow_array_columns : Uint63.t array;
                            flow_array_primal : q array;
                            flow_array_potential : q array;
                            flow_array_lower : q array;
                            flow_array_upper : q array; flow_array_claimed : 
                            q }

(** val flow_array_x : flow_array_witness -> Big_int_Z.big_int -> q **)

let flow_array_x w i =
  get w.flow_array_primal (flow_array_get w.flow_array_columns i)

(** val flow_array_p : flow_array_witness -> Big_int_Z.big_int -> q **)

let flow_array_p w v =
  flow_array_get w.flow_array_potential v

(** val flow_array_l : flow_array_witness -> Big_int_Z.big_int -> q **)

let flow_array_l w i =
  flow_array_get w.flow_array_lower i

(** val flow_array_u : flow_array_witness -> Big_int_Z.big_int -> q **)

let flow_array_u w i =
  flow_array_get w.flow_array_upper i

(** val flow_array_add : q array -> Big_int_Z.big_int -> q -> q array **)

let flow_array_add a v amount =
  set a (flow_array_index v) (qplus (flow_array_get a v) amount)

(** val flow_array_edge_balance : q array -> flow_edge -> q -> q array **)

let flow_array_edge_balance a e x =
  flow_array_add (flow_array_add a e.flow_source x) e.flow_target (qopp x)

type flow_array_scan_result = { flow_array_scan_ok : bool;
                                flow_array_balances : q array;
                                flow_array_seen : bool array;
                                flow_array_primal_sum : q;
                                flow_array_dual_sum : q;
                                flow_array_edge_visits : Big_int_Z.big_int }

(** val flow_array_edge_ok :
    Big_int_Z.big_int -> flow_array_witness -> Big_int_Z.big_int -> flow_edge
    -> bool array -> bool **)

let flow_array_edge_ok vertices w i e seen =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&)
              ((&&)
                ((&&)
                  ((&&)
                    ((&&) (Nat.ltb e.flow_source vertices)
                      (Nat.ltb e.flow_target vertices))
                    (Coq_Z.leb Big_int_Z.zero_big_int e.flow_capacity))
                  (Coq_Z.leb Big_int_Z.zero_big_int e.flow_cost))
                (ltb0 (flow_array_get w.flow_array_columns i)
                  (length0 w.flow_array_primal)))
              (negb (get seen (flow_array_get w.flow_array_columns i))))
            (qle_bool { qnum = Big_int_Z.zero_big_int; qden =
              Big_int_Z.unit_big_int } (flow_array_x w i)))
          (qle_bool (flow_array_x w i) (inject_Z e.flow_capacity)))
        (qle_bool { qnum = Big_int_Z.zero_big_int; qden =
          Big_int_Z.unit_big_int } (flow_array_l w i)))
      (qle_bool { qnum = Big_int_Z.zero_big_int; qden =
        Big_int_Z.unit_big_int } (flow_array_u w i)))
    (qeq_bool
      (qplus
        (qminus
          (qminus (flow_array_p w e.flow_source)
            (flow_array_p w e.flow_target))
          (flow_array_l w i))
        (flow_array_u w i))
      (inject_Z e.flow_cost))

(** val flow_array_step :
    Big_int_Z.big_int -> flow_array_witness -> Big_int_Z.big_int -> flow_edge
    -> flow_array_scan_result -> flow_array_scan_result **)

let flow_array_step vertices w index e state0 =
  { flow_array_scan_ok =
    ((&&) state0.flow_array_scan_ok
      (flow_array_edge_ok vertices w index e state0.flow_array_seen));
    flow_array_balances =
    (flow_array_edge_balance state0.flow_array_balances e
      (flow_array_x w index));
    flow_array_seen =
    (set state0.flow_array_seen (flow_array_get w.flow_array_columns index)
      true);
    flow_array_primal_sum =
    (qplus state0.flow_array_primal_sum
      (qmult (inject_Z e.flow_cost) (flow_array_x w index)));
    flow_array_dual_sum =
    (qplus state0.flow_array_dual_sum
      (qmult (inject_Z e.flow_capacity) (flow_array_u w index)));
    flow_array_edge_visits = (Big_int_Z.succ_big_int
    state0.flow_array_edge_visits) }

(** val flow_array_scan :
    Big_int_Z.big_int -> flow_array_witness -> flow_edge list ->
    Big_int_Z.big_int -> flow_array_scan_result -> flow_array_scan_result **)

let rec flow_array_scan vertices w edges index state0 =
  match edges with
  | [] -> state0
  | e :: rest ->
    flow_array_scan vertices w rest (Big_int_Z.succ_big_int index)
      (flow_array_step vertices w index e state0)

(** val flow_array_initial :
    Big_int_Z.big_int -> Big_int_Z.big_int -> flow_array_scan_result **)

let flow_array_initial vertices edges =
  { flow_array_scan_ok = true; flow_array_balances =
    (make (flow_array_index vertices) { qnum = Big_int_Z.zero_big_int; qden =
      Big_int_Z.unit_big_int });
    flow_array_seen = (make (flow_array_index edges) false);
    flow_array_primal_sum = { qnum = Big_int_Z.zero_big_int; qden =
    Big_int_Z.unit_big_int }; flow_array_dual_sum = { qnum =
    Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int };
    flow_array_edge_visits = Big_int_Z.zero_big_int }

type flow_conversion_work = { flow_shape_nodes : Big_int_Z.big_int;
                              flow_column_map_nodes : Big_int_Z.big_int;
                              flow_array_construction : array_construction_work }

(** val flow_array_witness_of_list_work :
    flow_graph -> flow_witness -> flow_array_witness
    option * flow_conversion_work **)

let flow_array_witness_of_list_work g w =
  let (shape, shape_work) = flow_input_shape_work g w in
  if shape
  then let (column_list, map_work) =
         construction_map flow_array_index w.flow_columns
       in
       let (columns, wc) =
         count_array_of_list_work (flow_array_index Big_int_Z.zero_big_int)
           column_list
       in
       let (primal, wx) =
         count_array_of_list_work { qnum = Big_int_Z.zero_big_int; qden =
           Big_int_Z.unit_big_int } w.flow_primal
       in
       let (potential, wp) =
         count_array_of_list_work { qnum = Big_int_Z.zero_big_int; qden =
           Big_int_Z.unit_big_int } w.flow_potential
       in
       let (lower, wl) =
         count_array_of_list_work { qnum = Big_int_Z.zero_big_int; qden =
           Big_int_Z.unit_big_int } w.flow_lower
       in
       let (upper, wu) =
         count_array_of_list_work { qnum = Big_int_Z.zero_big_int; qden =
           Big_int_Z.unit_big_int } w.flow_upper
       in
       ((match columns with
         | Some c ->
           (match primal with
            | Some x ->
              (match potential with
               | Some p ->
                 (match lower with
                  | Some l ->
                    (match upper with
                     | Some u ->
                       Some { flow_array_columns = c; flow_array_primal = x;
                         flow_array_potential = p; flow_array_lower = l;
                         flow_array_upper = u; flow_array_claimed =
                         w.flow_claimed }
                     | None -> None)
                  | None -> None)
               | None -> None)
            | None -> None)
         | None -> None),
       { flow_shape_nodes = shape_work; flow_column_map_nodes = map_work;
       flow_array_construction =
       (construction_add wc
         (construction_add wx (construction_add wp (construction_add wl wu)))) })
  else (None, { flow_shape_nodes = shape_work; flow_column_map_nodes =
         Big_int_Z.zero_big_int; flow_array_construction =
         construction_zero })

(** val wire_space : char -> bool **)

let wire_space c =
  existsb ((=) c)
    (map ascii_of_nat ((Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))))))))) :: ((Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))) :: ((Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))))))))))))) :: ((Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))) :: [])))))

(** val wire_words : char list -> char list -> char list list **)

let rec wire_words input current =
  match input with
  | [] ->
    (match current with
     | [] -> []
     | _ :: _ -> (string_of_list_ascii (rev_append current [])) :: [])
  | c::rest ->
    if wire_space c
    then (match current with
          | [] -> wire_words rest []
          | _ :: _ ->
            (string_of_list_ascii (rev_append current [])) :: (wire_words
                                                                rest []))
    else wire_words rest (c :: current)

(** val wire_integer : char list -> Big_int_Z.big_int option **)

let wire_integer s =
  option_map Coq_Z.of_int (NilZero.int_of_string s)

(** val wire_integers : char list list -> Big_int_Z.big_int list option **)

let rec wire_integers = function
| [] -> Some []
| word :: rest ->
  (match wire_integer word with
   | Some x ->
     (match wire_integers rest with
      | Some xs -> Some (x :: xs)
      | None -> None)
   | None -> None)

type 'a parser0 =
  Big_int_Z.big_int list -> ('a * Big_int_Z.big_int list) option

(** val pbind : 'a1 parser0 -> ('a1 -> 'a2 parser0) -> 'a2 parser0 **)

let pbind p f input =
  match p input with
  | Some p0 -> let (value, rest) = p0 in f value rest
  | None -> None

(** val preturn : 'a1 -> 'a1 parser0 **)

let preturn value input =
  Some (value, input)

(** val read_z : Big_int_Z.big_int parser0 **)

let read_z = function
| [] -> None
| x :: rest -> Some (x, rest)

(** val read_nat : Big_int_Z.big_int parser0 **)

let read_nat =
  pbind read_z (fun x rest ->
    if Coq_Z.leb Big_int_Z.zero_big_int x
    then Some ((Coq_Z.to_nat x), rest)
    else None)

(** val read_size_with_work :
    Big_int_Z.big_int list -> (Big_int_Z.big_int * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_size_with_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| x :: rest ->
  let (enough, work) = wire_has_tokens_with_work x rest in
  ((if (&&) (Coq_Z.leb Big_int_Z.zero_big_int x) enough
    then Some ((Coq_Z.to_nat x), rest)
    else None),
  (Big_int_Z.succ_big_int work))

(** val read_size : Big_int_Z.big_int parser0 **)

let read_size input =
  fst (read_size_with_work input)

(** val read_q : q parser0 **)

let read_q =
  pbind read_z (fun numerator ->
    pbind read_z (fun denominator rest ->
      if Coq_Z.ltb Big_int_Z.zero_big_int denominator
      then Some ({ qnum = numerator; qden = (Coq_Z.to_pos denominator) },
             rest)
      else None))

(** val read_many : Big_int_Z.big_int -> 'a1 parser0 -> 'a1 list parser0 **)

let rec read_many n0 p =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> preturn [])
    (fun k ->
    pbind p (fun x -> pbind (read_many k p) (fun xs -> preturn (x :: xs))))
    n0

(** val rename_occurrence :
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> instruction_occurrence ->
    instruction_occurrence **)

let rename_occurrence f o =
  { occurrence_number = (f o.occurrence_number); occurrence_address =
    o.occurrence_address }

(** val occurrence_rank :
    Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let occurrence_rank numbers n0 =
  length (filter (fun i -> Nat.ltb i n0) numbers)

type retirement_instruction =
| RetirementNumeric of machine_numeric_instruction
| RetirementBranch of Big_int_Z.big_int
| RetirementBranchLink of Big_int_Z.big_int

(** val retirement_instruction_admitted : retirement_instruction -> bool **)

let retirement_instruction_admitted = function
| RetirementNumeric numeric -> machine_numeric_admitted numeric
| _ -> true

(** val retirement_write_names :
    retirement_instruction -> register_name list **)

let retirement_write_names = function
| RetirementNumeric numeric -> machine_write_names numeric
| RetirementBranch _ -> R15 :: []
| RetirementBranchLink _ -> R14 :: (R15 :: [])

(** val retirement_writes_pc : retirement_instruction -> bool **)

let retirement_writes_pc instruction =
  existsb (fun name -> register_eqb name R15)
    (retirement_write_names instruction)

type retirement_image = Big_int_Z.big_int -> retirement_instruction option

(** val retirement_lookup :
    retirement_image -> instruction_occurrence -> retirement_instruction
    option **)

let retirement_lookup image occurrence =
  match occurrence_pc (Some occurrence) with
  | PcOperand _ ->
    (match image occurrence.occurrence_address with
     | Some instruction ->
       if retirement_instruction_admitted instruction
       then Some instruction
       else None
     | None -> None)
  | PcUnknown _ -> None

type 'a retirement_result = { retirement_registers : 'a register_file;
                              retirement_next_pc : Big_int_Z.big_int }

(** val retirement_finish_abstract :
    signed_interval register_file -> Big_int_Z.big_int -> signed_interval
    retirement_result **)

let retirement_finish_abstract file target =
  { retirement_registers =
    (register_write file R15 (machine_singleton target));
    retirement_next_pc = target }

type ('address, 'value) age_cache =
  'address -> (Big_int_Z.big_int * 'value) option

(** val cache_keep :
    Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 ->
    (Big_int_Z.big_int * 'a1) option **)

let cache_keep capacity age value =
  if Nat.ltb age capacity then Some (age, value) else None

(** val cache_hit : ('a1, 'a2) age_cache -> 'a1 -> bool **)

let cache_hit c address =
  match c address with
  | Some _ -> true
  | None -> false

(** val cache_must_access :
    ('a1 -> 'a1 -> bool) -> Big_int_Z.big_int -> ('a1 -> 'a2) -> ('a1, 'a2)
    age_cache -> 'a1 -> ('a1, 'a2) age_cache **)

let cache_must_access address_eq_dec capacity instruction c accessed address =
  if address_eq_dec address accessed
  then cache_keep capacity Big_int_Z.zero_big_int (instruction accessed)
  else (match c address with
        | Some p ->
          let (age, value) = p in
          cache_keep capacity (Big_int_Z.succ_big_int age) value
        | None -> None)

type lr_busy_block = { lr_busy_base : q; lr_busy_work : q }

type lr_service_state = { lr_service_clock : q;
                          lr_service_block : lr_busy_block }

(** val lr_service_initial : q -> lr_service_state **)

let lr_service_initial theta =
  { lr_service_clock = { qnum = Big_int_Z.zero_big_int; qden =
    Big_int_Z.unit_big_int }; lr_service_block = { lr_busy_base =
    (qopp theta); lr_busy_work = { qnum = Big_int_Z.zero_big_int; qden =
    Big_int_Z.unit_big_int } } }

type machine_round_cache = (Big_int_Z.big_int, Big_int_Z.big_int) age_cache

type machine_round_model = { round_core_model_image : retirement_image;
                             round_core_model_capacity : Big_int_Z.big_int;
                             round_core_model_theta : q;
                             round_core_model_rho : q;
                             round_core_model_request_size : q }

type machine_round_phase =
| RoundMissFI
| RoundDI
| RoundEX
| RoundMEM

type machine_round_reuse =
| RoundReady
| RoundOldDone

type machine_round_task = { round_core_task_occurrence : instruction_occurrence;
                            round_core_task_sequential_pc : Big_int_Z.big_int;
                            round_core_task_phase : machine_round_phase;
                            round_core_task_operands : Big_int_Z.big_int
                                                       register_file;
                            round_core_task_results : Big_int_Z.big_int
                                                      machine_results;
                            round_core_task_cache : machine_round_cache }

type machine_round_slot =
| RoundReusable of machine_round_reuse
| RoundActive of machine_round_task

type machine_round_slots = { round_core_slot0 : machine_round_slot;
                             round_core_slot1 : machine_round_slot;
                             round_core_slot2 : machine_round_slot }

type machine_round_core = { round_core_registers : Big_int_Z.big_int
                                                   register_file;
                            round_core_fetch_pc : Big_int_Z.big_int;
                            round_core_slots : machine_round_slots;
                            round_core_next_issue : Big_int_Z.big_int;
                            round_core_next_request : Big_int_Z.big_int;
                            round_core_cache : machine_round_cache;
                            round_core_service : lr_service_state }

type machine_round_observation =
| RoundFetchObservation of instruction_occurrence * bool
| RoundRetireObservation of instruction_occurrence * Big_int_Z.big_int
   * machine_round_cache

type machine_round_error =
| RoundInvalidModel
| RoundInvalidTask
| RoundMissingInstruction
| RoundUnsupportedInstruction
| RoundUnsupportedAddress
| RoundInvalidResults
| RoundSimultaneousRetirement

type 'a machine_round_result =
| RoundCoreSuccess of 'a
| RoundCoreUnknown of machine_round_error

(** val machine_round_slot_list :
    machine_round_slots -> machine_round_slot list **)

let machine_round_slot_list slots =
  slots.round_core_slot0 :: (slots.round_core_slot1 :: (slots.round_core_slot2 :: []))

(** val machine_round_phase_eqb :
    machine_round_phase -> machine_round_phase -> bool **)

let machine_round_phase_eqb first second =
  match first with
  | RoundMissFI -> (match second with
                    | RoundMissFI -> true
                    | _ -> false)
  | RoundDI -> (match second with
                | RoundDI -> true
                | _ -> false)
  | RoundEX -> (match second with
                | RoundEX -> true
                | _ -> false)
  | RoundMEM -> (match second with
                 | RoundMEM -> true
                 | _ -> false)

(** val machine_round_instruction :
    machine_round_model -> instruction_occurrence ->
    machine_numeric_instruction option **)

let machine_round_instruction model occurrence =
  match retirement_lookup model.round_core_model_image occurrence with
  | Some r ->
    (match r with
     | RetirementNumeric instruction ->
       if retirement_writes_pc (RetirementNumeric instruction)
       then None
       else Some instruction
     | _ -> None)
  | None -> None

(** val machine_round_register_eq_dec :
    register_name -> register_name -> bool **)

let machine_round_register_eq_dec first second =
  match first with
  | R0 -> (match second with
           | R0 -> true
           | _ -> false)
  | R1 -> (match second with
           | R1 -> true
           | _ -> false)
  | R2 -> (match second with
           | R2 -> true
           | _ -> false)
  | R3 -> (match second with
           | R3 -> true
           | _ -> false)
  | R4 -> (match second with
           | R4 -> true
           | _ -> false)
  | R5 -> (match second with
           | R5 -> true
           | _ -> false)
  | R6 -> (match second with
           | R6 -> true
           | _ -> false)
  | R7 -> (match second with
           | R7 -> true
           | _ -> false)
  | R8 -> (match second with
           | R8 -> true
           | _ -> false)
  | R9 -> (match second with
           | R9 -> true
           | _ -> false)
  | R10 -> (match second with
            | R10 -> true
            | _ -> false)
  | R11 -> (match second with
            | R11 -> true
            | _ -> false)
  | R12 -> (match second with
            | R12 -> true
            | _ -> false)
  | R13 -> (match second with
            | R13 -> true
            | _ -> false)
  | R14 -> (match second with
            | R14 -> true
            | _ -> false)
  | R15 -> (match second with
            | R15 -> true
            | _ -> false)
  | CPSR -> (match second with
             | CPSR -> true
             | _ -> false)
  | FP -> (match second with
           | FP -> true
           | _ -> false)
  | IP -> (match second with
           | IP -> true
           | _ -> false)
  | SP -> (match second with
           | SP -> true
           | _ -> false)
  | LR -> (match second with
           | LR -> true
           | _ -> false)
  | PC -> (match second with
           | PC -> true
           | _ -> false)
  | SL -> (match second with
           | SL -> true
           | _ -> false)

(** val machine_round_is_old_done : machine_round_slot -> bool **)

let machine_round_is_old_done = function
| RoundReusable reuse ->
  (match reuse with
   | RoundReady -> false
   | RoundOldDone -> true)
| RoundActive _ -> false

(** val machine_round_find_slot :
    (machine_round_slot -> bool) -> machine_round_slot list ->
    Big_int_Z.big_int -> Big_int_Z.big_int option **)

let rec machine_round_find_slot predicate slots index =
  match slots with
  | [] -> None
  | slot :: rest ->
    if predicate slot
    then Some index
    else machine_round_find_slot predicate rest (Big_int_Z.succ_big_int index)

(** val machine_round_reuse_index :
    machine_round_slots -> Big_int_Z.big_int option **)

let machine_round_reuse_index slots =
  match machine_round_find_slot machine_round_is_old_done
          (machine_round_slot_list slots) Big_int_Z.zero_big_int with
  | Some index -> Some index
  | None ->
    machine_round_find_slot (fun slot ->
      match slot with
      | RoundReusable reuse ->
        (match reuse with
         | RoundReady -> true
         | RoundOldDone -> false)
      | RoundActive _ -> false) (machine_round_slot_list slots)
      Big_int_Z.zero_big_int

(** val machine_round_oldest_di :
    machine_round_slot list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) option **)

let rec machine_round_oldest_di slots index =
  match slots with
  | [] -> None
  | slot :: rest ->
    let later = machine_round_oldest_di rest (Big_int_Z.succ_big_int index) in
    (match slot with
     | RoundReusable _ -> later
     | RoundActive task ->
       (match task.round_core_task_phase with
        | RoundDI ->
          let serial = task.round_core_task_occurrence.occurrence_number in
          (match later with
           | Some p ->
             let (_, age) = p in
             if Nat.leb serial age then Some (index, serial) else later
           | None -> Some (index, serial))
        | _ -> later))

(** val machine_round_decode_index :
    machine_round_slots -> Big_int_Z.big_int option **)

let machine_round_decode_index slots =
  option_map fst
    (machine_round_oldest_di (machine_round_slot_list slots)
      Big_int_Z.zero_big_int)

(** val machine_round_slot_reservations :
    machine_round_model -> machine_round_slot -> Big_int_Z.big_int list **)

let machine_round_slot_reservations model = function
| RoundReusable _ -> []
| RoundActive task ->
  (match task.round_core_task_phase with
   | RoundMissFI -> []
   | RoundDI -> []
   | _ ->
     (match machine_round_instruction model task.round_core_task_occurrence with
      | Some instruction -> machine_dependency_keys instruction
      | None -> []))

(** val machine_round_chosen :
    Big_int_Z.big_int option -> Big_int_Z.big_int -> bool **)

let machine_round_chosen chosen index =
  match chosen with
  | Some selected -> Nat.eqb selected index
  | None -> false

type 'a numeric_input_result =
| NumericInputDecoded of 'a
| NumericInputInvalid
| NumericInputUnsupported

(** val numeric_register_table : register_name list **)

let numeric_register_table =
  R0 :: (R1 :: (R2 :: (R3 :: (R4 :: (R5 :: (R6 :: (R7 :: (R8 :: (R9 :: (R10 :: (R11 :: (R12 :: (R13 :: (R14 :: (R15 :: (CPSR :: (FP :: (IP :: (SP :: (LR :: (PC :: (SL :: []))))))))))))))))))))))

(** val numeric_read_register : register_name parser0 **)

let numeric_read_register =
  pbind read_z (fun tag rest ->
    match find (fun name -> Coq_Z.eqb tag (Coq_Z.of_nat (register_tag name)))
            numeric_register_table with
    | Some name -> Some (name, rest)
    | None -> None)

(** val numeric_register_token : register_name -> Big_int_Z.big_int **)

let numeric_register_token name =
  Coq_Z.of_nat (register_tag name)

(** val numeric_decode_document :
    Big_int_Z.big_int -> 'a1 parser0 -> char list -> 'a1 numeric_input_result **)

let numeric_decode_document magic read_body input =
  match wire_integers (wire_words input []) with
  | Some l ->
    (match l with
     | [] -> NumericInputInvalid
     | actual :: l0 ->
       (match l0 with
        | [] -> NumericInputInvalid
        | version :: body ->
          if Coq_Z.eqb actual magic
          then if Coq_Z.eqb version Big_int_Z.unit_big_int
               then (match read_body body with
                     | Some p ->
                       let (value, l1) = p in
                       (match l1 with
                        | [] -> NumericInputDecoded value
                        | _ :: _ -> NumericInputInvalid)
                     | None -> NumericInputInvalid)
               else NumericInputUnsupported
          else NumericInputInvalid))
  | None -> NumericInputInvalid

type asm_operand =
| AsmName of char list
| AsmInteger of Big_int_Z.big_int
| AsmImmediate of Big_int_Z.big_int
| AsmShift of char list * asm_operand
| AsmAddress of char list * Big_int_Z.big_int

type asm_statement =
| AsmLabel of char list
| AsmCommand of char list * asm_operand list

(** val assembly_register_names : (char list * register_name) list **)

let assembly_register_names =
  (('r'::('0'::[])), R0) :: ((('r'::('1'::[])), R1) :: ((('r'::('2'::[])),
    R2) :: ((('r'::('3'::[])), R3) :: ((('r'::('4'::[])),
    R4) :: ((('r'::('5'::[])), R5) :: ((('r'::('6'::[])),
    R6) :: ((('r'::('7'::[])), R7) :: ((('r'::('8'::[])),
    R8) :: ((('r'::('9'::[])), R9) :: ((('r'::('1'::('0'::[]))),
    R10) :: ((('r'::('1'::('1'::[]))), R11) :: ((('r'::('1'::('2'::[]))),
    R12) :: ((('r'::('1'::('3'::[]))), R13) :: ((('r'::('1'::('4'::[]))),
    R14) :: ((('r'::('1'::('5'::[]))), R15) :: ((('s'::('l'::[])),
    SL) :: ((('f'::('p'::[])), FP) :: ((('i'::('p'::[])),
    IP) :: ((('s'::('p'::[])), SP) :: ((('l'::('r'::[])),
    LR) :: ((('p'::('c'::[])), PC) :: [])))))))))))))))))))))

(** val assembly_lookup :
    char list -> (char list * 'a1) list -> 'a1 option **)

let rec assembly_lookup name = function
| [] -> None
| p :: rest ->
  let (key, value) = p in
  if eqb2 name key then Some value else assembly_lookup name rest

(** val assembly_register : asm_operand -> register_name option **)

let assembly_register = function
| AsmName name -> assembly_lookup name assembly_register_names
| _ -> None

(** val assembly_word_literalb : Big_int_Z.big_int -> bool **)

let assembly_word_literalb value =
  (&&)
    (Coq_Z.leb (Big_int_Z.minus_big_int (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      Big_int_Z.unit_big_int)))))))))))))))))))))))))))))))) value)
    (Coq_Z.leb value
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int))))))))))))))))))))))))))))))))

type assembly_lexeme =
| AsmLexName of char list
| AsmLexInteger of Big_int_Z.big_int
| AsmLexHash
| AsmLexComma
| AsmLexColon
| AsmLexEol
| AsmLexLeftBracket
| AsmLexRightBracket

(** val assembly_ascii_between :
    Big_int_Z.big_int -> Big_int_Z.big_int -> char -> bool **)

let assembly_ascii_between lo hi c =
  (&&) (Nat.leb lo (nat_of_ascii c)) (Nat.leb (nat_of_ascii c) hi)

(** val assembly_digit : char -> bool **)

let assembly_digit c =
  assembly_ascii_between (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))
    c

(** val assembly_name_start : char -> bool **)

let assembly_name_start c =
  (||)
    ((||)
      (assembly_ascii_between (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        c)
      (assembly_ascii_between (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        c))
    (existsb ((=) c)
      (map ascii_of_nat ((Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) :: ((Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))) :: ((Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))) :: ((Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))) :: []))))))

(** val assembly_name_continue : char -> bool **)

let assembly_name_continue c =
  (||) (assembly_name_start c) (assembly_digit c)

(** val assembly_space : char -> bool **)

let assembly_space c =
  existsb ((=) c)
    (map ascii_of_nat ((Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))))))))) :: ((Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))))))))))))) :: ((Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))) :: []))))

(** val assembly_comment_char : char -> bool **)

let assembly_comment_char c =
  negb
    ((=) c
      (ascii_of_nat (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))

(** val assembly_punctuation : char -> assembly_lexeme option **)

let assembly_punctuation c =
  if (=) c
       (ascii_of_nat (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int
         Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  then Some AsmLexLeftBracket
  else if (=) c
            (ascii_of_nat (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
       then Some AsmLexRightBracket
       else if (=) c
                 (ascii_of_nat (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))
            then Some AsmLexHash
            else if (=) c
                      (ascii_of_nat (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                        (Big_int_Z.succ_big_int
                        Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))
                 then Some AsmLexComma
                 else if (=) c
                           (ascii_of_nat (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                             (Big_int_Z.succ_big_int
                             Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                      then Some AsmLexColon
                      else if (||)
                                ((=) c
                                  (ascii_of_nat (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    Big_int_Z.zero_big_int))))))))))))
                                ((=) c
                                  (ascii_of_nat (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    (Big_int_Z.succ_big_int
                                    Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                           then Some AsmLexEol
                           else None

(** val assembly_numeric_boundary : char list -> bool **)

let assembly_numeric_boundary = function
| [] -> true
| c::_ ->
  (||)
    ((||) (assembly_space c)
      ((=) c
        (ascii_of_nat (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
    (match assembly_punctuation c with
     | Some _ -> true
     | None -> false)

(** val assembly_span :
    (char -> bool) -> char list -> char list * char list **)

let rec assembly_span p input = match input with
| [] -> ([], [])
| c::tail ->
  if p c
  then let (prefix, rest) = assembly_span p tail in ((c::prefix), rest)
  else ([], input)

(** val assembly_digit_value : char -> Big_int_Z.big_int **)

let assembly_digit_value c =
  Coq_Z.of_nat
    (sub (nat_of_ascii c) (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))

(** val assembly_decimal_fold :
    char list -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec assembly_decimal_fold digits acc =
  match digits with
  | [] -> acc
  | c::tail ->
    assembly_decimal_fold tail
      (Coq_Z.add
        (Coq_Z.mul (Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) acc)
        (assembly_digit_value c))

(** val assembly_read_unsigned :
    char list -> char list -> (assembly_lexeme option * char list) option **)

let assembly_read_unsigned digits rest =
  match digits with
  | [] -> None
  | _::_ ->
    if assembly_numeric_boundary rest
    then Some ((Some (AsmLexInteger
           (assembly_decimal_fold digits Big_int_Z.zero_big_int))), rest)
    else None

(** val assembly_next :
    char -> char list -> (assembly_lexeme option * char list) option **)

let assembly_next c tail =
  if assembly_space c
  then Some (None, tail)
  else (match assembly_punctuation c with
        | Some token0 -> Some ((Some token0), tail)
        | None ->
          if (=) c
               (ascii_of_nat (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
          then let (_, rest) = assembly_span assembly_comment_char tail in
               Some (None, rest)
          else if assembly_name_start c
               then let (body, rest) =
                      assembly_span assembly_name_continue tail
                    in
                    Some ((Some (AsmLexName (c::body))), rest)
               else if assembly_digit c
                    then let (body, rest) = assembly_span assembly_digit tail
                         in
                         assembly_read_unsigned (c::body) rest
                    else if (||)
                              ((=) c
                                (ascii_of_nat (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))
                              ((=) c
                                (ascii_of_nat (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  (Big_int_Z.succ_big_int
                                  Big_int_Z.zero_big_int)))))))))))))))))))))))))))))))))))))))))))))))
                         then let (digits, rest) =
                                assembly_span assembly_digit tail
                              in
                              (match digits with
                               | [] -> None
                               | _::_ ->
                                 if assembly_numeric_boundary rest
                                 then let value =
                                        assembly_decimal_fold digits
                                          Big_int_Z.zero_big_int
                                      in
                                      Some ((Some (AsmLexInteger
                                      (if (=) c
                                            (ascii_of_nat
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              (Big_int_Z.succ_big_int
                                              Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))
                                       then Coq_Z.opp value
                                       else value))),
                                      rest)
                                 else None)
                         else None)

(** val assembly_lex_fuel :
    Big_int_Z.big_int -> char list -> assembly_lexeme list
    numeric_input_result **)

let rec assembly_lex_fuel fuel input =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> NumericInputUnsupported)
    (fun remaining ->
    match input with
    | [] -> NumericInputDecoded []
    | c::tail ->
      (match assembly_next c tail with
       | Some p ->
         let (token0, rest) = p in
         (match assembly_lex_fuel remaining rest with
          | NumericInputDecoded tokens ->
            NumericInputDecoded
              (match token0 with
               | Some t0 -> t0 :: tokens
               | None -> tokens)
          | x -> x)
       | None -> NumericInputInvalid))
    fuel

(** val assembly_lex :
    char list -> assembly_lexeme list numeric_input_result **)

let assembly_lex input =
  assembly_lex_fuel (Big_int_Z.succ_big_int (length1 input)) input

type 'a comparable =
  'a -> 'a -> comparison
  (* singleton inductive, whose constructor was Build_Comparable *)

type 'a finite =
  'a list
  (* singleton inductive, whose constructor was Build_Finite *)

type 'a alphabet = { alphabetComparable : 'a comparable;
                     alphabetFinite : 'a finite }

type 'a numbered = { inj : ('a -> Big_int_Z.big_int);
                     surj : (Big_int_Z.big_int -> 'a);
                     inj_bound : Big_int_Z.big_int }

(** val numberedAlphabet : 'a1 numbered -> 'a1 alphabet **)

let numberedAlphabet n0 =
  { alphabetComparable = (fun x y -> Coq_Pos.compare (n0.inj x) (n0.inj y));
    alphabetFinite =
    (fst
      (Coq_Pos.iter (fun pat ->
        let (l, p) = pat in (((n0.surj p) :: l), (Coq_Pos.succ p))) ([],
        Big_int_Z.unit_big_int) n0.inj_bound)) }

type 'x arrows_right = __

module Coq__2 = struct
 type token =
 | STOP of unit
 | RBRACKET of unit
 | NAME of char list
 | LBRACKET of unit
 | INTEGER of Big_int_Z.big_int
 | HASH of unit
 | EOL of unit
 | EOF of unit
 | COMMA of unit
 | COLON of unit
end
include Coq__2

module Gram =
 struct
  type terminal' =
  | COLON't
  | COMMA't
  | EOF't
  | EOL't
  | HASH't
  | INTEGER't
  | LBRACKET't
  | NAME't
  | RBRACKET't
  | STOP't

  type terminal = terminal'

  (** val terminalNum : terminal numbered **)

  let terminalNum =
    { inj = (fun x ->
      match x with
      | COLON't -> Big_int_Z.unit_big_int
      | COMMA't -> Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int
      | EOF't ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int
      | EOL't ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int)
      | HASH't ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
      | INTEGER't ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int)
      | LBRACKET't ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int)
      | NAME't ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
      | RBRACKET't ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int))
      | STOP't ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
      surj = (fun n0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> COLON't)
            (fun _ -> COLON't)
            (fun _ -> LBRACKET't)
            p0)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> COLON't)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> COLON't)
              (fun _ -> COLON't)
              (fun _ -> RBRACKET't)
              p1)
            (fun _ -> HASH't)
            p0)
          (fun _ -> EOF't)
          p)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> COLON't)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> COLON't)
              (fun _ -> COLON't)
              (fun _ -> STOP't)
              p1)
            (fun _ -> INTEGER't)
            p0)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> COLON't)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> COLON't)
              (fun _ -> COLON't)
              (fun _ -> NAME't)
              p1)
            (fun _ -> EOL't)
            p0)
          (fun _ -> COMMA't)
          p)
        (fun _ -> COLON't)
        n0);
      inj_bound = (Big_int_Z.mult_int_big_int 2
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))) }

  (** val coq_TerminalAlph : terminal alphabet **)

  let coq_TerminalAlph =
    numberedAlphabet terminalNum

  type nonterminal' =
  | Coq_argument'nt
  | Coq_arguments'nt
  | Coq_document'nt
  | Coq_lines'nt
  | Coq_operands'nt
  | Coq_statement'nt

  type nonterminal = nonterminal'

  (** val nonterminalNum : nonterminal numbered **)

  let nonterminalNum =
    { inj = (fun x ->
      match x with
      | Coq_argument'nt -> Big_int_Z.unit_big_int
      | Coq_arguments'nt ->
        Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int
      | Coq_document'nt ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int
      | Coq_lines'nt ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int)
      | Coq_operands'nt ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
      | Coq_statement'nt ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int));
      surj = (fun n0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun _ -> Coq_argument'nt)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_operands'nt)
            p0)
          (fun _ -> Coq_document'nt)
          p)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_statement'nt)
            p0)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_argument'nt)
            (fun _ -> Coq_lines'nt)
            p0)
          (fun _ -> Coq_arguments'nt)
          p)
        (fun _ -> Coq_argument'nt)
        n0);
      inj_bound = (Big_int_Z.mult_int_big_int 2
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      Big_int_Z.unit_big_int)) }

  (** val coq_NonTerminalAlph : nonterminal alphabet **)

  let coq_NonTerminalAlph =
    numberedAlphabet nonterminalNum

  type symbol =
  | T of terminal
  | NT of nonterminal

  (** val symbol_rect :
      (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1 **)

  let symbol_rect f f0 = function
  | T t0 -> f t0
  | NT n0 -> f0 n0

  (** val symbol_rec :
      (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1 **)

  let symbol_rec f f0 = function
  | T t0 -> f t0
  | NT n0 -> f0 n0

  (** val coq_SymbolAlph : symbol alphabet **)

  let coq_SymbolAlph =
    { alphabetComparable = (fun x y ->
      match x with
      | T x0 ->
        (match y with
         | T y0 -> coq_TerminalAlph.alphabetComparable x0 y0
         | NT _ -> Gt)
      | NT x0 ->
        (match y with
         | T _ -> Lt
         | NT y0 -> coq_NonTerminalAlph.alphabetComparable x0 y0));
      alphabetFinite =
      (app (map (fun x -> T x) coq_TerminalAlph.alphabetFinite)
        (map (fun x -> NT x) coq_NonTerminalAlph.alphabetFinite)) }

  type terminal_semantic_type = __

  type nonterminal_semantic_type = __

  type symbol_semantic_type = __

  type token = Coq__2.token

  (** val token_term : token -> terminal **)

  let token_term = function
  | STOP _ -> STOP't
  | RBRACKET _ -> RBRACKET't
  | NAME _ -> NAME't
  | LBRACKET _ -> LBRACKET't
  | INTEGER _ -> INTEGER't
  | HASH _ -> HASH't
  | EOL _ -> EOL't
  | EOF _ -> EOF't
  | COMMA _ -> COMMA't
  | COLON _ -> COLON't

  (** val token_sem : token -> symbol_semantic_type **)

  let token_sem = function
  | STOP x -> Obj.magic x
  | RBRACKET x -> Obj.magic x
  | NAME x -> Obj.magic x
  | LBRACKET x -> Obj.magic x
  | INTEGER x -> Obj.magic x
  | HASH x -> Obj.magic x
  | EOL x -> Obj.magic x
  | EOF x -> Obj.magic x
  | COMMA x -> Obj.magic x
  | COLON x -> Obj.magic x

  type production' =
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
  | Prod'argument'0

  type production = production'

  (** val productionNum : production numbered **)

  let productionNum =
    { inj = (fun x ->
      match x with
      | Prod'statement'1 -> Big_int_Z.unit_big_int
      | Prod'statement'0 ->
        Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int
      | Prod'operands'1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int
      | Prod'operands'0 ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int)
      | Prod'lines'2 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
      | Prod'lines'1 ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int)
      | Prod'lines'0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int)
      | Prod'document'0 ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
      | Prod'arguments'1 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int))
      | Prod'arguments'0 ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
      | Prod'argument'6 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
      | Prod'argument'5 ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
      | Prod'argument'4 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
      | Prod'argument'3 ->
        Big_int_Z.mult_int_big_int 2
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
      | Prod'argument'2 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          Big_int_Z.unit_big_int))
      | Prod'argument'1 ->
        Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          Big_int_Z.unit_big_int)))
      | Prod'argument'0 ->
        (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
          (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
          (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))));
      surj = (fun n0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'argument'2)
              p1)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'argument'6)
              p1)
            (fun _ -> Prod'lines'0)
            p0)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'argument'4)
              p1)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun p2 ->
              (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
                (fun _ -> Prod'statement'1)
                (fun _ -> Prod'statement'1)
                (fun _ -> Prod'argument'0)
                p2)
              (fun _ -> Prod'arguments'1)
              p1)
            (fun _ -> Prod'lines'2)
            p0)
          (fun _ -> Prod'operands'1)
          p)
        (fun p ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'argument'3)
              p1)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'arguments'0)
              p1)
            (fun _ -> Prod'lines'1)
            p0)
          (fun p0 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'statement'1)
              (fun _ -> Prod'argument'5)
              p1)
            (fun p1 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> Prod'statement'1)
              (fun p2 ->
              (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
                (fun _ -> Prod'statement'1)
                (fun _ -> Prod'statement'1)
                (fun _ -> Prod'argument'1)
                p2)
              (fun _ -> Prod'document'0)
              p1)
            (fun _ -> Prod'operands'0)
            p0)
          (fun _ -> Prod'statement'0)
          p)
        (fun _ -> Prod'statement'1)
        n0);
      inj_bound =
      ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
      (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))) }

  (** val coq_ProductionAlph : production alphabet **)

  let coq_ProductionAlph =
    numberedAlphabet productionNum

  (** val prod_contents :
      production -> (nonterminal * symbol list, symbol_semantic_type
      arrows_right) sigT **)

  let prod_contents p =
    let box = fun x x0 -> ExistT (x, x0) in
    (match p with
     | Prod'statement'1 ->
       Obj.magic box (Coq_statement'nt, ((NT Coq_operands'nt) :: ((T
         NAME't) :: []))) (fun _2 _1 -> AsmCommand (_1, _2))
     | Prod'statement'0 ->
       Obj.magic box (Coq_statement'nt, ((T COLON't) :: ((T NAME't) :: [])))
         (fun _ _1 -> AsmLabel _1)
     | Prod'operands'1 ->
       Obj.magic box (Coq_operands'nt, ((NT Coq_arguments'nt) :: []))
         (fun _1 -> _1)
     | Prod'operands'0 -> Obj.magic box (Coq_operands'nt, []) []
     | Prod'lines'2 ->
       Obj.magic box (Coq_lines'nt, ((NT Coq_lines'nt) :: ((T EOL't) :: ((NT
         Coq_statement'nt) :: [])))) (fun _3 _ _1 -> _1 :: _3)
     | Prod'lines'1 ->
       Obj.magic box (Coq_lines'nt, ((NT Coq_lines'nt) :: ((T EOL't) :: [])))
         (fun _2 _ -> _2)
     | Prod'lines'0 -> Obj.magic box (Coq_lines'nt, []) []
     | Prod'document'0 ->
       Obj.magic box (Coq_document'nt, ((T EOF't) :: ((NT
         Coq_lines'nt) :: []))) (fun _ _1 -> _1)
     | Prod'arguments'1 ->
       Obj.magic box (Coq_arguments'nt, ((NT Coq_arguments'nt) :: ((T
         COMMA't) :: ((NT Coq_argument'nt) :: [])))) (fun _3 _ _1 -> _1 :: _3)
     | Prod'arguments'0 ->
       Obj.magic box (Coq_arguments'nt, ((NT Coq_argument'nt) :: []))
         (fun _1 -> _1 :: [])
     | Prod'argument'6 ->
       Obj.magic box (Coq_argument'nt, ((T RBRACKET't) :: ((T
         INTEGER't) :: ((T HASH't) :: ((T COMMA't) :: ((T NAME't) :: ((T
         LBRACKET't) :: []))))))) (fun _ _5 _ _ _2 _ -> AsmAddress (_2, _5))
     | Prod'argument'5 ->
       Obj.magic box (Coq_argument'nt, ((T RBRACKET't) :: ((T NAME't) :: ((T
         LBRACKET't) :: [])))) (fun _ _2 _ -> AsmAddress (_2,
         Big_int_Z.zero_big_int))
     | Prod'argument'4 ->
       Obj.magic box (Coq_argument'nt, ((T NAME't) :: ((T NAME't) :: [])))
         (fun _2 _1 -> AsmShift (_1, (AsmName _2)))
     | Prod'argument'3 ->
       Obj.magic box (Coq_argument'nt, ((T INTEGER't) :: ((T HASH't) :: ((T
         NAME't) :: [])))) (fun _3 _ _1 -> AsmShift (_1, (AsmImmediate _3)))
     | Prod'argument'2 ->
       Obj.magic box (Coq_argument'nt, ((T INTEGER't) :: ((T HASH't) :: [])))
         (fun _2 _ -> AsmImmediate _2)
     | Prod'argument'1 ->
       Obj.magic box (Coq_argument'nt, ((T INTEGER't) :: [])) (fun _1 ->
         AsmInteger _1)
     | Prod'argument'0 ->
       Obj.magic box (Coq_argument'nt, ((T NAME't) :: [])) (fun _1 -> AsmName
         _1))

  (** val prod_lhs : production -> nonterminal **)

  let prod_lhs p =
    fst (projT1 (prod_contents p))

  (** val prod_rhs_rev : production -> symbol list **)

  let prod_rhs_rev p =
    snd (projT1 (prod_contents p))

  (** val prod_action : production -> symbol_semantic_type arrows_right **)

  let prod_action p =
    projT2 (prod_contents p)

  type parse_tree =
  | Terminal_pt of token
  | Non_terminal_pt of production * token list * parse_tree_list
  and parse_tree_list =
  | Nil_ptl
  | Cons_ptl of symbol list * token list * parse_tree_list * symbol
     * token list * parse_tree

  (** val parse_tree_rect :
      (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1)
      -> symbol -> token list -> parse_tree -> 'a1 **)

  let parse_tree_rect f f0 _ _ = function
  | Terminal_pt tok -> f tok
  | Non_terminal_pt (prod0, word, p0) -> f0 prod0 word p0

  (** val parse_tree_rec :
      (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1)
      -> symbol -> token list -> parse_tree -> 'a1 **)

  let parse_tree_rec f f0 _ _ = function
  | Terminal_pt tok -> f tok
  | Non_terminal_pt (prod0, word, p0) -> f0 prod0 word p0

  (** val parse_tree_list_rect :
      'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol
      -> token list -> parse_tree -> 'a1) -> symbol list -> token list ->
      parse_tree_list -> 'a1 **)

  let rec parse_tree_list_rect f f0 _ _ = function
  | Nil_ptl -> f
  | Cons_ptl (head_symbolsq, wordq, p0, head_symbolt, wordt, p1) ->
    f0 head_symbolsq wordq p0
      (parse_tree_list_rect f f0 head_symbolsq wordq p0) head_symbolt wordt p1

  (** val parse_tree_list_rec :
      'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol
      -> token list -> parse_tree -> 'a1) -> symbol list -> token list ->
      parse_tree_list -> 'a1 **)

  let rec parse_tree_list_rec f f0 _ _ = function
  | Nil_ptl -> f
  | Cons_ptl (head_symbolsq, wordq, p0, head_symbolt, wordt, p1) ->
    f0 head_symbolsq wordq p0
      (parse_tree_list_rec f f0 head_symbolsq wordq p0) head_symbolt wordt p1

  (** val pt_sem :
      symbol -> token list -> parse_tree -> symbol_semantic_type **)

  let rec pt_sem _ _ = function
  | Terminal_pt tok -> token_sem tok
  | Non_terminal_pt (prod0, word0, ptl) ->
    Obj.magic ptl_sem (prod_rhs_rev prod0) word0 ptl (prod_action prod0)

  (** val ptl_sem :
      symbol list -> token list -> parse_tree_list -> 'a1 arrows_right -> 'a1 **)

  and ptl_sem _ _ tree0 act =
    match tree0 with
    | Nil_ptl -> Obj.magic act
    | Cons_ptl (head_symbolsq, wordq, q0, head_symbolt, wordt, t0) ->
      ptl_sem head_symbolsq wordq q0
        (Obj.magic act (pt_sem head_symbolt wordt t0))

  (** val pt_size :
      symbol -> token list -> parse_tree -> Big_int_Z.big_int **)

  let rec pt_size _ _ = function
  | Terminal_pt _ -> Big_int_Z.succ_big_int Big_int_Z.zero_big_int
  | Non_terminal_pt (prod0, word0, l) ->
    Big_int_Z.succ_big_int (ptl_size (prod_rhs_rev prod0) word0 l)

  (** val ptl_size :
      symbol list -> token list -> parse_tree_list -> Big_int_Z.big_int **)

  and ptl_size _ _ = function
  | Nil_ptl -> Big_int_Z.zero_big_int
  | Cons_ptl (head_symbolsq, wordq, q0, head_symbolt, wordt, t0) ->
    add (pt_size head_symbolt wordt t0) (ptl_size head_symbolsq wordq q0)
 end
module Coq__3 = Gram

module Aut =
 struct
  module Gram = Gram

  type noninitstate' =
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
  | Nis'1

  type noninitstate = noninitstate'

  (** val last_symb_of_non_init_state : noninitstate -> Coq__3.symbol **)

  let last_symb_of_non_init_state = function
  | Nis'28 -> Coq__3.T Coq__3.EOF't
  | Nis'27 -> Coq__3.NT Coq__3.Coq_lines'nt
  | Nis'26 -> Coq__3.NT Coq__3.Coq_lines'nt
  | Nis'25 -> Coq__3.NT Coq__3.Coq_lines'nt
  | Nis'24 -> Coq__3.T Coq__3.EOL't
  | Nis'23 -> Coq__3.NT Coq__3.Coq_statement'nt
  | Nis'22 -> Coq__3.T Coq__3.EOL't
  | Nis'21 -> Coq__3.NT Coq__3.Coq_arguments'nt
  | Nis'20 -> Coq__3.T Coq__3.COMMA't
  | Nis'19 -> Coq__3.NT Coq__3.Coq_argument'nt
  | Nis'18 -> Coq__3.NT Coq__3.Coq_arguments'nt
  | Nis'17 -> Coq__3.NT Coq__3.Coq_operands'nt
  | Nis'16 -> Coq__3.T Coq__3.COLON't
  | Nis'15 -> Coq__3.T Coq__3.INTEGER't
  | Nis'14 -> Coq__3.T Coq__3.HASH't
  | Nis'13 -> Coq__3.T Coq__3.INTEGER't
  | Nis'12 -> Coq__3.T Coq__3.RBRACKET't
  | Nis'11 -> Coq__3.T Coq__3.INTEGER't
  | Nis'10 -> Coq__3.T Coq__3.HASH't
  | Nis'9 -> Coq__3.T Coq__3.COMMA't
  | Nis'8 -> Coq__3.T Coq__3.RBRACKET't
  | Nis'6 -> Coq__3.T Coq__3.LBRACKET't
  | Nis'5 -> Coq__3.T Coq__3.INTEGER't
  | Nis'4 -> Coq__3.T Coq__3.HASH't
  | _ -> Coq__3.T Coq__3.NAME't

  type initstate' =
  | Init'0

  type initstate = initstate'

  type state =
  | Init of initstate
  | Ninit of noninitstate

  type lookahead_action =
  | Shift_act of noninitstate
  | Reduce_act of Gram.production
  | Fail_act

  type action =
  | Default_reduce_act of Gram.production
  | Lookahead_act of (Gram.terminal -> lookahead_action)

  (** val start_nt : initstate -> Coq__3.nonterminal **)

  let start_nt _ =
    Coq__3.Coq_document'nt

  (** val action_table : state -> action **)

  let action_table = function
  | Init _ ->
    Lookahead_act (fun terminal0 ->
      match terminal0 with
      | Coq__3.EOF't -> Reduce_act Coq__3.Prod'lines'0
      | Coq__3.EOL't -> Shift_act Nis'22
      | Coq__3.NAME't -> Shift_act Nis'1
      | _ -> Fail_act)
  | Ninit n0 ->
    (match n0 with
     | Nis'28 -> Default_reduce_act Coq__3.Prod'document'0
     | Nis'27 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.EOF't -> Shift_act Nis'28
         | _ -> Fail_act)
     | Nis'26 -> Default_reduce_act Coq__3.Prod'lines'1
     | Nis'25 -> Default_reduce_act Coq__3.Prod'lines'2
     | Nis'23 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.EOL't -> Shift_act Nis'24
         | _ -> Fail_act)
     | Nis'21 -> Default_reduce_act Coq__3.Prod'arguments'1
     | Nis'20 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.HASH't -> Shift_act Nis'14
         | Coq__3.INTEGER't -> Shift_act Nis'13
         | Coq__3.LBRACKET't -> Shift_act Nis'6
         | Coq__3.NAME't -> Shift_act Nis'2
         | _ -> Fail_act)
     | Nis'19 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.COMMA't -> Shift_act Nis'20
         | Coq__3.EOL't -> Reduce_act Coq__3.Prod'arguments'0
         | _ -> Fail_act)
     | Nis'18 -> Default_reduce_act Coq__3.Prod'operands'1
     | Nis'17 -> Default_reduce_act Coq__3.Prod'statement'1
     | Nis'16 -> Default_reduce_act Coq__3.Prod'statement'0
     | Nis'15 -> Default_reduce_act Coq__3.Prod'argument'2
     | Nis'14 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.INTEGER't -> Shift_act Nis'15
         | _ -> Fail_act)
     | Nis'13 -> Default_reduce_act Coq__3.Prod'argument'1
     | Nis'12 -> Default_reduce_act Coq__3.Prod'argument'6
     | Nis'11 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.RBRACKET't -> Shift_act Nis'12
         | _ -> Fail_act)
     | Nis'10 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.INTEGER't -> Shift_act Nis'11
         | _ -> Fail_act)
     | Nis'9 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.HASH't -> Shift_act Nis'10
         | _ -> Fail_act)
     | Nis'8 -> Default_reduce_act Coq__3.Prod'argument'5
     | Nis'7 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.COMMA't -> Shift_act Nis'9
         | Coq__3.RBRACKET't -> Shift_act Nis'8
         | _ -> Fail_act)
     | Nis'6 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.NAME't -> Shift_act Nis'7
         | _ -> Fail_act)
     | Nis'5 -> Default_reduce_act Coq__3.Prod'argument'3
     | Nis'4 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.INTEGER't -> Shift_act Nis'5
         | _ -> Fail_act)
     | Nis'3 -> Default_reduce_act Coq__3.Prod'argument'4
     | Nis'2 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.COMMA't -> Reduce_act Coq__3.Prod'argument'0
         | Coq__3.EOL't -> Reduce_act Coq__3.Prod'argument'0
         | Coq__3.HASH't -> Shift_act Nis'4
         | Coq__3.NAME't -> Shift_act Nis'3
         | _ -> Fail_act)
     | Nis'1 ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.COLON't -> Shift_act Nis'16
         | Coq__3.EOL't -> Reduce_act Coq__3.Prod'operands'0
         | Coq__3.HASH't -> Shift_act Nis'14
         | Coq__3.INTEGER't -> Shift_act Nis'13
         | Coq__3.LBRACKET't -> Shift_act Nis'6
         | Coq__3.NAME't -> Shift_act Nis'2
         | _ -> Fail_act)
     | _ ->
       Lookahead_act (fun terminal0 ->
         match terminal0 with
         | Coq__3.EOF't -> Reduce_act Coq__3.Prod'lines'0
         | Coq__3.EOL't -> Shift_act Nis'22
         | Coq__3.NAME't -> Shift_act Nis'1
         | _ -> Fail_act))

  (** val goto_table : state -> Coq__3.nonterminal -> noninitstate option **)

  let goto_table state0 nt =
    match state0 with
    | Init _ ->
      (match nt with
       | Coq__3.Coq_lines'nt -> Some Nis'27
       | Coq__3.Coq_statement'nt -> Some Nis'23
       | _ -> None)
    | Ninit n0 ->
      (match n0 with
       | Nis'24 ->
         (match nt with
          | Coq__3.Coq_lines'nt -> Some Nis'25
          | Coq__3.Coq_statement'nt -> Some Nis'23
          | _ -> None)
       | Nis'22 ->
         (match nt with
          | Coq__3.Coq_lines'nt -> Some Nis'26
          | Coq__3.Coq_statement'nt -> Some Nis'23
          | _ -> None)
       | Nis'20 ->
         (match nt with
          | Coq__3.Coq_argument'nt -> Some Nis'19
          | Coq__3.Coq_arguments'nt -> Some Nis'21
          | _ -> None)
       | Nis'1 ->
         (match nt with
          | Coq__3.Coq_argument'nt -> Some Nis'19
          | Coq__3.Coq_arguments'nt -> Some Nis'18
          | Coq__3.Coq_operands'nt -> Some Nis'17
          | _ -> None)
       | _ -> None)
 end

module MenhirLibParser =
 struct
  module Inter =
   struct
    type coq_Decidable = bool

    (** val comparable_decidable_eq :
        'a1 comparable -> 'a1 -> 'a1 -> coq_Decidable **)

    let comparable_decidable_eq c x y =
      let c0 = c x y in (match c0 with
                         | Eq -> true
                         | _ -> false)

    (** val cast : 'a1 -> 'a1 -> (unit -> coq_Decidable) -> 'a2 -> 'a2 **)

    let cast _ _ _ a =
      a

    type buffer = __buffer Lazy.t
    and __buffer =
    | Buf_cons of Aut.Gram.token * buffer

    (** val buf_head : buffer -> Aut.Gram.token **)

    let buf_head b =
      let Buf_cons (buf_head0, _) = Lazy.force b in buf_head0

    (** val buf_tail : buffer -> buffer **)

    let buf_tail b =
      let Buf_cons (_, buf_tail0) = Lazy.force b in buf_tail0

    (** val app_buf : Aut.Gram.token list -> buffer -> buffer **)

    let rec app_buf l buf =
      match l with
      | [] -> buf
      | t0 :: q0 -> lazy (Buf_cons (t0, (app_buf q0 buf)))

    type noninitstate_type = Aut.Gram.symbol_semantic_type

    type stack = (Aut.noninitstate, noninitstate_type) sigT list

    (** val state_of_stack : Aut.initstate -> stack -> Aut.state **)

    let state_of_stack init = function
    | [] -> Aut.Init init
    | s0 :: _ -> let ExistT (s, _) = s0 in Aut.Ninit s

    (** val pop :
        Aut.Gram.symbol list -> stack -> 'a1 arrows_right -> stack * 'a1 **)

    let rec pop symbols_to_pop stk action0 =
      match symbols_to_pop with
      | [] -> (stk, (Obj.magic action0))
      | t0 :: q0 ->
        (match stk with
         | [] -> assert false (* absurd case *)
         | s :: stack_rec ->
           let ExistT (state_cur, sem) = s in
           let sem_conv =
             cast (Aut.last_symb_of_non_init_state state_cur) t0 (fun _ ->
               comparable_decidable_eq
                 Aut.Gram.coq_SymbolAlph.alphabetComparable
                 (Aut.last_symb_of_non_init_state state_cur) t0)
               sem
           in
           pop q0 stack_rec (Obj.magic action0 sem_conv))

    type step_result =
    | Fail_sr_full of Aut.state * Aut.Gram.token
    | Accept_sr of Aut.Gram.symbol_semantic_type * buffer
    | Progress_sr of stack * buffer

    (** val reduce_step :
        Aut.initstate -> stack -> Aut.Gram.production -> buffer -> step_result **)

    let reduce_step init stk prod0 buffer0 =
      let (stk', sem) =
        pop (Aut.Gram.prod_rhs_rev prod0) stk (Aut.Gram.prod_action prod0)
      in
      (match Aut.goto_table (state_of_stack init stk')
               (Aut.Gram.prod_lhs prod0) with
       | Some s -> Progress_sr (((ExistT (s, sem)) :: stk'), buffer0)
       | None ->
         let sem0 =
           cast (Aut.Gram.NT (Aut.Gram.prod_lhs prod0)) (Aut.Gram.NT
             (Aut.start_nt init)) (fun _ ->
             comparable_decidable_eq
               Aut.Gram.coq_SymbolAlph.alphabetComparable (Aut.Gram.NT
               (Aut.Gram.prod_lhs prod0)) (Aut.Gram.NT (Aut.start_nt init)))
             sem
         in
         Accept_sr (sem0, buffer0))

    (** val step : Aut.initstate -> stack -> buffer -> step_result **)

    let step init stk buffer0 =
      match Aut.action_table (state_of_stack init stk) with
      | Aut.Default_reduce_act prod0 -> reduce_step init stk prod0 buffer0
      | Aut.Lookahead_act awt ->
        (match awt (Aut.Gram.token_term (buf_head buffer0)) with
         | Aut.Shift_act state_new ->
           let sem_conv = Aut.Gram.token_sem (buf_head buffer0) in
           Progress_sr (((ExistT (state_new, sem_conv)) :: stk),
           (buf_tail buffer0))
         | Aut.Reduce_act prod0 -> reduce_step init stk prod0 buffer0
         | Aut.Fail_act ->
           Fail_sr_full ((state_of_stack init stk), (buf_head buffer0)))

    (** val parse_fix :
        Aut.initstate -> stack -> buffer -> Big_int_Z.big_int -> step_result **)

    let rec parse_fix init stk buffer0 log_n_steps =
      (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
        (fun _ -> step init stk buffer0)
        (fun log_n_steps0 ->
        match parse_fix init stk buffer0 log_n_steps0 with
        | Progress_sr (stk0, buffer1) ->
          parse_fix init stk0 buffer1 log_n_steps0
        | x -> x)
        log_n_steps

    type 'a parse_result =
    | Fail_pr_full of Aut.state * Aut.Gram.token
    | Timeout_pr
    | Parsed_pr of 'a * buffer

    (** val parse :
        Aut.initstate -> buffer -> Big_int_Z.big_int ->
        Aut.Gram.symbol_semantic_type parse_result **)

    let parse init buffer0 log_n_steps =
      match parse_fix init [] buffer0 log_n_steps with
      | Fail_sr_full (st, tok) -> Fail_pr_full (st, tok)
      | Accept_sr (sem, buffer') -> Parsed_pr (sem, buffer')
      | Progress_sr (_, _) -> Timeout_pr
   end

  (** val parse :
      Aut.initstate -> Big_int_Z.big_int -> Inter.buffer ->
      Aut.Gram.symbol_semantic_type Inter.parse_result **)

  let parse init log_n_steps buffer0 =
    Inter.parse init buffer0 log_n_steps
 end

(** val document :
    Big_int_Z.big_int -> MenhirLibParser.Inter.buffer -> asm_statement list
    MenhirLibParser.Inter.parse_result **)

let document =
  Obj.magic MenhirLibParser.parse Aut.Init'0

(** val assembly_token : assembly_lexeme -> token **)

let assembly_token = function
| AsmLexName name -> NAME name
| AsmLexInteger value -> INTEGER value
| AsmLexHash -> HASH ()
| AsmLexComma -> COMMA ()
| AsmLexColon -> COLON ()
| AsmLexEol -> EOL ()
| AsmLexLeftBracket -> LBRACKET ()
| AsmLexRightBracket -> RBRACKET ()

(** val assembly_source_tokens : assembly_lexeme list -> token list **)

let assembly_source_tokens lexemes =
  app (map assembly_token lexemes) ((EOL ()) :: ((EOF ()) :: []))

(** val assembly_end_buffer : MenhirLibParser.Inter.buffer **)

let rec assembly_end_buffer =
  lazy (MenhirLibParser.Inter.Buf_cons ((STOP ()), assembly_end_buffer))

(** val assembly_buffer_at_end : MenhirLibParser.Inter.buffer -> bool **)

let assembly_buffer_at_end input =
  let MenhirLibParser.Inter.Buf_cons (buf_head0, _) = Lazy.force input in
  (match buf_head0 with
   | STOP _ -> true
   | _ -> false)

(** val assembly_parse_lexemes :
    Big_int_Z.big_int -> assembly_lexeme list -> asm_statement list
    numeric_input_result **)

let assembly_parse_lexemes fuel lexemes =
  match document fuel
          (MenhirLibParser.Inter.app_buf (assembly_source_tokens lexemes)
            assembly_end_buffer) with
  | MenhirLibParser.Inter.Fail_pr_full (_, _) -> NumericInputInvalid
  | MenhirLibParser.Inter.Timeout_pr -> NumericInputUnsupported
  | MenhirLibParser.Inter.Parsed_pr (statements, rest) ->
    if assembly_buffer_at_end rest
    then NumericInputDecoded statements
    else NumericInputInvalid

(** val assembly_default_parser_fuel : char list -> Big_int_Z.big_int **)

let assembly_default_parser_fuel source =
  Big_int_Z.succ_big_int
    (Nat.log2
      (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        (Big_int_Z.succ_big_int (length1 source))))

(** val assembly_parse_source_with_fuel :
    Big_int_Z.big_int -> char list -> asm_statement list numeric_input_result **)

let assembly_parse_source_with_fuel fuel source =
  match assembly_lex source with
  | NumericInputDecoded lexemes -> assembly_parse_lexemes fuel lexemes
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported -> NumericInputUnsupported

(** val assembly_parse_source :
    char list -> asm_statement list numeric_input_result **)

let assembly_parse_source source =
  assembly_parse_source_with_fuel (assembly_default_parser_fuel source) source

type loop_instruction =
| LoopAdd of register_name * register_name * Big_int_Z.big_int
| LoopSub of register_name * register_name * Big_int_Z.big_int
| LoopCompareZero of register_name
| LoopBranchNE of Big_int_Z.big_int
| LoopCompareImmediate of register_name * Big_int_Z.big_int
| LoopBranchEQ of Big_int_Z.big_int

(** val loop_compare_instruction :
    register_name -> Big_int_Z.big_int -> loop_instruction **)

let loop_compare_instruction r k =
  if Coq_Z.eqb k Big_int_Z.zero_big_int
  then LoopCompareZero r
  else LoopCompareImmediate (r, k)

type loop_state = { loop_pc : Big_int_Z.big_int;
                    loop_registers : Big_int_Z.big_int register_file;
                    loop_zero : bool }

(** val loop_regular : register_name -> bool **)

let loop_regular r =
  Nat.ltb (register_key r) (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))))))))

(** val loop_source_symbols :
    Big_int_Z.big_int -> asm_statement list ->
    (char list * Big_int_Z.big_int) list option **)

let rec loop_source_symbols pc = function
| [] -> Some []
| a :: rest ->
  (match a with
   | AsmLabel name ->
     (match loop_source_symbols pc rest with
      | Some symbols ->
        (match assembly_lookup name symbols with
         | Some _ -> None
         | None -> Some ((name, pc) :: symbols))
      | None -> None)
   | AsmCommand (_, _) ->
     loop_source_symbols
       (Coq_Z.add pc (Big_int_Z.mult_int_big_int 2
         (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
       rest)

(** val loop_source_arithmetic :
    (register_name -> register_name -> Big_int_Z.big_int -> loop_instruction)
    -> asm_operand list -> loop_instruction option **)

let loop_source_arithmetic constructor = function
| [] -> None
| rd :: l ->
  (match l with
   | [] -> None
   | rn :: l0 ->
     (match l0 with
      | [] -> None
      | y :: l1 ->
        (match y with
         | AsmImmediate k ->
           (match l1 with
            | [] ->
              (match assembly_register rd with
               | Some d ->
                 (match assembly_register rn with
                  | Some n0 ->
                    if (&&) ((&&) (loop_regular d) (loop_regular n0))
                         (assembly_word_literalb k)
                    then Some (constructor d n0 k)
                    else None
                  | None -> None)
               | None -> None)
            | _ :: _ -> None)
         | _ -> None)))

(** val loop_source_compare : asm_operand list -> loop_instruction option **)

let loop_source_compare = function
| [] -> None
| rn :: l ->
  (match l with
   | [] -> None
   | y :: l0 ->
     (match y with
      | AsmImmediate k ->
        (match l0 with
         | [] ->
           (match assembly_register rn with
            | Some n0 ->
              if (&&) (loop_regular n0) (assembly_word_literalb k)
              then Some (loop_compare_instruction n0 k)
              else None
            | None -> None)
         | _ :: _ -> None)
      | _ -> None))

(** val loop_source_branch :
    (Big_int_Z.big_int -> loop_instruction) ->
    (char list * Big_int_Z.big_int) list -> asm_operand list ->
    loop_instruction option **)

let loop_source_branch constructor symbols = function
| [] -> None
| y :: l ->
  (match y with
   | AsmName target ->
     (match l with
      | [] -> option_map constructor (assembly_lookup target symbols)
      | _ :: _ -> None)
   | _ -> None)

(** val loop_source_instruction :
    (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
    loop_instruction option **)

let loop_source_instruction symbols mnemonic operands =
  if eqb2 mnemonic ('a'::('d'::('d'::[])))
  then loop_source_arithmetic (fun x x0 x1 -> LoopAdd (x, x0, x1)) operands
  else if eqb2 mnemonic ('s'::('u'::('b'::[])))
       then loop_source_arithmetic (fun x x0 x1 -> LoopSub (x, x0, x1))
              operands
       else if eqb2 mnemonic ('c'::('m'::('p'::[])))
            then loop_source_compare operands
            else if eqb2 mnemonic ('b'::('n'::('e'::[])))
                 then loop_source_branch (fun x -> LoopBranchNE x) symbols
                        operands
                 else if eqb2 mnemonic ('b'::('e'::('q'::[])))
                      then loop_source_branch (fun x -> LoopBranchEQ x)
                             symbols operands
                      else None

type order_condition =
| SignedLT
| SignedLE
| SignedGE
| SignedGT
| UnsignedLO
| UnsignedLS
| UnsignedHS
| UnsignedHI
| Always

(** val order_condition_test :
    order_condition -> bool -> bool -> bool -> bool **)

let order_condition_test condition zero0 signed_less unsigned_less =
  match condition with
  | SignedLT -> signed_less
  | SignedLE -> (||) signed_less zero0
  | SignedGE -> negb signed_less
  | SignedGT -> (&&) (negb signed_less) (negb zero0)
  | UnsignedLO -> unsigned_less
  | UnsignedLS -> (||) unsigned_less zero0
  | UnsignedHS -> negb unsigned_less
  | UnsignedHI -> (&&) (negb unsigned_less) (negb zero0)
  | Always -> true

type order_instruction =
| OrderBase of loop_instruction
| OrderBranch of order_condition * Big_int_Z.big_int

type order_state = { order_core : loop_state; order_signed_less : bool;
                     order_unsigned_less : bool }

type order_program = Big_int_Z.big_int -> order_instruction option

(** val order_pc : order_state -> Big_int_Z.big_int **)

let order_pc s =
  s.order_core.loop_pc

(** val order_comparison :
    loop_instruction -> (register_name * Big_int_Z.big_int) option **)

let order_comparison = function
| LoopCompareZero r -> Some (r, Big_int_Z.zero_big_int)
| LoopCompareImmediate (r, k) -> Some (r, (word_wrap k))
| _ -> None

module PositiveMap =
 struct
  type 'a tree =
  | Leaf
  | Node of 'a tree * 'a option * 'a tree

  type 'a t = 'a tree

  (** val empty : 'a1 t **)

  let empty =
    Leaf
 end

(** val integer_key : Big_int_Z.big_int -> Big_int_Z.big_int **)

let integer_key key =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> Big_int_Z.unit_big_int)
    (fun p -> Big_int_Z.mult_int_big_int 2 p)
    (fun p ->
    (fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x)) p)
    key

(** val positive_lookup_work :
    Big_int_Z.big_int -> 'a1 PositiveMap.t -> 'a1 option * Big_int_Z.big_int **)

let rec positive_lookup_work key = function
| PositiveMap.Leaf -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| PositiveMap.Node (ltree, value, rtree) ->
  ((fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
     (fun rest ->
     let (result, work) = positive_lookup_work rest rtree in
     (result, (Big_int_Z.succ_big_int work)))
     (fun rest ->
     let (result, work) = positive_lookup_work rest ltree in
     (result, (Big_int_Z.succ_big_int work)))
     (fun _ -> (value, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
     key)

(** val integer_lookup_work :
    'a1 PositiveMap.t -> Big_int_Z.big_int -> 'a1 option * Big_int_Z.big_int **)

let integer_lookup_work table key =
  positive_lookup_work (integer_key key) table

(** val integer_lookup :
    'a1 PositiveMap.t -> Big_int_Z.big_int -> 'a1 option **)

let integer_lookup table key =
  fst (integer_lookup_work table key)

(** val positive_add_work :
    Big_int_Z.big_int -> 'a1 -> 'a1 PositiveMap.t -> 'a1
    PositiveMap.t * Big_int_Z.big_int **)

let rec positive_add_work key value table =
  (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
    (fun rest ->
    match table with
    | PositiveMap.Leaf ->
      let (next, work) = positive_add_work rest value PositiveMap.Leaf in
      ((PositiveMap.Node (PositiveMap.Leaf, None, next)),
      (Big_int_Z.succ_big_int work))
    | PositiveMap.Node (ltree, current, rtree) ->
      let (next, work) = positive_add_work rest value rtree in
      ((PositiveMap.Node (ltree, current, next)), (Big_int_Z.succ_big_int
      work)))
    (fun rest ->
    match table with
    | PositiveMap.Leaf ->
      let (next, work) = positive_add_work rest value PositiveMap.Leaf in
      ((PositiveMap.Node (next, None, PositiveMap.Leaf)),
      (Big_int_Z.succ_big_int work))
    | PositiveMap.Node (ltree, current, rtree) ->
      let (next, work) = positive_add_work rest value ltree in
      ((PositiveMap.Node (next, current, rtree)), (Big_int_Z.succ_big_int
      work)))
    (fun _ ->
    match table with
    | PositiveMap.Leaf ->
      ((PositiveMap.Node (PositiveMap.Leaf, (Some value), PositiveMap.Leaf)),
        (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
    | PositiveMap.Node (ltree, _, rtree) ->
      ((PositiveMap.Node (ltree, (Some value), rtree)),
        (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
    key

(** val integer_table_with_work :
    (Big_int_Z.big_int * 'a1) list -> 'a1 PositiveMap.t * Big_int_Z.big_int **)

let rec integer_table_with_work = function
| [] -> (PositiveMap.empty, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| p :: rest ->
  let (key, value) = p in
  let (table, tail_work) = integer_table_with_work rest in
  let (next, add_work) = positive_add_work (integer_key key) value table in
  (next, (Big_int_Z.succ_big_int (add add_work tail_work)))

(** val integer_table :
    (Big_int_Z.big_int * 'a1) list -> 'a1 PositiveMap.t **)

let integer_table bindings =
  fst (integer_table_with_work bindings)

(** val order_code_image :
    (Big_int_Z.big_int * order_instruction) list -> order_program **)

let order_code_image code =
  let table = integer_table code in (fun pc -> integer_lookup table pc)

(** val order_condition_name : order_condition -> char list **)

let order_condition_name = function
| SignedLT -> 'b'::('l'::('t'::[]))
| SignedLE -> 'b'::('l'::('e'::[]))
| SignedGE -> 'b'::('g'::('e'::[]))
| SignedGT -> 'b'::('g'::('t'::[]))
| UnsignedLO -> 'b'::('l'::('o'::[]))
| UnsignedLS -> 'b'::('l'::('s'::[]))
| UnsignedHS -> 'b'::('h'::('s'::[]))
| UnsignedHI -> 'b'::('h'::('i'::[]))
| Always -> 'b'::[]

(** val order_source_condition : char list -> order_condition option **)

let order_source_condition name =
  find (fun c -> eqb2 name (order_condition_name c))
    (SignedLT :: (SignedLE :: (SignedGE :: (SignedGT :: (UnsignedLO :: (UnsignedLS :: (UnsignedHS :: (UnsignedHI :: (Always :: [])))))))))

(** val order_source_instruction :
    (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
    order_instruction option **)

let order_source_instruction symbols mnemonic operands =
  match loop_source_instruction symbols mnemonic operands with
  | Some ins -> Some (OrderBase ins)
  | None ->
    (match order_source_condition mnemonic with
     | Some condition ->
       (match operands with
        | [] -> None
        | a :: l ->
          (match a with
           | AsmName target ->
             (match l with
              | [] ->
                option_map (fun x -> OrderBranch (condition, x))
                  (assembly_lookup target symbols)
              | _ :: _ -> None)
           | _ -> None))
     | None -> None)

(** val order_source_code :
    (char list * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    asm_statement list -> (Big_int_Z.big_int * order_instruction) list option **)

let rec order_source_code symbols pc = function
| [] -> Some []
| y :: rest ->
  (match y with
   | AsmLabel _ -> order_source_code symbols pc rest
   | AsmCommand (mnemonic, operands) ->
     (match order_source_instruction symbols mnemonic operands with
      | Some ins ->
        (match order_source_code symbols
                 (Coq_Z.add pc (Big_int_Z.mult_int_big_int 2
                   (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                 rest with
         | Some code -> Some ((pc, ins) :: code)
         | None -> None)
      | None -> None))

type word_cell =
| UninitializedWord
| InitializedWord of signed_interval

(** val full_word_cell : word_cell **)

let full_word_cell =
  InitializedWord { interval_lower = word_minimum; interval_upper =
    word_maximum }

(** val cell_join : word_cell -> word_cell -> word_cell **)

let cell_join left right =
  match left with
  | UninitializedWord ->
    (match right with
     | UninitializedWord -> UninitializedWord
     | InitializedWord _ -> full_word_cell)
  | InitializedWord a ->
    (match right with
     | UninitializedWord -> full_word_cell
     | InitializedWord b -> InitializedWord (interval_join a b))

type abstract_word_memory = Big_int_Z.big_int -> word_cell

(** val checked_word_index :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int option **)

let checked_word_index lower upper byte_address =
  if (&&)
       ((&&)
         ((&&)
           ((&&)
             ((&&) (Coq_Z.leb Big_int_Z.zero_big_int byte_address)
               (Coq_Z.ltb byte_address word_modulus))
             (Coq_Z.eqb
               (Coq_Z.modulo byte_address (Big_int_Z.mult_int_big_int 2
                 (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
               Big_int_Z.zero_big_int))
           (Coq_Z.leb Big_int_Z.zero_big_int lower))
         (Coq_Z.leb lower
           (Coq_Z.div byte_address (Big_int_Z.mult_int_big_int 2
             (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))))
       (Coq_Z.leb
         (Coq_Z.div byte_address (Big_int_Z.mult_int_big_int 2
           (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
         upper)
  then Some
         (Coq_Z.to_nat
           (Coq_Z.div byte_address (Big_int_Z.mult_int_big_int 2
             (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))))
  else None

(** val cell_interval : word_cell -> signed_interval **)

let cell_interval = function
| UninitializedWord ->
  { interval_lower = word_minimum; interval_upper = word_maximum }
| InitializedWord bounds -> bounds

(** val cell_numeric_includedb : word_cell -> word_cell -> bool **)

let cell_numeric_includedb a b =
  (&&)
    (Coq_Z.leb (cell_interval b).interval_lower
      (cell_interval a).interval_lower)
    (Coq_Z.leb (cell_interval a).interval_upper
      (cell_interval b).interval_upper)

(** val load_word_candidates :
    abstract_word_memory -> Big_int_Z.big_int list -> word_cell option **)

let rec load_word_candidates memory = function
| [] -> None
| address :: rest ->
  (match load_word_candidates memory rest with
   | Some cell -> Some (cell_join (memory address) cell)
   | None -> Some (memory address))

type finite_word_memory = word_cell list

(** val finite_memory_meaning : finite_word_memory -> abstract_word_memory **)

let finite_memory_meaning cells address =
  nth address cells UninitializedWord

(** val finite_memory_includedb :
    finite_word_memory -> finite_word_memory -> bool **)

let rec finite_memory_includedb left right =
  match left with
  | [] -> (match right with
           | [] -> true
           | _ :: _ -> false)
  | a :: xs ->
    (match right with
     | [] -> false
     | b :: ys ->
       (&&) (cell_numeric_includedb a b) (finite_memory_includedb xs ys))

(** val finite_memory_write :
    finite_word_memory -> Big_int_Z.big_int -> word_cell ->
    finite_word_memory option **)

let rec finite_memory_write cells index cell =
  match cells with
  | [] -> None
  | old :: rest ->
    ((fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
       (fun _ -> Some (cell :: rest))
       (fun n0 ->
       option_map (fun x -> old :: x) (finite_memory_write rest n0 cell))
       index)

(** val finite_memory_weak_write :
    finite_word_memory -> Big_int_Z.big_int -> word_cell ->
    finite_word_memory option **)

let finite_memory_weak_write cells index cell =
  finite_memory_write cells index
    (cell_join (finite_memory_meaning cells index) cell)

(** val finite_memory_weak_writes :
    finite_word_memory -> Big_int_Z.big_int list -> word_cell ->
    finite_word_memory option **)

let rec finite_memory_weak_writes cells addresses cell =
  match addresses with
  | [] -> Some cells
  | address :: rest ->
    (match finite_memory_weak_write cells address cell with
     | Some next -> finite_memory_weak_writes next rest cell
     | None -> None)

(** val finite_memory_store :
    finite_word_memory -> Big_int_Z.big_int list -> word_cell ->
    finite_word_memory option **)

let finite_memory_store cells addresses cell =
  match addresses with
  | [] -> None
  | address :: l ->
    (match l with
     | [] -> finite_memory_write cells address cell
     | _ :: _ -> finite_memory_weak_writes cells addresses cell)

(** val finite_memory_load :
    word_cell list -> Big_int_Z.big_int list -> word_cell option **)

let finite_memory_load cells addresses =
  if forallb (fun address -> Nat.ltb address (length cells)) addresses
  then load_word_candidates (finite_memory_meaning cells) addresses
  else None

(** val word_effective_address :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let word_effective_address base offset =
  word_unsigned (word_wrap (Coq_Z.add base offset))

(** val memory_interval_values : signed_interval -> Big_int_Z.big_int list **)

let memory_interval_values bounds =
  map (fun n0 -> Coq_Z.add bounds.interval_lower (Coq_Z.of_nat n0))
    (seq Big_int_Z.zero_big_int
      (Coq_Z.to_nat
        (Coq_Z.add (Coq_Z.sub bounds.interval_upper bounds.interval_lower)
          Big_int_Z.unit_big_int)))

(** val memory_check_indices :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int list -> Big_int_Z.big_int list option **)

let rec memory_check_indices lower upper offset = function
| [] -> Some []
| base :: rest ->
  (match checked_word_index lower upper (word_effective_address base offset) with
   | Some index ->
     (match memory_check_indices lower upper offset rest with
      | Some indices -> Some (index :: indices)
      | None -> None)
   | None -> None)

(** val word_memory_addresses :
    finite_word_memory -> Big_int_Z.big_int -> signed_interval ->
    Big_int_Z.big_int -> Big_int_Z.big_int list option **)

let word_memory_addresses cells budget bounds offset =
  if (&&) (Coq_Z.leb bounds.interval_lower bounds.interval_upper)
       (Coq_Z.leb
         (Coq_Z.add (Coq_Z.sub bounds.interval_upper bounds.interval_lower)
           Big_int_Z.unit_big_int)
         (Coq_Z.of_nat budget))
  then memory_check_indices Big_int_Z.zero_big_int
         (Coq_Z.sub (Coq_Z.of_nat (length cells)) Big_int_Z.unit_big_int)
         offset (memory_interval_values bounds)
  else None

type value_state = { value_pc : Big_int_Z.big_int;
                     value_registers : signed_interval register_file;
                     value_zero : bool }

(** val value_top : signed_interval **)

let value_top =
  { interval_lower = word_minimum; interval_upper = word_maximum }

(** val value_shift :
    signed_interval -> Big_int_Z.big_int -> signed_interval **)

let value_shift a k =
  match machine_range (Coq_Z.add a.interval_lower k)
          (Coq_Z.add a.interval_upper k) with
  | Some b -> b
  | None -> value_top

(** val value_clip :
    signed_interval -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    signed_interval option **)

let value_clip a lo hi =
  let l = Coq_Z.max a.interval_lower lo in
  let h = Coq_Z.min a.interval_upper hi in
  if Coq_Z.leb l h
  then Some { interval_lower = l; interval_upper = h }
  else None

(** val value_compare_case :
    value_state -> register_name -> bool -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> value_state list **)

let value_compare_case a r z0 lo hi =
  match value_clip (register_read a.value_registers r) lo hi with
  | Some b ->
    { value_pc =
      (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
        (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
      value_registers = (register_write a.value_registers r b); value_zero =
      z0 } :: []
  | None -> []

(** val value_successors :
    (Big_int_Z.big_int -> loop_instruction option) -> value_state ->
    value_state list option **)

let value_successors program a =
  match program a.value_pc with
  | Some y ->
    (match y with
     | LoopAdd (rd, rn, k) ->
       if (&&) (loop_regular rd) (loop_regular rn)
       then Some ({ value_pc =
              (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
              value_registers =
              (register_write a.value_registers rd
                (value_shift (register_read a.value_registers rn) k));
              value_zero = a.value_zero } :: [])
       else None
     | LoopSub (rd, rn, k) ->
       if (&&) (loop_regular rd) (loop_regular rn)
       then Some ({ value_pc =
              (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
              value_registers =
              (register_write a.value_registers rd
                (value_shift (register_read a.value_registers rn)
                  (Coq_Z.opp k)));
              value_zero = a.value_zero } :: [])
       else None
     | LoopCompareZero rn ->
       if loop_regular rn
       then Some
              (app
                (value_compare_case a rn true Big_int_Z.zero_big_int
                  Big_int_Z.zero_big_int)
                (app
                  (value_compare_case a rn false word_minimum
                    (Big_int_Z.minus_big_int Big_int_Z.unit_big_int))
                  (value_compare_case a rn false Big_int_Z.unit_big_int
                    word_maximum)))
       else None
     | LoopBranchNE target ->
       Some ({ value_pc =
         (if a.value_zero
          then Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
                 (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
          else target);
         value_registers = a.value_registers; value_zero =
         a.value_zero } :: [])
     | LoopCompareImmediate (rn, k) ->
       if loop_regular rn
       then let v = word_wrap k in
            Some
            (app (value_compare_case a rn true v v)
              (app
                (value_compare_case a rn false word_minimum
                  (Coq_Z.sub v Big_int_Z.unit_big_int))
                (value_compare_case a rn false
                  (Coq_Z.add v Big_int_Z.unit_big_int) word_maximum)))
       else None
     | LoopBranchEQ target ->
       Some ({ value_pc =
         (if a.value_zero
          then target
          else Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
                 (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
         value_registers = a.value_registers; value_zero =
         a.value_zero } :: []))
  | None -> None

(** val backward_register :
    value_state -> register_name -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    value_state option **)

let backward_register a r lo hi =
  match value_clip (register_read a.value_registers r) lo hi with
  | Some b ->
    Some { value_pc = a.value_pc; value_registers =
      (register_write a.value_registers r b); value_zero = a.value_zero }
  | None -> None

(** val backward_sign_partition :
    value_state -> register_name -> value_state list **)

let backward_sign_partition a r =
  app
    (match backward_register a r word_minimum (Big_int_Z.minus_big_int
             Big_int_Z.unit_big_int) with
     | Some b -> b :: []
     | None -> [])
    (match backward_register a r Big_int_Z.zero_big_int word_maximum with
     | Some b -> b :: []
     | None -> [])

type backward_condition =
| BackwardLT
| BackwardEQ
| BackwardGT

(** val backward_condition_segment :
    value_state -> register_name -> backward_condition -> Big_int_Z.big_int
    -> value_state option **)

let backward_condition_segment a r condition k =
  match condition with
  | BackwardLT ->
    backward_register a r word_minimum (Coq_Z.sub k Big_int_Z.unit_big_int)
  | BackwardEQ -> backward_register a r k k
  | BackwardGT ->
    backward_register a r (Coq_Z.add k Big_int_Z.unit_big_int) word_maximum

(** val backward_comparison_case :
    value_state -> register_name -> backward_condition -> Big_int_Z.big_int
    -> bool -> value_state list **)

let backward_comparison_case a r condition k z0 =
  match backward_condition_segment a r condition k with
  | Some b ->
    { value_pc =
      (Coq_Z.add b.value_pc (Big_int_Z.mult_int_big_int 2
        (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
      value_registers = b.value_registers; value_zero = z0 } :: []
  | None -> []

(** val backward_compare_immediate :
    value_state -> register_name -> Big_int_Z.big_int -> value_state list
    option **)

let backward_compare_immediate a r k =
  if loop_regular r
  then Some
         (app (backward_comparison_case a r BackwardEQ k true)
           (app (backward_comparison_case a r BackwardLT k false)
             (backward_comparison_case a r BackwardGT k false)))
  else None

(** val backward_instruction_successors :
    loop_instruction -> value_state -> value_state list option **)

let backward_instruction_successors ins a =
  match ins with
  | LoopCompareZero r -> backward_compare_immediate a r Big_int_Z.zero_big_int
  | LoopCompareImmediate (r, k) ->
    backward_compare_immediate a r (word_wrap k)
  | _ -> value_successors (fun _ -> Some ins) a

(** val order_flag_choices : bool option -> bool list **)

let order_flag_choices = function
| Some b -> b :: []
| None -> false :: (true :: [])

(** val order_classify :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int -> bool option **)

let order_classify lo hi k =
  if Coq_Z.ltb hi k
  then Some true
  else if Coq_Z.leb k lo then Some false else None

(** val order_unsigned_bounds :
    signed_interval -> Big_int_Z.big_int * Big_int_Z.big_int **)

let order_unsigned_bounds a =
  if Coq_Z.ltb a.interval_upper Big_int_Z.zero_big_int
  then ((Coq_Z.add a.interval_lower word_modulus),
         (Coq_Z.add a.interval_upper word_modulus))
  else if Coq_Z.leb Big_int_Z.zero_big_int a.interval_lower
       then (a.interval_lower, a.interval_upper)
       else (Big_int_Z.zero_big_int,
              (Coq_Z.sub word_modulus Big_int_Z.unit_big_int))

type order_value = { order_value_core : value_state;
                     order_value_signed : bool option;
                     order_value_unsigned : bool option }

(** val order_value_after :
    loop_instruction -> order_value -> value_state -> order_value **)

let order_value_after instruction previous next =
  match order_comparison instruction with
  | Some p ->
    let (r, k) = p in
    if loop_regular r
    then let a = register_read next.value_registers r in
         let (lo, hi) = order_unsigned_bounds a in
         { order_value_core = next; order_value_signed =
         (order_classify a.interval_lower a.interval_upper k);
         order_value_unsigned = (order_classify lo hi (word_unsigned k)) }
    else { order_value_core = next; order_value_signed = None;
           order_value_unsigned = None }
  | None ->
    { order_value_core = next; order_value_signed =
      previous.order_value_signed; order_value_unsigned =
      previous.order_value_unsigned }

(** val order_relocate : value_state -> Big_int_Z.big_int -> value_state **)

let order_relocate a p =
  { value_pc = p; value_registers = a.value_registers; value_zero =
    a.value_zero }

(** val order_branch_value :
    order_value -> order_condition -> Big_int_Z.big_int -> bool -> bool ->
    order_value **)

let order_branch_value a condition target sl ul =
  { order_value_core =
    (order_relocate a.order_value_core
      (if order_condition_test condition a.order_value_core.value_zero sl ul
       then target
       else Coq_Z.add a.order_value_core.value_pc
              (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
              Big_int_Z.unit_big_int))));
    order_value_signed = a.order_value_signed; order_value_unsigned =
    a.order_value_unsigned }

(** val order_compare_segments :
    loop_instruction -> value_state -> value_state list **)

let order_compare_segments instruction next =
  match order_comparison instruction with
  | Some p ->
    let (r, _) = p in
    if loop_regular r then backward_sign_partition next r else next :: []
  | None -> next :: []

(** val order_base_outputs :
    loop_instruction -> order_value -> value_state list -> order_value list **)

let order_base_outputs instruction a outputs =
  flat_map (fun next ->
    map (order_value_after instruction a)
      (order_compare_segments instruction next))
    outputs

(** val order_successors :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    order_value list option **)

let order_successors program a =
  match program a.order_value_core.value_pc with
  | Some y ->
    (match y with
     | OrderBase instruction ->
       option_map (order_base_outputs instruction a)
         (backward_instruction_successors instruction a.order_value_core)
     | OrderBranch (condition, target) ->
       Some
         (flat_map (fun sl ->
           map (order_branch_value a condition target sl)
             (order_flag_choices a.order_value_unsigned))
           (order_flag_choices a.order_value_signed)))
  | None -> None

type word_memory_effect =
| WordLoad of register_name
| WordStore of register_name

type word_memory_instruction = { word_memory_base : register_name;
                                 word_memory_offset : Big_int_Z.big_int;
                                 word_memory_effect_of : word_memory_effect }

(** val word_memory_operand : word_memory_instruction -> register_name **)

let word_memory_operand ins =
  match ins.word_memory_effect_of with
  | WordLoad r -> r
  | WordStore r -> r

(** val word_memory_instruction_admitted : word_memory_instruction -> bool **)

let word_memory_instruction_admitted ins =
  (&&) (loop_regular ins.word_memory_base)
    (loop_regular (word_memory_operand ins))

(** val memory_value_advance : order_value -> order_value **)

let memory_value_advance a =
  { order_value_core = { value_pc =
    (Coq_Z.add a.order_value_core.value_pc (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
    value_registers = a.order_value_core.value_registers; value_zero =
    a.order_value_core.value_zero }; order_value_signed =
    a.order_value_signed; order_value_unsigned = a.order_value_unsigned }

(** val memory_value_load :
    order_value -> register_name -> signed_interval -> order_value **)

let memory_value_load a r bounds =
  { order_value_core = { value_pc =
    (Coq_Z.add a.order_value_core.value_pc (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)));
    value_registers =
    (register_write a.order_value_core.value_registers r bounds);
    value_zero = a.order_value_core.value_zero }; order_value_signed =
    a.order_value_signed; order_value_unsigned = a.order_value_unsigned }

(** val word_memory_value_next :
    Big_int_Z.big_int -> word_memory_instruction -> order_value ->
    finite_word_memory -> (order_value * finite_word_memory) option **)

let word_memory_value_next budget ins a cells =
  if word_memory_instruction_admitted ins
  then (match word_memory_addresses cells budget
                (register_read a.order_value_core.value_registers
                  ins.word_memory_base)
                ins.word_memory_offset with
        | Some addresses ->
          (match ins.word_memory_effect_of with
           | WordLoad rd ->
             (match finite_memory_load cells addresses with
              | Some cell ->
                Some ((memory_value_load a rd (cell_interval cell)), cells)
              | None -> None)
           | WordStore rs ->
             (match finite_memory_store cells addresses (InitializedWord
                      (register_read a.order_value_core.value_registers rs)) with
              | Some next -> Some ((memory_value_advance a), next)
              | None -> None))
        | None -> None)
  else None

(** val value_same : value_state -> value_state -> bool **)

let value_same a b =
  (&&) (Coq_Z.eqb a.value_pc b.value_pc) (eqb0 a.value_zero b.value_zero)

(** val value_included : value_state -> value_state -> bool **)

let value_included a b =
  (&&) (value_same a b)
    (forallb (fun k ->
      (&&)
        (Coq_Z.leb (b.value_registers k).interval_lower
          (a.value_registers k).interval_lower)
        (Coq_Z.leb (a.value_registers k).interval_upper
          (b.value_registers k).interval_upper))
      (seq Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
        Big_int_Z.zero_big_int)))))))))))))))))

(** val order_flag_included : bool option -> bool option -> bool **)

let order_flag_included a b =
  match a with
  | Some x -> (match b with
               | Some y -> eqb0 x y
               | None -> true)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val order_included : order_value -> order_value -> bool **)

let order_included a b =
  (&&)
    ((&&) (value_included a.order_value_core b.order_value_core)
      (order_flag_included a.order_value_signed b.order_value_signed))
    (order_flag_included a.order_value_unsigned b.order_value_unsigned)

(** val order_covered : order_value list -> order_value -> bool **)

let order_covered rows a =
  existsb (order_included a) rows

(** val order_check_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value list -> order_value -> bool **)

let order_check_row program exit rows a =
  match program a.order_value_core.value_pc with
  | Some _ ->
    (match order_successors program a with
     | Some outputs -> forallb (order_covered rows) outputs
     | None -> false)
  | None -> Coq_Z.eqb a.order_value_core.value_pc exit

(** val order_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value -> order_value list -> bool **)

let order_check program exit initial rows =
  (&&) (order_covered rows initial)
    (forallb (order_check_row program exit rows) rows)

type memory_cfg_instruction =
| MemoryCfgOrder of order_instruction
| MemoryCfgAccess of word_memory_instruction

type memory_cfg_annotation = order_value * finite_word_memory

type memory_cfg_problem = { memory_cfg_image : (Big_int_Z.big_int ->
                                               memory_cfg_instruction option);
                            memory_cfg_exit : Big_int_Z.big_int;
                            memory_cfg_size : Big_int_Z.big_int;
                            memory_cfg_address_budget : Big_int_Z.big_int;
                            memory_cfg_entry : memory_cfg_annotation }

(** val memory_cfg_included :
    memory_cfg_annotation -> memory_cfg_annotation -> bool **)

let memory_cfg_included a b =
  (&&) (order_included (fst a) (fst b))
    (finite_memory_includedb (snd a) (snd b))

(** val memory_cfg_admitted :
    memory_cfg_problem -> memory_cfg_annotation -> bool **)

let memory_cfg_admitted p a =
  Nat.eqb (length (snd a)) p.memory_cfg_size

(** val memory_cfg_outputs :
    memory_cfg_problem -> memory_cfg_annotation -> memory_cfg_annotation list
    option **)

let memory_cfg_outputs p a =
  match p.memory_cfg_image (fst a).order_value_core.value_pc with
  | Some m ->
    (match m with
     | MemoryCfgOrder ins ->
       option_map (map (fun next -> (next, (snd a))))
         (order_successors (fun _ -> Some ins) (fst a))
     | MemoryCfgAccess ins ->
       option_map (fun next -> next :: [])
         (word_memory_value_next p.memory_cfg_address_budget ins (fst a)
           (snd a)))
  | None ->
    if Coq_Z.eqb (fst a).order_value_core.value_pc p.memory_cfg_exit
    then Some []
    else None

(** val memory_cfg_ops :
    memory_cfg_problem -> (unit, memory_cfg_annotation) invariant_interface **)

let memory_cfg_ops p =
  { initial_annotation = (fun _ -> p.memory_cfg_entry); annotation_admitted =
    (memory_cfg_admitted p); annotation_included = memory_cfg_included;
    derived_successors = (fun _ a ->
    option_map (map (fun x -> Some x)) (memory_cfg_outputs p a)) }

type collecting_task = { collecting_task_occurrence : instruction_occurrence;
                         collecting_task_sequential_pc : Big_int_Z.big_int;
                         collecting_task_phase : machine_round_phase;
                         collecting_task_operands : signed_interval
                                                    register_file;
                         collecting_task_results : signed_interval
                                                   machine_results;
                         collecting_task_cache : machine_round_cache }

type collecting_slot =
| CollectingReusable of machine_round_reuse
| CollectingActive of collecting_task

type collecting_slots = { collecting_slot0 : collecting_slot;
                          collecting_slot1 : collecting_slot;
                          collecting_slot2 : collecting_slot }

type collecting_core = { collecting_registers : signed_interval register_file;
                         collecting_fetch_pc : Big_int_Z.big_int;
                         collecting_core_slots : collecting_slots;
                         collecting_next_issue : Big_int_Z.big_int;
                         collecting_next_request : Big_int_Z.big_int;
                         collecting_cache : machine_round_cache }

(** val collecting_slot_list : collecting_slots -> collecting_slot list **)

let collecting_slot_list slots =
  slots.collecting_slot0 :: (slots.collecting_slot1 :: (slots.collecting_slot2 :: []))

(** val collecting_slot_shape : collecting_slot -> machine_round_slot **)

let collecting_slot_shape = function
| CollectingReusable reuse -> RoundReusable reuse
| CollectingActive task ->
  RoundActive { round_core_task_occurrence = task.collecting_task_occurrence;
    round_core_task_sequential_pc = task.collecting_task_sequential_pc;
    round_core_task_phase = task.collecting_task_phase;
    round_core_task_operands = (fun _ -> Big_int_Z.zero_big_int);
    round_core_task_results = []; round_core_task_cache = (fun _ -> None) }

(** val collecting_slots_shape : collecting_slots -> machine_round_slots **)

let collecting_slots_shape slots =
  { round_core_slot0 = (collecting_slot_shape slots.collecting_slot0);
    round_core_slot1 = (collecting_slot_shape slots.collecting_slot1);
    round_core_slot2 = (collecting_slot_shape slots.collecting_slot2) }

(** val collecting_reuse_index :
    collecting_slots -> Big_int_Z.big_int option **)

let collecting_reuse_index slots =
  machine_round_reuse_index (collecting_slots_shape slots)

(** val collecting_decode_index :
    collecting_slots -> Big_int_Z.big_int option **)

let collecting_decode_index slots =
  machine_round_decode_index (collecting_slots_shape slots)

(** val collecting_reservations :
    machine_round_model -> collecting_core -> Big_int_Z.big_int list **)

let collecting_reservations model core =
  flat_map (machine_round_slot_reservations model)
    (machine_round_slot_list
      (collecting_slots_shape core.collecting_core_slots))

(** val collecting_dependencies_clear :
    machine_round_model -> collecting_core -> machine_numeric_instruction ->
    bool **)

let collecting_dependencies_clear model core instruction =
  forallb (fun key ->
    negb (existsb (Nat.eqb key) (collecting_reservations model core)))
    (machine_dependency_keys instruction)

(** val collecting_capture :
    collecting_core -> instruction_occurrence -> signed_interval register_file **)

let collecting_capture core occurrence =
  match occurrence_pc (Some occurrence) with
  | PcOperand pc ->
    register_write core.collecting_registers R15 (machine_singleton pc)
  | PcUnknown _ -> core.collecting_registers

(** val collecting_task_phase_set :
    collecting_task -> machine_round_phase -> collecting_task **)

let collecting_task_phase_set task phase =
  { collecting_task_occurrence = task.collecting_task_occurrence;
    collecting_task_sequential_pc = task.collecting_task_sequential_pc;
    collecting_task_phase = phase; collecting_task_operands =
    task.collecting_task_operands; collecting_task_results =
    task.collecting_task_results; collecting_task_cache =
    task.collecting_task_cache }

(** val collecting_task_decoded :
    collecting_core -> collecting_task -> collecting_task **)

let collecting_task_decoded core task =
  { collecting_task_occurrence = task.collecting_task_occurrence;
    collecting_task_sequential_pc = task.collecting_task_sequential_pc;
    collecting_task_phase = RoundEX; collecting_task_operands =
    (collecting_capture core task.collecting_task_occurrence);
    collecting_task_results = []; collecting_task_cache =
    task.collecting_task_cache }

(** val collecting_task_executed :
    collecting_task -> signed_interval machine_results -> collecting_task **)

let collecting_task_executed task results =
  { collecting_task_occurrence = task.collecting_task_occurrence;
    collecting_task_sequential_pc = task.collecting_task_sequential_pc;
    collecting_task_phase = RoundMEM; collecting_task_operands =
    task.collecting_task_operands; collecting_task_results = results;
    collecting_task_cache = task.collecting_task_cache }

type collecting_retirement = { collecting_retired_registers : signed_interval
                                                              register_file;
                               collecting_retired_event : machine_round_observation }

type collecting_slot_output = { collecting_output_slot : collecting_slot;
                                collecting_output_retirement : collecting_retirement
                                                               option }

(** val collecting_advance_slot :
    machine_round_model -> collecting_core -> Big_int_Z.big_int option ->
    Big_int_Z.big_int -> collecting_slot -> collecting_slot_output
    machine_round_result **)

let collecting_advance_slot model core chosen index slot = match slot with
| CollectingReusable _ ->
  RoundCoreSuccess { collecting_output_slot = slot;
    collecting_output_retirement = None }
| CollectingActive task ->
  (match machine_round_instruction model task.collecting_task_occurrence with
   | Some instruction ->
     (match task.collecting_task_phase with
      | RoundMissFI ->
        RoundCoreSuccess { collecting_output_slot = (CollectingActive
          (collecting_task_phase_set task RoundDI));
          collecting_output_retirement = None }
      | RoundDI ->
        RoundCoreSuccess { collecting_output_slot =
          (if (&&) (machine_round_chosen chosen index)
                (collecting_dependencies_clear model core instruction)
           then CollectingActive (collecting_task_decoded core task)
           else slot);
          collecting_output_retirement = None }
      | RoundEX ->
        (match machine_eval_abstract (Some task.collecting_task_occurrence)
                 task.collecting_task_operands instruction with
         | Some results ->
           RoundCoreSuccess { collecting_output_slot = (CollectingActive
             (collecting_task_executed task results));
             collecting_output_retirement = None }
         | None -> RoundCoreUnknown RoundInvalidResults)
      | RoundMEM ->
        let committed =
          retirement_finish_abstract
            (machine_commit core.collecting_registers
              task.collecting_task_results)
            task.collecting_task_sequential_pc
        in
        RoundCoreSuccess { collecting_output_slot = (CollectingReusable
        RoundOldDone); collecting_output_retirement = (Some
        { collecting_retired_registers = committed.retirement_registers;
        collecting_retired_event = (RoundRetireObservation
        (task.collecting_task_occurrence, committed.retirement_next_pc,
        task.collecting_task_cache)) }) })
   | None -> RoundCoreUnknown RoundUnsupportedInstruction)

(** val collecting_cache_outcomes :
    ('a1, 'a2) age_cache -> 'a1 -> bool list **)

let collecting_cache_outcomes abstract address =
  if cache_hit abstract address then true :: [] else true :: (false :: [])

type collecting_finite_cache = (Big_int_Z.big_int * Big_int_Z.big_int) list

(** val collecting_finite_cache_lookup :
    collecting_finite_cache -> Big_int_Z.big_int -> Big_int_Z.big_int option **)

let rec collecting_finite_cache_lookup entries address =
  match entries with
  | [] -> None
  | p :: rest ->
    let (key, age) = p in
    if Coq_Z.eq_dec address key
    then Some age
    else collecting_finite_cache_lookup rest address

(** val collecting_finite_cache_gamma :
    collecting_finite_cache -> (Big_int_Z.big_int, Big_int_Z.big_int)
    age_cache **)

let collecting_finite_cache_gamma entries address =
  match collecting_finite_cache_lookup entries address with
  | Some age -> Some (age, address)
  | None -> None

(** val collecting_finite_cache_nodupb : Big_int_Z.big_int list -> bool **)

let rec collecting_finite_cache_nodupb = function
| [] -> true
| key :: rest ->
  (&&) (negb (existsb (Coq_Z.eqb key) rest))
    (collecting_finite_cache_nodupb rest)

(** val collecting_finite_cache_admitb :
    Big_int_Z.big_int -> collecting_finite_cache -> bool **)

let collecting_finite_cache_admitb capacity entries =
  (&&) (collecting_finite_cache_nodupb (map fst entries))
    (forallb (fun entry -> Nat.ltb (snd entry) capacity) entries)

(** val collecting_finite_cache_leb :
    collecting_finite_cache -> collecting_finite_cache -> bool **)

let collecting_finite_cache_leb lower upper =
  forallb (fun entry ->
    match collecting_finite_cache_lookup lower (fst entry) with
    | Some age -> Nat.leb age (snd entry)
    | None -> false) upper

(** val collecting_finite_default : signed_interval **)

let collecting_finite_default =
  { interval_lower = word_minimum; interval_upper = word_maximum }

type collecting_finite_registers = signed_interval list

(** val collecting_finite_registers_meaning :
    collecting_finite_registers -> signed_interval register_file **)

let collecting_finite_registers_meaning entries key =
  nth key entries collecting_finite_default

(** val collecting_interval_leb :
    signed_interval -> signed_interval -> bool **)

let collecting_interval_leb lower upper =
  (&&) (Coq_Z.leb upper.interval_lower lower.interval_lower)
    (Coq_Z.leb lower.interval_upper upper.interval_upper)

(** val collecting_list_leb :
    ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool **)

let rec collecting_list_leb compare0 left right =
  match left with
  | [] -> (match right with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match right with
     | [] -> false
     | y :: ys -> (&&) (compare0 x y) (collecting_list_leb compare0 xs ys))

(** val collecting_finite_registers_leb :
    signed_interval list -> signed_interval list -> bool **)

let collecting_finite_registers_leb =
  collecting_list_leb collecting_interval_leb

(** val collecting_finite_results_leb :
    (register_name * signed_interval) list ->
    (register_name * signed_interval) list -> bool **)

let collecting_finite_results_leb =
  collecting_list_leb (fun lower upper ->
    if machine_round_register_eq_dec (fst lower) (fst upper)
    then collecting_interval_leb (snd lower) (snd upper)
    else false)

type collecting_finite_task = { collecting_finite_task_occurrence : instruction_occurrence;
                                collecting_finite_task_sequential_pc : 
                                Big_int_Z.big_int;
                                collecting_finite_task_phase : machine_round_phase;
                                collecting_finite_task_operands : collecting_finite_registers;
                                collecting_finite_task_results : signed_interval
                                                                 machine_results;
                                collecting_finite_task_cache : collecting_finite_cache }

type collecting_finite_slot =
| CollectingFiniteReusable of machine_round_reuse
| CollectingFiniteActive of collecting_finite_task

type collecting_finite_slots = { collecting_finite_slot0 : collecting_finite_slot;
                                 collecting_finite_slot1 : collecting_finite_slot;
                                 collecting_finite_slot2 : collecting_finite_slot }

type collecting_finite_core = { collecting_finite_registers_state : collecting_finite_registers;
                                collecting_finite_fetch_pc : Big_int_Z.big_int;
                                collecting_finite_core_slots : collecting_finite_slots;
                                collecting_finite_next_issue : Big_int_Z.big_int;
                                collecting_finite_next_request : Big_int_Z.big_int;
                                collecting_finite_cache_state : collecting_finite_cache }

(** val collecting_finite_task_meaning :
    collecting_finite_task -> collecting_task **)

let collecting_finite_task_meaning task =
  { collecting_task_occurrence = task.collecting_finite_task_occurrence;
    collecting_task_sequential_pc =
    task.collecting_finite_task_sequential_pc; collecting_task_phase =
    task.collecting_finite_task_phase; collecting_task_operands =
    (collecting_finite_registers_meaning task.collecting_finite_task_operands);
    collecting_task_results = task.collecting_finite_task_results;
    collecting_task_cache =
    (collecting_finite_cache_gamma task.collecting_finite_task_cache) }

(** val collecting_finite_slot_meaning :
    collecting_finite_slot -> collecting_slot **)

let collecting_finite_slot_meaning = function
| CollectingFiniteReusable reuse -> CollectingReusable reuse
| CollectingFiniteActive task ->
  CollectingActive (collecting_finite_task_meaning task)

(** val collecting_finite_slots_meaning :
    collecting_finite_slots -> collecting_slots **)

let collecting_finite_slots_meaning slots =
  { collecting_slot0 =
    (collecting_finite_slot_meaning slots.collecting_finite_slot0);
    collecting_slot1 =
    (collecting_finite_slot_meaning slots.collecting_finite_slot1);
    collecting_slot2 =
    (collecting_finite_slot_meaning slots.collecting_finite_slot2) }

(** val collecting_finite_core_meaning :
    collecting_finite_core -> collecting_core **)

let collecting_finite_core_meaning core =
  { collecting_registers =
    (collecting_finite_registers_meaning
      core.collecting_finite_registers_state);
    collecting_fetch_pc = core.collecting_finite_fetch_pc;
    collecting_core_slots =
    (collecting_finite_slots_meaning core.collecting_finite_core_slots);
    collecting_next_issue = core.collecting_finite_next_issue;
    collecting_next_request = core.collecting_finite_next_request;
    collecting_cache =
    (collecting_finite_cache_gamma core.collecting_finite_cache_state) }

(** val collecting_occurrence_eq_dec :
    instruction_occurrence -> instruction_occurrence -> bool **)

let collecting_occurrence_eq_dec x y =
  let { occurrence_number = occurrence_number0; occurrence_address =
    occurrence_address0 } = x
  in
  let { occurrence_number = occurrence_number1; occurrence_address =
    occurrence_address1 } = y
  in
  if Nat.eq_dec occurrence_number0 occurrence_number1
  then Coq_Z.eq_dec occurrence_address0 occurrence_address1
  else false

(** val collecting_phase_eq_dec :
    machine_round_phase -> machine_round_phase -> bool **)

let collecting_phase_eq_dec x y =
  match x with
  | RoundMissFI -> (match y with
                    | RoundMissFI -> true
                    | _ -> false)
  | RoundDI -> (match y with
                | RoundDI -> true
                | _ -> false)
  | RoundEX -> (match y with
                | RoundEX -> true
                | _ -> false)
  | RoundMEM -> (match y with
                 | RoundMEM -> true
                 | _ -> false)

(** val collecting_reuse_eq_dec :
    machine_round_reuse -> machine_round_reuse -> bool **)

let collecting_reuse_eq_dec x y =
  match x with
  | RoundReady -> (match y with
                   | RoundReady -> true
                   | RoundOldDone -> false)
  | RoundOldDone -> (match y with
                     | RoundReady -> false
                     | RoundOldDone -> true)

(** val collecting_finite_task_leb :
    collecting_finite_task -> collecting_finite_task -> bool **)

let collecting_finite_task_leb lower upper =
  if collecting_occurrence_eq_dec lower.collecting_finite_task_occurrence
       upper.collecting_finite_task_occurrence
  then if Coq_Z.eq_dec lower.collecting_finite_task_sequential_pc
            upper.collecting_finite_task_sequential_pc
       then if collecting_phase_eq_dec lower.collecting_finite_task_phase
                 upper.collecting_finite_task_phase
            then (&&)
                   ((&&)
                     (collecting_finite_registers_leb
                       lower.collecting_finite_task_operands
                       upper.collecting_finite_task_operands)
                     (collecting_finite_results_leb
                       lower.collecting_finite_task_results
                       upper.collecting_finite_task_results))
                   (collecting_finite_cache_leb
                     lower.collecting_finite_task_cache
                     upper.collecting_finite_task_cache)
            else false
       else false
  else false

(** val collecting_finite_slot_leb :
    collecting_finite_slot -> collecting_finite_slot -> bool **)

let collecting_finite_slot_leb lower upper =
  match lower with
  | CollectingFiniteReusable x ->
    (match upper with
     | CollectingFiniteReusable y ->
       if collecting_reuse_eq_dec x y then true else false
     | CollectingFiniteActive _ -> false)
  | CollectingFiniteActive x ->
    (match upper with
     | CollectingFiniteReusable _ -> false
     | CollectingFiniteActive y -> collecting_finite_task_leb x y)

(** val collecting_finite_slots_leb :
    collecting_finite_slots -> collecting_finite_slots -> bool **)

let collecting_finite_slots_leb lower upper =
  (&&)
    ((&&)
      (collecting_finite_slot_leb lower.collecting_finite_slot0
        upper.collecting_finite_slot0)
      (collecting_finite_slot_leb lower.collecting_finite_slot1
        upper.collecting_finite_slot1))
    (collecting_finite_slot_leb lower.collecting_finite_slot2
      upper.collecting_finite_slot2)

(** val collecting_finite_core_leb :
    collecting_finite_core -> collecting_finite_core -> bool **)

let collecting_finite_core_leb lower upper =
  if Coq_Z.eq_dec lower.collecting_finite_fetch_pc
       upper.collecting_finite_fetch_pc
  then if Nat.eq_dec lower.collecting_finite_next_issue
            upper.collecting_finite_next_issue
       then if Nat.eq_dec lower.collecting_finite_next_request
                 upper.collecting_finite_next_request
            then (&&)
                   ((&&)
                     (collecting_finite_registers_leb
                       lower.collecting_finite_registers_state
                       upper.collecting_finite_registers_state)
                     (collecting_finite_slots_leb
                       lower.collecting_finite_core_slots
                       upper.collecting_finite_core_slots))
                   (collecting_finite_cache_leb
                     lower.collecting_finite_cache_state
                     upper.collecting_finite_cache_state)
            else false
       else false
  else false

(** val collecting_finite_registers_admitb : signed_interval list -> bool **)

let collecting_finite_registers_admitb entries =
  (&&)
    (Nat.eqb (length entries) (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))))))))))
    (forallb machine_interval_valid entries)

(** val collecting_finite_task_admitb :
    Big_int_Z.big_int -> collecting_finite_task -> bool **)

let collecting_finite_task_admitb capacity task =
  (&&)
    ((&&)
      (collecting_finite_registers_admitb
        task.collecting_finite_task_operands)
      (forallb (fun result -> machine_interval_valid (snd result))
        task.collecting_finite_task_results))
    (collecting_finite_cache_admitb capacity
      task.collecting_finite_task_cache)

(** val collecting_finite_slot_admitb :
    Big_int_Z.big_int -> collecting_finite_slot -> bool **)

let collecting_finite_slot_admitb capacity = function
| CollectingFiniteReusable _ -> true
| CollectingFiniteActive task -> collecting_finite_task_admitb capacity task

(** val collecting_finite_slots_admitb :
    Big_int_Z.big_int -> collecting_finite_slots -> bool **)

let collecting_finite_slots_admitb capacity slots =
  (&&)
    ((&&)
      (collecting_finite_slot_admitb capacity slots.collecting_finite_slot0)
      (collecting_finite_slot_admitb capacity slots.collecting_finite_slot1))
    (collecting_finite_slot_admitb capacity slots.collecting_finite_slot2)

(** val collecting_finite_core_admitb :
    Big_int_Z.big_int -> collecting_finite_core -> bool **)

let collecting_finite_core_admitb capacity core =
  (&&)
    ((&&)
      (collecting_finite_registers_admitb
        core.collecting_finite_registers_state)
      (collecting_finite_slots_admitb capacity
        core.collecting_finite_core_slots))
    (collecting_finite_cache_admitb capacity
      core.collecting_finite_cache_state)

(** val collecting_rename_task :
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_task ->
    collecting_task **)

let collecting_rename_task f task =
  { collecting_task_occurrence =
    (rename_occurrence f task.collecting_task_occurrence);
    collecting_task_sequential_pc = task.collecting_task_sequential_pc;
    collecting_task_phase = task.collecting_task_phase;
    collecting_task_operands = task.collecting_task_operands;
    collecting_task_results = task.collecting_task_results;
    collecting_task_cache = task.collecting_task_cache }

(** val collecting_rename_slot :
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_slot ->
    collecting_slot **)

let collecting_rename_slot f = function
| CollectingReusable reuse -> CollectingReusable reuse
| CollectingActive task -> CollectingActive (collecting_rename_task f task)

(** val collecting_rename_slots :
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_slots ->
    collecting_slots **)

let collecting_rename_slots f slots =
  { collecting_slot0 = (collecting_rename_slot f slots.collecting_slot0);
    collecting_slot1 = (collecting_rename_slot f slots.collecting_slot1);
    collecting_slot2 = (collecting_rename_slot f slots.collecting_slot2) }

(** val collecting_rename_core :
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_core ->
    collecting_core **)

let collecting_rename_core f core =
  { collecting_registers = core.collecting_registers; collecting_fetch_pc =
    core.collecting_fetch_pc; collecting_core_slots =
    (collecting_rename_slots f core.collecting_core_slots);
    collecting_next_issue = (f core.collecting_next_issue);
    collecting_next_request = core.collecting_next_request;
    collecting_cache = core.collecting_cache }

(** val collecting_reify_registers :
    signed_interval register_file -> collecting_finite_registers **)

let collecting_reify_registers registers =
  map registers
    (seq Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))))))))))))))

(** val collecting_reify_cache :
    Big_int_Z.big_int list -> machine_round_cache -> collecting_finite_cache **)

let rec collecting_reify_cache universe cache =
  match universe with
  | [] -> []
  | address :: rest ->
    (match cache address with
     | Some p ->
       let (age, value) = p in
       if Coq_Z.eq_dec address value
       then (address, age) :: (collecting_reify_cache rest cache)
       else collecting_reify_cache rest cache
     | None -> collecting_reify_cache rest cache)

(** val collecting_reify_task :
    Big_int_Z.big_int list -> collecting_task -> collecting_finite_task **)

let collecting_reify_task universe task =
  { collecting_finite_task_occurrence = task.collecting_task_occurrence;
    collecting_finite_task_sequential_pc =
    task.collecting_task_sequential_pc; collecting_finite_task_phase =
    task.collecting_task_phase; collecting_finite_task_operands =
    (collecting_reify_registers task.collecting_task_operands);
    collecting_finite_task_results = task.collecting_task_results;
    collecting_finite_task_cache =
    (collecting_reify_cache universe task.collecting_task_cache) }

(** val collecting_reify_slot :
    Big_int_Z.big_int list -> collecting_slot -> collecting_finite_slot **)

let collecting_reify_slot universe = function
| CollectingReusable reuse -> CollectingFiniteReusable reuse
| CollectingActive task ->
  CollectingFiniteActive (collecting_reify_task universe task)

(** val collecting_reify_slots :
    Big_int_Z.big_int list -> collecting_slots -> collecting_finite_slots **)

let collecting_reify_slots universe slots =
  { collecting_finite_slot0 =
    (collecting_reify_slot universe slots.collecting_slot0);
    collecting_finite_slot1 =
    (collecting_reify_slot universe slots.collecting_slot1);
    collecting_finite_slot2 =
    (collecting_reify_slot universe slots.collecting_slot2) }

(** val collecting_reify :
    Big_int_Z.big_int list -> collecting_core -> collecting_finite_core **)

let collecting_reify universe core =
  { collecting_finite_registers_state =
    (collecting_reify_registers core.collecting_registers);
    collecting_finite_fetch_pc = core.collecting_fetch_pc;
    collecting_finite_core_slots =
    (collecting_reify_slots universe core.collecting_core_slots);
    collecting_finite_next_issue = core.collecting_next_issue;
    collecting_finite_next_request = core.collecting_next_request;
    collecting_finite_cache_state =
    (collecting_reify_cache universe core.collecting_cache) }

(** val collecting_slot_names : collecting_slot -> Big_int_Z.big_int list **)

let collecting_slot_names = function
| CollectingReusable _ -> []
| CollectingActive task ->
  task.collecting_task_occurrence.occurrence_number :: []

(** val collecting_naming_support :
    collecting_core -> Big_int_Z.big_int list **)

let collecting_naming_support core =
  core.collecting_next_issue :: (flat_map collecting_slot_names
                                  (collecting_slot_list
                                    core.collecting_core_slots))

(** val collecting_normalize_names : collecting_core -> collecting_core **)

let collecting_normalize_names core =
  collecting_rename_core (occurrence_rank (collecting_naming_support core))
    core

type collecting_issue = { collecting_issue_slot : collecting_slot;
                          collecting_issue_occurrence : instruction_occurrence
                                                        option;
                          collecting_issue_hit : bool;
                          collecting_issue_cache : machine_round_cache;
                          collecting_issue_next_pc : Big_int_Z.big_int }

(** val collecting_idle_issue : collecting_core -> collecting_issue **)

let collecting_idle_issue core =
  { collecting_issue_slot = (CollectingReusable RoundReady);
    collecting_issue_occurrence = None; collecting_issue_hit = true;
    collecting_issue_cache = core.collecting_cache;
    collecting_issue_next_pc = core.collecting_fetch_pc }

type collecting_prepared = { collecting_prepared_after : collecting_core;
                             collecting_prepared_miss : bool;
                             collecting_prepared_events : machine_round_observation
                                                          list }

(** val collecting_publish_preparation :
    collecting_core -> Big_int_Z.big_int option -> collecting_issue ->
    collecting_slot_output -> collecting_slot_output ->
    collecting_slot_output -> collecting_retirement option ->
    collecting_prepared **)

let collecting_publish_preparation core chosen issue first second third retirement =
  let replace = fun index output ->
    if machine_round_chosen chosen index
    then issue.collecting_issue_slot
    else output.collecting_output_slot
  in
  let fresh = issue.collecting_issue_occurrence in
  let miss =
    match fresh with
    | Some _ -> negb issue.collecting_issue_hit
    | None -> false
  in
  let events =
    app
      (match fresh with
       | Some occurrence ->
         (RoundFetchObservation (occurrence,
           issue.collecting_issue_hit)) :: []
       | None -> [])
      (match retirement with
       | Some r -> r.collecting_retired_event :: []
       | None -> [])
  in
  let after = { collecting_registers =
    (match retirement with
     | Some r -> r.collecting_retired_registers
     | None -> core.collecting_registers);
    collecting_fetch_pc = issue.collecting_issue_next_pc;
    collecting_core_slots = { collecting_slot0 =
    (replace Big_int_Z.zero_big_int first); collecting_slot1 =
    (replace (Big_int_Z.succ_big_int Big_int_Z.zero_big_int) second);
    collecting_slot2 =
    (replace (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)) third) };
    collecting_next_issue =
    (match fresh with
     | Some _ -> Big_int_Z.succ_big_int core.collecting_next_issue
     | None -> core.collecting_next_issue);
    collecting_next_request =
    (if miss
     then Big_int_Z.succ_big_int core.collecting_next_request
     else core.collecting_next_request);
    collecting_cache = issue.collecting_issue_cache }
  in
  { collecting_prepared_after = after; collecting_prepared_miss = miss;
  collecting_prepared_events = events }

type local_round_label =
| LocalNoAccess
| LocalCacheHit
| LocalCacheMiss

(** val local_round_charge : q -> local_round_label -> q **)

let local_round_charge delay = function
| LocalCacheMiss ->
  qmax { qnum = Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int } delay
| _ -> { qnum = Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int }

(** val collecting_observes_fetch : machine_round_observation list -> bool **)

let rec collecting_observes_fetch = function
| [] -> false
| m :: rest ->
  (match m with
   | RoundFetchObservation (_, _) -> true
   | RoundRetireObservation (_, _, _) -> collecting_observes_fetch rest)

(** val collecting_timing_label :
    bool -> machine_round_observation list -> local_round_label **)

let collecting_timing_label miss events =
  if miss
  then LocalCacheMiss
  else if collecting_observes_fetch events
       then LocalCacheHit
       else LocalNoAccess

(** val collecting_prepared_label :
    collecting_prepared -> local_round_label **)

let collecting_prepared_label prepared =
  collecting_timing_label prepared.collecting_prepared_miss
    prepared.collecting_prepared_events

(** val branch_value_pc : order_value -> Big_int_Z.big_int **)

let branch_value_pc a =
  a.order_value_core.value_pc

(** val branch_supported : order_program -> Big_int_Z.big_int -> bool **)

let branch_supported program pc =
  match program pc with
  | Some o -> (match o with
               | OrderBase _ -> false
               | OrderBranch (_, _) -> true)
  | None -> false

(** val order_writes_flags : order_instruction -> bool **)

let order_writes_flags = function
| OrderBase base ->
  (match order_comparison base with
   | Some _ -> true
   | None -> false)
| OrderBranch (_, _) -> false

(** val branch_flag_clear_one :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    instruction_occurrence -> bool **)

let branch_flag_clear_one program selected occurrence =
  if Nat.ltb occurrence.occurrence_number selected
  then (match program occurrence.occurrence_address with
        | Some instruction -> negb (order_writes_flags instruction)
        | None -> false)
  else true

(** val branch_flags_clear :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    instruction_occurrence list -> bool **)

let branch_flags_clear program selected pending =
  forallb (branch_flag_clear_one program selected) pending

(** val branch_pending_occurrences :
    machine_round_slots -> instruction_occurrence list **)

let branch_pending_occurrences slots =
  flat_map (fun slot ->
    match slot with
    | RoundReusable _ -> []
    | RoundActive task -> task.round_core_task_occurrence :: [])
    (machine_round_slot_list slots)

(** val branch_machine_flags_clear :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    machine_round_slots -> bool **)

let branch_machine_flags_clear program selected slots =
  branch_flags_clear program selected (branch_pending_occurrences slots)

(** val comparison_retirement_oldest :
    machine_round_task -> machine_round_slots -> bool **)

let comparison_retirement_oldest task slots =
  forallb (fun other ->
    Nat.leb task.round_core_task_occurrence.occurrence_number
      other.occurrence_number)
    (branch_pending_occurrences slots)

(** val comparison_round_numeric :
    order_instruction -> machine_numeric_instruction option **)

let comparison_round_numeric = function
| OrderBase instruction0 ->
  (match instruction0 with
   | LoopAdd (dst, src, k) ->
     if (&&) (loop_regular dst) (loop_regular src)
     then Some (MachineBinary (MachineAdd, dst, src, (MachineConstant k)))
     else None
   | LoopSub (dst, src, k) ->
     if (&&) (loop_regular dst) (loop_regular src)
     then Some (MachineBinary (MachineSub, dst, src, (MachineConstant k)))
     else None
   | _ -> None)
| OrderBranch (_, _) -> None

(** val comparison_round_model :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    machine_round_model **)

let comparison_round_model program parameters =
  { round_core_model_image = (fun pc ->
    match program pc with
    | Some ins ->
      option_map (fun x -> RetirementNumeric x) (comparison_round_numeric ins)
    | None -> None); round_core_model_capacity =
    parameters.round_core_model_capacity; round_core_model_theta =
    parameters.round_core_model_theta; round_core_model_rho =
    parameters.round_core_model_rho; round_core_model_request_size =
    parameters.round_core_model_request_size }

(** val comparison_round_keys :
    order_instruction -> Big_int_Z.big_int list option **)

let comparison_round_keys instruction = match instruction with
| OrderBase base ->
  (match order_comparison base with
   | Some p ->
     let (r, _) = p in
     if loop_regular r
     then Some (machine_register_keys (r :: (CPSR :: [])))
     else None
   | None ->
     option_map machine_dependency_keys (comparison_round_numeric instruction))
| OrderBranch (_, _) -> Some ((register_key CPSR) :: [])

(** val comparison_round_reservations :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_slot ->
    Big_int_Z.big_int list option **)

let comparison_round_reservations program = function
| RoundReusable _ -> Some []
| RoundActive task ->
  (match task.round_core_task_phase with
   | RoundMissFI -> Some []
   | RoundDI -> Some []
   | _ ->
     (match program task.round_core_task_occurrence.occurrence_address with
      | Some ins -> comparison_round_keys ins
      | None -> None))

(** val comparison_round_fetch_supported : order_instruction -> bool **)

let comparison_round_fetch_supported ins = match ins with
| OrderBase _ ->
  (match comparison_round_keys ins with
   | Some _ -> true
   | None -> false)
| OrderBranch (_, target) -> Coq_Z.leb Big_int_Z.zero_big_int target

(** val collecting_comparison_clear :
    (Big_int_Z.big_int -> order_instruction option) -> collecting_core ->
    Big_int_Z.big_int list -> bool **)

let collecting_comparison_clear program core keys =
  forallb (fun slot ->
    match comparison_round_reservations program slot with
    | Some occupied ->
      forallb (fun key -> negb (existsb (eqb key) occupied)) keys
    | None -> false)
    (machine_round_slot_list
      (collecting_slots_shape core.collecting_core_slots))

(** val collecting_comparison_stage :
    (Big_int_Z.big_int -> order_instruction option) -> collecting_core ->
    Big_int_Z.big_int option -> Big_int_Z.big_int -> collecting_task ->
    Big_int_Z.big_int list -> collecting_slot_output machine_round_result **)

let collecting_comparison_stage program core decode index task keys =
  match task.collecting_task_phase with
  | RoundMissFI ->
    RoundCoreSuccess { collecting_output_slot = (CollectingActive
      (collecting_task_phase_set task RoundDI));
      collecting_output_retirement = None }
  | RoundDI ->
    RoundCoreSuccess { collecting_output_slot =
      (if (&&) (machine_round_chosen decode index)
            (collecting_comparison_clear program core keys)
       then CollectingActive (collecting_task_decoded core task)
       else CollectingActive task);
      collecting_output_retirement = None }
  | RoundEX ->
    RoundCoreSuccess { collecting_output_slot = (CollectingActive
      (collecting_task_executed task [])); collecting_output_retirement =
      None }
  | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement

(** val branch_value_capture :
    instruction_occurrence -> order_value -> order_value **)

let branch_value_capture occurrence a =
  { order_value_core =
    (order_relocate a.order_value_core occurrence.occurrence_address);
    order_value_signed = a.order_value_signed; order_value_unsigned =
    a.order_value_unsigned }

(** val branch_value_targets :
    (Big_int_Z.big_int -> order_instruction option) -> instruction_occurrence
    -> order_value -> order_value list option **)

let branch_value_targets program occurrence a =
  order_successors program (branch_value_capture occurrence a)

(** val cfg_is_branch : order_program -> machine_round_task -> bool **)

let cfg_is_branch program task =
  branch_supported program task.round_core_task_occurrence.occurrence_address

(** val cfg_mem : machine_round_slot -> bool **)

let cfg_mem = function
| RoundReusable _ -> false
| RoundActive task ->
  machine_round_phase_eqb task.round_core_task_phase RoundMEM

(** val cfg_selected_control :
    order_program -> order_state -> machine_round_core -> Big_int_Z.big_int
    option **)

let cfg_selected_control program state0 core =
  machine_round_find_slot (fun slot ->
    match slot with
    | RoundReusable _ -> false
    | RoundActive task ->
      (&&) (cfg_is_branch program task)
        (Coq_Z.eqb task.round_core_task_occurrence.occurrence_address
          (order_pc state0)))
    (machine_round_slot_list core.round_core_slots) Big_int_Z.zero_big_int

(** val acfg_shape : collecting_core -> machine_round_core **)

let acfg_shape core =
  { round_core_registers = (fun _ -> Big_int_Z.zero_big_int);
    round_core_fetch_pc = core.collecting_fetch_pc; round_core_slots =
    (collecting_slots_shape core.collecting_core_slots);
    round_core_next_issue = core.collecting_next_issue;
    round_core_next_request = core.collecting_next_request;
    round_core_cache = core.collecting_cache; round_core_service =
    (lr_service_initial { qnum = Big_int_Z.zero_big_int; qden =
      Big_int_Z.unit_big_int }) }

(** val acfg_location : order_value -> order_state **)

let acfg_location a =
  { order_core = { loop_pc = (branch_value_pc a); loop_registers = (fun _ ->
    Big_int_Z.zero_big_int); loop_zero = a.order_value_core.value_zero };
    order_signed_less = false; order_unsigned_less = false }

(** val acfg_issue :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    collecting_core -> collecting_issue list machine_round_result **)

let acfg_issue program model core =
  let occurrence = { occurrence_number = core.collecting_next_issue;
    occurrence_address = core.collecting_fetch_pc }
  in
  (match program core.collecting_fetch_pc with
   | Some ins ->
     (match occurrence_pc (Some occurrence) with
      | PcOperand sequential ->
        if comparison_round_fetch_supported ins
        then let post =
               cache_must_access Coq_Z.eq_dec model.round_core_model_capacity
                 (fun pc -> pc) core.collecting_cache core.collecting_fetch_pc
             in
             RoundCoreSuccess
             (map (fun hit -> { collecting_issue_slot = (CollectingActive
               { collecting_task_occurrence = occurrence;
               collecting_task_sequential_pc = sequential;
               collecting_task_phase =
               (if hit then RoundDI else RoundMissFI);
               collecting_task_operands =
               (collecting_capture core occurrence);
               collecting_task_results = []; collecting_task_cache = post });
               collecting_issue_occurrence = (Some occurrence);
               collecting_issue_hit = hit; collecting_issue_cache = post;
               collecting_issue_next_pc = sequential })
               (collecting_cache_outcomes core.collecting_cache
                 core.collecting_fetch_pc))
        else RoundCoreUnknown RoundUnsupportedInstruction
      | PcUnknown _ -> RoundCoreUnknown RoundUnsupportedAddress)
   | None -> RoundCoreSuccess ((collecting_idle_issue core) :: []))

(** val acfg_pc_supported : Big_int_Z.big_int -> bool **)

let acfg_pc_supported pc =
  (&&) (Coq_Z.leb Big_int_Z.zero_big_int pc) (Coq_Z.leb pc word_maximum)

(** val acfg_branch_stage :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    collecting_core -> Big_int_Z.big_int option -> Big_int_Z.big_int ->
    collecting_task -> collecting_slot_output list machine_round_result **)

let acfg_branch_stage program a core decode index task =
  match task.collecting_task_phase with
  | RoundMissFI ->
    RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
      (collecting_task_phase_set task RoundDI));
      collecting_output_retirement = None } :: [])
  | RoundDI ->
    if (&&) (machine_round_chosen decode index)
         (branch_machine_flags_clear program
           task.collecting_task_occurrence.occurrence_number
           (collecting_slots_shape core.collecting_core_slots))
    then (match branch_value_targets program task.collecting_task_occurrence a with
          | Some targets ->
            if forallb (fun b -> acfg_pc_supported (branch_value_pc b))
                 targets
            then RoundCoreSuccess
                   (map (fun b -> { collecting_output_slot =
                     (CollectingActive { collecting_task_occurrence =
                     task.collecting_task_occurrence;
                     collecting_task_sequential_pc =
                     task.collecting_task_sequential_pc;
                     collecting_task_phase = RoundEX;
                     collecting_task_operands =
                     (collecting_capture core task.collecting_task_occurrence);
                     collecting_task_results = ((R15, { interval_lower =
                     (branch_value_pc b); interval_upper =
                     (branch_value_pc b) }) :: []); collecting_task_cache =
                     task.collecting_task_cache });
                     collecting_output_retirement = None }) targets)
            else RoundCoreUnknown RoundUnsupportedAddress
          | None -> RoundCoreUnknown RoundUnsupportedInstruction)
    else RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
           task); collecting_output_retirement = None } :: [])
  | RoundEX ->
    RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
      (collecting_task_phase_set task RoundMEM));
      collecting_output_retirement = None } :: [])
  | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement

(** val acfg_single :
    'a1 machine_round_result -> 'a1 list machine_round_result **)

let acfg_single = function
| RoundCoreSuccess output -> RoundCoreSuccess (output :: [])
| RoundCoreUnknown reason -> RoundCoreUnknown reason

(** val acfg_other_slot :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    order_value -> collecting_core -> Big_int_Z.big_int -> collecting_slot ->
    collecting_slot_output list machine_round_result **)

let acfg_other_slot program model a core index slot =
  let decode = collecting_decode_index core.collecting_core_slots in
  (match slot with
   | CollectingReusable _ ->
     RoundCoreSuccess ({ collecting_output_slot = slot;
       collecting_output_retirement = None } :: [])
   | CollectingActive task ->
     (match program task.collecting_task_occurrence.occurrence_address with
      | Some y ->
        (match y with
         | OrderBase ins ->
           (match comparison_round_keys (OrderBase ins) with
            | Some keys ->
              (match order_comparison ins with
               | Some _ ->
                 acfg_single
                   (collecting_comparison_stage program core decode index
                     task keys)
               | None ->
                 (match task.collecting_task_phase with
                  | RoundDI ->
                    RoundCoreSuccess ({ collecting_output_slot =
                      (if (&&) (machine_round_chosen decode index)
                            (collecting_comparison_clear program core keys)
                       then CollectingActive
                              (collecting_task_decoded core task)
                       else slot);
                      collecting_output_retirement = None } :: [])
                  | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement
                  | _ ->
                    acfg_single
                      (collecting_advance_slot model core decode index slot)))
            | None -> RoundCoreUnknown RoundUnsupportedInstruction)
         | OrderBranch (_, _) ->
           acfg_branch_stage program a core decode index task)
      | None -> RoundCoreUnknown RoundMissingInstruction))

(** val acfg_slot :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    order_value -> collecting_core -> Big_int_Z.big_int option ->
    collecting_retirement option -> Big_int_Z.big_int -> collecting_slot ->
    collecting_slot_output list machine_round_result **)

let acfg_slot program model a core retiring retired index slot =
  if machine_round_chosen retiring index
  then RoundCoreSuccess ({ collecting_output_slot = (CollectingReusable
         RoundOldDone); collecting_output_retirement = retired } :: [])
  else acfg_other_slot program model a core index slot

(** val acfg_flush :
    Big_int_Z.big_int option -> collecting_slots -> collecting_slots **)

let acfg_flush keep slots =
  { collecting_slot0 =
    (if machine_round_chosen keep Big_int_Z.zero_big_int
     then slots.collecting_slot0
     else CollectingReusable RoundReady);
    collecting_slot1 =
    (if machine_round_chosen keep (Big_int_Z.succ_big_int
          Big_int_Z.zero_big_int)
     then slots.collecting_slot1
     else CollectingReusable RoundReady);
    collecting_slot2 =
    (if machine_round_chosen keep (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
     then slots.collecting_slot2
     else CollectingReusable RoundReady) }

(** val acfg_control_finish :
    Big_int_Z.big_int option -> Big_int_Z.big_int option -> order_value ->
    collecting_prepared -> collecting_prepared **)

let acfg_control_finish selected retiring next prepared =
  match selected with
  | Some _ ->
    let c = prepared.collecting_prepared_after in
    { collecting_prepared_after = { collecting_registers =
    c.collecting_registers; collecting_fetch_pc =
    (if match retiring with
        | Some i -> machine_round_chosen selected i
        | None -> false
     then branch_value_pc next
     else c.collecting_fetch_pc);
    collecting_core_slots = (acfg_flush selected c.collecting_core_slots);
    collecting_next_issue = c.collecting_next_issue;
    collecting_next_request = c.collecting_next_request; collecting_cache =
    c.collecting_cache }; collecting_prepared_miss =
    prepared.collecting_prepared_miss; collecting_prepared_events =
    prepared.collecting_prepared_events }
  | None -> prepared

(** val acfg_assemble :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    order_value -> collecting_core -> order_value -> Big_int_Z.big_int option
    -> collecting_retirement option -> Big_int_Z.big_int option ->
    (order_value * collecting_prepared) list machine_round_result **)

let acfg_assemble program model a core next retiring retired selected =
  let chosen = collecting_reuse_index core.collecting_core_slots in
  let issues =
    match selected with
    | Some _ -> RoundCoreSuccess ((collecting_idle_issue core) :: [])
    | None ->
      (match chosen with
       | Some _ -> acfg_issue program model core
       | None -> RoundCoreSuccess ((collecting_idle_issue core) :: []))
  in
  (match issues with
   | RoundCoreSuccess fresh ->
     (match acfg_slot program model a core retiring retired
              Big_int_Z.zero_big_int
              core.collecting_core_slots.collecting_slot0 with
      | RoundCoreSuccess first ->
        (match acfg_slot program model a core retiring retired
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
                 core.collecting_core_slots.collecting_slot1 with
         | RoundCoreSuccess second ->
           (match acfg_slot program model a core retiring retired
                    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                    Big_int_Z.zero_big_int))
                    core.collecting_core_slots.collecting_slot2 with
            | RoundCoreSuccess third ->
              RoundCoreSuccess
                (flat_map (fun issue ->
                  flat_map (fun x ->
                    flat_map (fun y ->
                      map (fun z0 -> (next,
                        (acfg_control_finish selected retiring next
                          (collecting_publish_preparation core chosen issue x
                            y z0 retired))))
                        third)
                      second)
                    first)
                  fresh)
            | RoundCoreUnknown reason -> RoundCoreUnknown reason)
         | RoundCoreUnknown reason -> RoundCoreUnknown reason)
      | RoundCoreUnknown reason -> RoundCoreUnknown reason)
   | RoundCoreUnknown reason -> RoundCoreUnknown reason)

(** val acfg_retirement_base :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    collecting_core -> collecting_task -> signed_interval register_file **)

let acfg_retirement_base program a core task =
  match program (branch_value_pc a) with
  | Some y ->
    (match y with
     | OrderBase ins ->
       (match order_comparison ins with
        | Some _ -> core.collecting_registers
        | None ->
          machine_commit core.collecting_registers
            task.collecting_task_results)
     | OrderBranch (_, _) -> core.collecting_registers)
  | None -> core.collecting_registers

(** val acfg_commit_registers :
    (Big_int_Z.big_int -> signed_interval) -> order_value -> signed_interval
    register_file **)

let acfg_commit_registers base next =
  register_write (fun key ->
    if Nat.ltb key (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))))))))
    then next.order_value_core.value_registers key
    else base key) R15 (machine_singleton (branch_value_pc next))

(** val acfg_retirements :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    collecting_core -> Big_int_Z.big_int ->
    (order_value * collecting_retirement) list machine_round_result **)

let acfg_retirements program a core index =
  match nth_error (collecting_slot_list core.collecting_core_slots) index with
  | Some c ->
    (match c with
     | CollectingReusable _ -> RoundCoreUnknown RoundInvalidTask
     | CollectingActive task ->
       (match collecting_slot_shape (CollectingActive task) with
        | RoundReusable _ -> RoundCoreUnknown RoundInvalidTask
        | RoundActive shaped ->
          if (&&)
               ((&&)
                 (machine_round_phase_eqb task.collecting_task_phase RoundMEM)
                 (comparison_retirement_oldest shaped
                   (collecting_slots_shape core.collecting_core_slots)))
               (Coq_Z.eqb (branch_value_pc a)
                 task.collecting_task_occurrence.occurrence_address)
          then (match order_successors program a with
                | Some nexts ->
                  RoundCoreSuccess
                    (map (fun next -> (next, { collecting_retired_registers =
                      (acfg_commit_registers
                        (acfg_retirement_base program a core task) next);
                      collecting_retired_event = (RoundRetireObservation
                      (task.collecting_task_occurrence,
                      (branch_value_pc next),
                      task.collecting_task_cache)) })) nexts)
                | None -> RoundCoreUnknown RoundUnsupportedInstruction)
          else RoundCoreUnknown RoundInvalidTask))
  | None -> RoundCoreUnknown RoundInvalidTask

(** val acfg_concat :
    ('a1 -> 'a2 list machine_round_result) -> 'a1 list -> 'a2 list
    machine_round_result **)

let rec acfg_concat f = function
| [] -> RoundCoreSuccess []
| x :: rest ->
  (match f x with
   | RoundCoreSuccess ys ->
     (match acfg_concat f rest with
      | RoundCoreSuccess zs -> RoundCoreSuccess (app ys zs)
      | RoundCoreUnknown reason -> RoundCoreUnknown reason)
   | RoundCoreUnknown reason -> RoundCoreUnknown reason)

(** val acfg_prepare :
    (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
    order_value -> collecting_core -> (order_value * collecting_prepared)
    list machine_round_result **)

let acfg_prepare program parameters a core =
  let model = comparison_round_model program parameters in
  let shaped = acfg_shape core in
  let selected = cfg_selected_control program (acfg_location a) shaped in
  let safe =
    match selected with
    | Some index ->
      (match nth_error (machine_round_slot_list shaped.round_core_slots) index with
       | Some m ->
         (match m with
          | RoundReusable _ -> false
          | RoundActive task ->
            comparison_retirement_oldest task shaped.round_core_slots)
       | None -> false)
    | None -> true
  in
  if safe
  then let retiring =
         machine_round_find_slot cfg_mem
           (machine_round_slot_list shaped.round_core_slots)
           Big_int_Z.zero_big_int
       in
       (match retiring with
        | Some index ->
          (match acfg_retirements program a core index with
           | RoundCoreSuccess nexts ->
             acfg_concat (fun item ->
               acfg_assemble program model a core (fst item) retiring (Some
                 (snd item)) selected)
               nexts
           | RoundCoreUnknown reason -> RoundCoreUnknown reason)
        | None -> acfg_assemble program model a core a None None selected)
  else RoundCoreUnknown RoundInvalidTask

type cfg_annotation = order_value * collecting_finite_core

type cfg_local_problem = { cfg_local_program : order_program;
                           cfg_local_model : machine_round_model;
                           cfg_local_addresses : Big_int_Z.big_int list;
                           cfg_local_exit : Big_int_Z.big_int;
                           cfg_local_entry : cfg_annotation }

(** val cfg_annotation_included : cfg_annotation -> cfg_annotation -> bool **)

let cfg_annotation_included a b =
  (&&) (order_included (fst a) (fst b))
    (collecting_finite_core_leb (snd a) (snd b))

(** val cfg_local_exit_missing : cfg_local_problem -> bool **)

let cfg_local_exit_missing p =
  match p.cfg_local_program p.cfg_local_exit with
  | Some _ -> false
  | None -> true

(** val cfg_local_terminal : cfg_local_problem -> cfg_annotation -> bool **)

let cfg_local_terminal p a =
  (&&)
    ((&&) (Coq_Z.eqb (branch_value_pc (fst a)) p.cfg_local_exit)
      (forallb (fun s ->
        match s with
        | CollectingReusable _ -> true
        | CollectingActive _ -> false)
        (collecting_slot_list
          (collecting_finite_core_meaning (snd a)).collecting_core_slots)))
    (cfg_local_exit_missing p)

(** val cfg_local_successors :
    cfg_local_problem -> cfg_annotation ->
    (order_value * collecting_finite_core) option list option **)

let cfg_local_successors p a =
  if cfg_local_terminal p a
  then Some []
  else (match acfg_prepare p.cfg_local_program p.cfg_local_model (fst a)
                (collecting_finite_core_meaning (snd a)) with
        | RoundCoreSuccess outputs ->
          Some
            (map (fun output -> Some ((fst output),
              (collecting_reify p.cfg_local_addresses
                (collecting_normalize_names
                  (snd output).collecting_prepared_after))))
              outputs)
        | RoundCoreUnknown _ -> None)

(** val cfg_local_interface :
    cfg_local_problem -> (unit, cfg_annotation) invariant_interface **)

let cfg_local_interface p =
  { initial_annotation = (fun _ -> p.cfg_local_entry); annotation_admitted =
    (fun a ->
    collecting_finite_core_admitb p.cfg_local_model.round_core_model_capacity
      (snd a));
    annotation_included = cfg_annotation_included; derived_successors =
    (fun _ -> cfg_local_successors p) }

(** val cfg_input_value :
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> order_value **)

let cfg_input_value registers entry zero0 signed unsigned =
  { order_value_core = { value_pc = entry; value_registers =
    (collecting_finite_registers_meaning registers); value_zero = zero0 };
    order_value_signed = signed; order_value_unsigned = unsigned }

(** val cfg_input_annotation :
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> cfg_annotation **)

let cfg_input_annotation registers entry zero0 signed unsigned =
  ((cfg_input_value registers entry zero0 signed unsigned),
    { collecting_finite_registers_state = registers;
    collecting_finite_fetch_pc = entry; collecting_finite_core_slots =
    { collecting_finite_slot0 = (CollectingFiniteReusable RoundReady);
    collecting_finite_slot1 = (CollectingFiniteReusable RoundReady);
    collecting_finite_slot2 = (CollectingFiniteReusable RoundReady) };
    collecting_finite_next_issue = Big_int_Z.zero_big_int;
    collecting_finite_next_request = Big_int_Z.zero_big_int;
    collecting_finite_cache_state = [] })

(** val cfg_input_problem :
    (Big_int_Z.big_int * order_instruction) list -> machine_round_model ->
    Big_int_Z.big_int -> collecting_finite_registers -> Big_int_Z.big_int ->
    bool -> bool option -> bool option -> cfg_local_problem **)

let cfg_input_problem code model exit registers entry zero0 signed unsigned =
  { cfg_local_program = (order_code_image code); cfg_local_model = model;
    cfg_local_addresses = (map fst code); cfg_local_exit = exit;
    cfg_local_entry =
    (cfg_input_annotation registers entry zero0 signed unsigned) }

(** val cfg_input_count_initial_ok :
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> order_value -> bool **)

let cfg_input_count_initial_ok registers entry zero0 signed unsigned initial =
  order_included (cfg_input_value registers entry zero0 signed unsigned)
    initial

(** val cfg_code_supported :
    (Big_int_Z.big_int * order_instruction) list -> bool **)

let cfg_code_supported code =
  forallb (fun item ->
    (&&) (comparison_round_fetch_supported (snd item))
      (match occurrence_pc (Some { occurrence_number =
               Big_int_Z.zero_big_int; occurrence_address = (fst item) }) with
       | PcOperand _ -> true
       | PcUnknown _ -> false))
    code

(** val memory_read_names : word_memory_instruction -> register_name list **)

let memory_read_names ins =
  ins.word_memory_base :: (match ins.word_memory_effect_of with
                           | WordLoad _ -> []
                           | WordStore source -> source :: [])

(** val memory_write_names : word_memory_instruction -> register_name list **)

let memory_write_names ins =
  match ins.word_memory_effect_of with
  | WordLoad destination -> destination :: []
  | WordStore _ -> []

(** val memory_reservation_names :
    word_memory_instruction -> register_name list **)

let memory_reservation_names ins =
  app (memory_read_names ins) (memory_write_names ins)

(** val memory_pipeline_order_image :
    memory_cfg_problem -> Big_int_Z.big_int -> order_instruction option **)

let memory_pipeline_order_image p pc =
  match p.memory_cfg_image pc with
  | Some m ->
    (match m with
     | MemoryCfgOrder ins -> Some ins
     | MemoryCfgAccess _ -> None)
  | None -> None

(** val memory_pipeline_keys :
    memory_cfg_instruction -> Big_int_Z.big_int list option **)

let memory_pipeline_keys = function
| MemoryCfgOrder ordinary -> comparison_round_keys ordinary
| MemoryCfgAccess access ->
  if word_memory_instruction_admitted access
  then Some (machine_register_keys (memory_reservation_names access))
  else None

(** val memory_pipeline_supported : memory_cfg_instruction -> bool **)

let memory_pipeline_supported = function
| MemoryCfgOrder ordinary -> comparison_round_fetch_supported ordinary
| MemoryCfgAccess access -> word_memory_instruction_admitted access

(** val memory_pipeline_reservations :
    memory_cfg_problem -> machine_round_slot -> Big_int_Z.big_int list option **)

let memory_pipeline_reservations p = function
| RoundReusable _ -> Some []
| RoundActive task ->
  (match task.round_core_task_phase with
   | RoundMissFI -> Some []
   | RoundDI -> Some []
   | _ ->
     (match p.memory_cfg_image
              task.round_core_task_occurrence.occurrence_address with
      | Some ins -> memory_pipeline_keys ins
      | None -> None))

(** val memory_pipeline_clear :
    memory_cfg_problem -> machine_round_core -> Big_int_Z.big_int list -> bool **)

let memory_pipeline_clear p core keys =
  forallb (fun slot ->
    match memory_pipeline_reservations p slot with
    | Some occupied ->
      forallb (fun key -> negb (existsb (Nat.eqb key) occupied)) keys
    | None -> false) (machine_round_slot_list core.round_core_slots)

(** val memory_pipeline_flags_clear :
    memory_cfg_problem -> Big_int_Z.big_int -> machine_round_core -> bool **)

let memory_pipeline_flags_clear p selected core =
  forallb (fun slot ->
    match slot with
    | RoundReusable _ -> true
    | RoundActive task ->
      let occurrence = task.round_core_task_occurrence in
      if Nat.ltb occurrence.occurrence_number selected
      then (match p.memory_cfg_image occurrence.occurrence_address with
            | Some m ->
              (match m with
               | MemoryCfgOrder ins -> negb (order_writes_flags ins)
               | MemoryCfgAccess _ -> true)
            | None -> false)
      else true)
    (machine_round_slot_list core.round_core_slots)

(** val amemory_issue :
    memory_cfg_problem -> machine_round_model -> collecting_core ->
    collecting_issue list machine_round_result **)

let amemory_issue p model core =
  let occurrence = { occurrence_number = core.collecting_next_issue;
    occurrence_address = core.collecting_fetch_pc }
  in
  (match p.memory_cfg_image core.collecting_fetch_pc with
   | Some ins ->
     (match occurrence_pc (Some occurrence) with
      | PcOperand sequential ->
        if memory_pipeline_supported ins
        then let post =
               cache_must_access Coq_Z.eq_dec model.round_core_model_capacity
                 (fun pc -> pc) core.collecting_cache core.collecting_fetch_pc
             in
             RoundCoreSuccess
             (map (fun hit -> { collecting_issue_slot = (CollectingActive
               { collecting_task_occurrence = occurrence;
               collecting_task_sequential_pc = sequential;
               collecting_task_phase =
               (if hit then RoundDI else RoundMissFI);
               collecting_task_operands =
               (collecting_capture core occurrence);
               collecting_task_results = []; collecting_task_cache = post });
               collecting_issue_occurrence = (Some occurrence);
               collecting_issue_hit = hit; collecting_issue_cache = post;
               collecting_issue_next_pc = sequential })
               (collecting_cache_outcomes core.collecting_cache
                 core.collecting_fetch_pc))
        else RoundCoreUnknown RoundUnsupportedInstruction
      | PcUnknown _ -> RoundCoreUnknown RoundUnsupportedAddress)
   | None -> RoundCoreSuccess ((collecting_idle_issue core) :: []))

(** val amemory_branch :
    memory_cfg_problem -> order_value -> collecting_core -> Big_int_Z.big_int
    option -> Big_int_Z.big_int -> collecting_task -> collecting_slot_output
    list machine_round_result **)

let amemory_branch p a core decode index task =
  match task.collecting_task_phase with
  | RoundMissFI ->
    RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
      (collecting_task_phase_set task RoundDI));
      collecting_output_retirement = None } :: [])
  | RoundDI ->
    if (&&) (machine_round_chosen decode index)
         (memory_pipeline_flags_clear p
           task.collecting_task_occurrence.occurrence_number
           (acfg_shape core))
    then (match branch_value_targets (memory_pipeline_order_image p)
                  task.collecting_task_occurrence a with
          | Some targets ->
            if forallb (fun b -> acfg_pc_supported (branch_value_pc b))
                 targets
            then RoundCoreSuccess
                   (map (fun b -> { collecting_output_slot =
                     (CollectingActive { collecting_task_occurrence =
                     task.collecting_task_occurrence;
                     collecting_task_sequential_pc =
                     task.collecting_task_sequential_pc;
                     collecting_task_phase = RoundEX;
                     collecting_task_operands =
                     (collecting_capture core task.collecting_task_occurrence);
                     collecting_task_results = ((R15, { interval_lower =
                     (branch_value_pc b); interval_upper =
                     (branch_value_pc b) }) :: []); collecting_task_cache =
                     task.collecting_task_cache });
                     collecting_output_retirement = None }) targets)
            else RoundCoreUnknown RoundUnsupportedAddress
          | None -> RoundCoreUnknown RoundUnsupportedInstruction)
    else RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
           task); collecting_output_retirement = None } :: [])
  | RoundEX ->
    RoundCoreSuccess ({ collecting_output_slot = (CollectingActive
      (collecting_task_phase_set task RoundMEM));
      collecting_output_retirement = None } :: [])
  | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement

(** val amemory_other_slot :
    memory_cfg_problem -> machine_round_model -> order_value ->
    collecting_core -> Big_int_Z.big_int -> collecting_slot ->
    collecting_slot_output list machine_round_result **)

let amemory_other_slot p model a core index slot =
  let decode = collecting_decode_index core.collecting_core_slots in
  (match slot with
   | CollectingReusable _ ->
     RoundCoreSuccess ({ collecting_output_slot = slot;
       collecting_output_retirement = None } :: [])
   | CollectingActive task ->
     (match p.memory_cfg_image
              task.collecting_task_occurrence.occurrence_address with
      | Some ins ->
        (match ins with
         | MemoryCfgOrder instruction ->
           (match instruction with
            | OrderBase _ ->
              (match memory_pipeline_keys ins with
               | Some keys ->
                 (match task.collecting_task_phase with
                  | RoundDI ->
                    RoundCoreSuccess ({ collecting_output_slot =
                      (if (&&) (machine_round_chosen decode index)
                            (memory_pipeline_clear p (acfg_shape core) keys)
                       then CollectingActive
                              (collecting_task_decoded core task)
                       else slot);
                      collecting_output_retirement = None } :: [])
                  | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement
                  | _ ->
                    (match ins with
                     | MemoryCfgOrder instruction0 ->
                       (match instruction0 with
                        | OrderBase ordinary ->
                          (match order_comparison ordinary with
                           | Some _ ->
                             acfg_single
                               (collecting_comparison_stage
                                 (memory_pipeline_order_image p) core None
                                 index task keys)
                           | None ->
                             acfg_single
                               (collecting_advance_slot model core None index
                                 slot))
                        | OrderBranch (_, _) ->
                          RoundCoreUnknown RoundUnsupportedInstruction)
                     | MemoryCfgAccess _ ->
                       (match task.collecting_task_phase with
                        | RoundMissFI ->
                          RoundCoreSuccess ({ collecting_output_slot =
                            (CollectingActive
                            (collecting_task_phase_set task RoundDI));
                            collecting_output_retirement = None } :: [])
                        | RoundEX ->
                          RoundCoreSuccess ({ collecting_output_slot =
                            (CollectingActive { collecting_task_occurrence =
                            task.collecting_task_occurrence;
                            collecting_task_sequential_pc =
                            task.collecting_task_sequential_pc;
                            collecting_task_phase = RoundMEM;
                            collecting_task_operands =
                            task.collecting_task_operands;
                            collecting_task_results = [];
                            collecting_task_cache =
                            task.collecting_task_cache });
                            collecting_output_retirement = None } :: [])
                        | _ -> RoundCoreUnknown RoundInvalidTask)))
               | None -> RoundCoreUnknown RoundUnsupportedInstruction)
            | OrderBranch (_, _) -> amemory_branch p a core decode index task)
         | MemoryCfgAccess _ ->
           (match memory_pipeline_keys ins with
            | Some keys ->
              (match task.collecting_task_phase with
               | RoundDI ->
                 RoundCoreSuccess ({ collecting_output_slot =
                   (if (&&) (machine_round_chosen decode index)
                         (memory_pipeline_clear p (acfg_shape core) keys)
                    then CollectingActive (collecting_task_decoded core task)
                    else slot);
                   collecting_output_retirement = None } :: [])
               | RoundMEM -> RoundCoreUnknown RoundSimultaneousRetirement
               | _ ->
                 (match ins with
                  | MemoryCfgOrder instruction ->
                    (match instruction with
                     | OrderBase ordinary ->
                       (match order_comparison ordinary with
                        | Some _ ->
                          acfg_single
                            (collecting_comparison_stage
                              (memory_pipeline_order_image p) core None index
                              task keys)
                        | None ->
                          acfg_single
                            (collecting_advance_slot model core None index
                              slot))
                     | OrderBranch (_, _) ->
                       RoundCoreUnknown RoundUnsupportedInstruction)
                  | MemoryCfgAccess _ ->
                    (match task.collecting_task_phase with
                     | RoundMissFI ->
                       RoundCoreSuccess ({ collecting_output_slot =
                         (CollectingActive
                         (collecting_task_phase_set task RoundDI));
                         collecting_output_retirement = None } :: [])
                     | RoundEX ->
                       RoundCoreSuccess ({ collecting_output_slot =
                         (CollectingActive { collecting_task_occurrence =
                         task.collecting_task_occurrence;
                         collecting_task_sequential_pc =
                         task.collecting_task_sequential_pc;
                         collecting_task_phase = RoundMEM;
                         collecting_task_operands =
                         task.collecting_task_operands;
                         collecting_task_results = [];
                         collecting_task_cache =
                         task.collecting_task_cache });
                         collecting_output_retirement = None } :: [])
                     | _ -> RoundCoreUnknown RoundInvalidTask)))
            | None -> RoundCoreUnknown RoundUnsupportedInstruction))
      | None -> RoundCoreUnknown RoundMissingInstruction))

(** val amemory_slot :
    memory_cfg_problem -> machine_round_model -> order_value ->
    collecting_core -> Big_int_Z.big_int option -> collecting_retirement
    option -> Big_int_Z.big_int -> collecting_slot -> collecting_slot_output
    list machine_round_result **)

let amemory_slot p model a core retiring retired index slot =
  if machine_round_chosen retiring index
  then RoundCoreSuccess ({ collecting_output_slot = (CollectingReusable
         RoundOldDone); collecting_output_retirement = retired } :: [])
  else amemory_other_slot p model a core index slot

(** val amemory_assemble :
    memory_cfg_problem -> machine_round_model -> memory_cfg_annotation ->
    collecting_core -> memory_cfg_annotation -> Big_int_Z.big_int option ->
    collecting_retirement option -> Big_int_Z.big_int option ->
    (memory_cfg_annotation * collecting_prepared) list machine_round_result **)

let amemory_assemble p model a core next retiring retired selected =
  let chosen = collecting_reuse_index core.collecting_core_slots in
  let issues =
    match selected with
    | Some _ -> RoundCoreSuccess ((collecting_idle_issue core) :: [])
    | None ->
      (match chosen with
       | Some _ -> amemory_issue p model core
       | None -> RoundCoreSuccess ((collecting_idle_issue core) :: []))
  in
  (match issues with
   | RoundCoreSuccess fresh ->
     (match amemory_slot p model (fst a) core retiring retired
              Big_int_Z.zero_big_int
              core.collecting_core_slots.collecting_slot0 with
      | RoundCoreSuccess first ->
        (match amemory_slot p model (fst a) core retiring retired
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
                 core.collecting_core_slots.collecting_slot1 with
         | RoundCoreSuccess second ->
           (match amemory_slot p model (fst a) core retiring retired
                    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                    Big_int_Z.zero_big_int))
                    core.collecting_core_slots.collecting_slot2 with
            | RoundCoreSuccess third ->
              RoundCoreSuccess
                (flat_map (fun issue ->
                  flat_map (fun x ->
                    flat_map (fun y ->
                      map (fun z0 -> (next,
                        (acfg_control_finish selected retiring (fst next)
                          (collecting_publish_preparation core chosen issue x
                            y z0 retired))))
                        third)
                      second)
                    first)
                  fresh)
            | RoundCoreUnknown reason -> RoundCoreUnknown reason)
         | RoundCoreUnknown reason -> RoundCoreUnknown reason)
      | RoundCoreUnknown reason -> RoundCoreUnknown reason)
   | RoundCoreUnknown reason -> RoundCoreUnknown reason)

(** val amemory_retirements :
    memory_cfg_problem -> memory_cfg_annotation -> collecting_core ->
    Big_int_Z.big_int ->
    ((order_value * finite_word_memory) * collecting_retirement) list
    machine_round_result **)

let amemory_retirements p a core index =
  match nth_error (collecting_slot_list core.collecting_core_slots) index with
  | Some c ->
    (match c with
     | CollectingReusable _ -> RoundCoreUnknown RoundInvalidTask
     | CollectingActive task ->
       if (&&)
            ((&&)
              (machine_round_phase_eqb task.collecting_task_phase RoundMEM)
              (comparison_retirement_oldest { round_core_task_occurrence =
                task.collecting_task_occurrence;
                round_core_task_sequential_pc =
                task.collecting_task_sequential_pc; round_core_task_phase =
                task.collecting_task_phase; round_core_task_operands =
                (fun _ -> Big_int_Z.zero_big_int); round_core_task_results =
                []; round_core_task_cache = (fun _ -> None) }
                (collecting_slots_shape core.collecting_core_slots)))
            (Coq_Z.eqb (branch_value_pc (fst a))
              task.collecting_task_occurrence.occurrence_address)
       then (match memory_cfg_outputs p a with
             | Some nexts ->
               RoundCoreSuccess
                 (map (fun next -> (next, { collecting_retired_registers =
                   (acfg_commit_registers
                     (acfg_retirement_base (memory_pipeline_order_image p)
                       (fst a) core task)
                     (fst next));
                   collecting_retired_event = (RoundRetireObservation
                   (task.collecting_task_occurrence,
                   (branch_value_pc (fst next)),
                   task.collecting_task_cache)) })) nexts)
             | None -> RoundCoreUnknown RoundUnsupportedInstruction)
       else RoundCoreUnknown RoundInvalidTask)
  | None -> RoundCoreUnknown RoundInvalidTask

(** val amemory_prepare :
    memory_cfg_problem -> machine_round_model -> memory_cfg_annotation ->
    collecting_core -> (memory_cfg_annotation * collecting_prepared) list
    machine_round_result **)

let amemory_prepare p parameters a core =
  let model =
    comparison_round_model (memory_pipeline_order_image p) parameters
  in
  let shaped = acfg_shape core in
  let selected =
    cfg_selected_control (memory_pipeline_order_image p)
      (acfg_location (fst a)) shaped
  in
  let safe =
    match selected with
    | Some index ->
      (match nth_error (machine_round_slot_list shaped.round_core_slots) index with
       | Some m ->
         (match m with
          | RoundReusable _ -> false
          | RoundActive task ->
            comparison_retirement_oldest task shaped.round_core_slots)
       | None -> false)
    | None -> true
  in
  if safe
  then let retiring =
         machine_round_find_slot cfg_mem
           (machine_round_slot_list shaped.round_core_slots)
           Big_int_Z.zero_big_int
       in
       (match retiring with
        | Some index ->
          (match amemory_retirements p a core index with
           | RoundCoreSuccess nexts ->
             acfg_concat (fun item ->
               amemory_assemble p model a core (fst item) retiring (Some
                 (snd item)) selected)
               nexts
           | RoundCoreUnknown reason -> RoundCoreUnknown reason)
        | None -> amemory_assemble p model a core a None None selected)
  else RoundCoreUnknown RoundInvalidTask

type memory_annotation = memory_cfg_annotation * collecting_finite_core

type memory_local_problem = { memory_local_program : memory_cfg_problem;
                              memory_local_model : machine_round_model;
                              memory_local_addresses : Big_int_Z.big_int list;
                              memory_local_exit : Big_int_Z.big_int;
                              memory_local_entry : memory_annotation }

(** val memory_annotation_included :
    memory_annotation -> memory_annotation -> bool **)

let memory_annotation_included a b =
  (&&) (memory_cfg_included (fst a) (fst b))
    (collecting_finite_core_leb (snd a) (snd b))

(** val memory_local_exit_missing : memory_local_problem -> bool **)

let memory_local_exit_missing p =
  match p.memory_local_program.memory_cfg_image p.memory_local_exit with
  | Some _ -> false
  | None -> true

(** val memory_local_terminal :
    memory_local_problem -> memory_annotation -> bool **)

let memory_local_terminal p a =
  (&&)
    ((&&) (Coq_Z.eqb (branch_value_pc (fst (fst a))) p.memory_local_exit)
      (forallb (fun s ->
        match s with
        | CollectingReusable _ -> true
        | CollectingActive _ -> false)
        (collecting_slot_list
          (collecting_finite_core_meaning (snd a)).collecting_core_slots)))
    (memory_local_exit_missing p)

(** val memory_local_successors :
    memory_local_problem -> memory_annotation ->
    (memory_cfg_annotation * collecting_finite_core) option list option **)

let memory_local_successors p a =
  if memory_local_terminal p a
  then Some []
  else (match amemory_prepare p.memory_local_program p.memory_local_model
                (fst a) (collecting_finite_core_meaning (snd a)) with
        | RoundCoreSuccess outputs ->
          Some
            (map (fun output -> Some ((fst output),
              (collecting_reify p.memory_local_addresses
                (collecting_normalize_names
                  (snd output).collecting_prepared_after))))
              outputs)
        | RoundCoreUnknown _ -> None)

(** val memory_local_interface :
    memory_local_problem -> (unit, memory_annotation) invariant_interface **)

let memory_local_interface p =
  { initial_annotation = (fun _ -> p.memory_local_entry);
    annotation_admitted = (fun a ->
    (&&) (memory_cfg_admitted p.memory_local_program (fst a))
      (collecting_finite_core_admitb
        p.memory_local_model.round_core_model_capacity (snd a)));
    annotation_included = memory_annotation_included; derived_successors =
    (fun _ -> memory_local_successors p) }

(** val flow_conversion_units : flow_conversion_work -> Big_int_Z.big_int **)

let flow_conversion_units work =
  add
    (add
      (add (add work.flow_shape_nodes work.flow_column_map_nodes)
        work.flow_array_construction.construction_list_nodes)
      work.flow_array_construction.construction_writes)
    work.flow_array_construction.construction_requested_slots

(** val flow_vertex_indices :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int
    list * Big_int_Z.big_int **)

let rec flow_vertex_indices start count =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> ([], (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))
    (fun rest ->
    let (indices, work) =
      flow_vertex_indices (Big_int_Z.succ_big_int start) rest
    in
    ((start :: indices), (Big_int_Z.succ_big_int work)))
    count

(** val flow_shape_known :
    Big_int_Z.big_int -> Big_int_Z.big_int -> flow_array_witness ->
    flow_array_scan_result -> bool **)

let flow_shape_known vertices edges w initial =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&) (Nat.eqb (flow_array_length w.flow_array_columns) edges)
              (Nat.eqb (flow_array_length w.flow_array_primal) edges))
            (Nat.eqb (flow_array_length w.flow_array_lower) edges))
          (Nat.eqb (flow_array_length w.flow_array_upper) edges))
        (Nat.eqb (flow_array_length w.flow_array_potential) vertices))
      (Nat.eqb (flow_array_length initial.flow_array_balances) vertices))
    (Nat.eqb (flow_array_length initial.flow_array_seen) edges)

type flow_scan_work = { scan_edge_length_nodes : Big_int_Z.big_int;
                        scan_allocation_calls : Big_int_Z.big_int;
                        scan_initialization_slots : Big_int_Z.big_int;
                        scan_vertex_list_nodes : Big_int_Z.big_int;
                        scan_edge_steps : Big_int_Z.big_int;
                        scan_vertex_steps : Big_int_Z.big_int }

(** val flow_scan_units : flow_scan_work -> Big_int_Z.big_int **)

let flow_scan_units work =
  add
    (add
      (add
        (add (add work.scan_edge_length_nodes work.scan_allocation_calls)
          work.scan_initialization_slots)
        work.scan_vertex_list_nodes)
      work.scan_edge_steps)
    work.scan_vertex_steps

(** val flow_scan_zero : flow_scan_work **)

let flow_scan_zero =
  { scan_edge_length_nodes = Big_int_Z.zero_big_int; scan_allocation_calls =
    Big_int_Z.zero_big_int; scan_initialization_slots =
    Big_int_Z.zero_big_int; scan_vertex_list_nodes = Big_int_Z.zero_big_int;
    scan_edge_steps = Big_int_Z.zero_big_int; scan_vertex_steps =
    Big_int_Z.zero_big_int }

(** val flow_scan_checked :
    flow_graph -> flow_array_witness -> (bool * bool) * flow_scan_work **)

let flow_scan_checked g w =
  let (edge_count, length_work) = construction_length g.flow_edges in
  let initial = flow_array_initial g.flow_vertices edge_count in
  let shape = flow_shape_known g.flow_vertices edge_count w initial in
  let result =
    flow_array_scan g.flow_vertices w g.flow_edges Big_int_Z.zero_big_int
      initial
  in
  let (indices, index_work) =
    flow_vertex_indices Big_int_Z.zero_big_int g.flow_vertices
  in
  let vertices =
    count_scan_with_work (fun v ->
      ((qeq_bool (flow_array_get result.flow_array_balances v)
         (flow_supply g v)),
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) indices
  in
  ((shape,
  ((&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&)
            ((&&)
              ((&&) (Nat.ltb g.flow_entry g.flow_vertices)
                (Nat.ltb g.flow_exit g.flow_vertices))
              (negb (Nat.eqb g.flow_entry g.flow_exit)))
            shape)
          result.flow_array_scan_ok)
        (fst vertices))
      (qeq_bool result.flow_array_primal_sum
        (qplus
          (qminus (flow_array_p w g.flow_entry) (flow_array_p w g.flow_exit))
          result.flow_array_dual_sum)))
    (qeq_bool w.flow_array_claimed result.flow_array_primal_sum))),
  { scan_edge_length_nodes = length_work; scan_allocation_calls =
  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int Big_int_Z.zero_big_int));
  scan_initialization_slots = (add g.flow_vertices edge_count);
  scan_vertex_list_nodes = index_work; scan_edge_steps =
  result.flow_array_edge_visits; scan_vertex_steps = (snd vertices) })

type flow_checked_result =
| FlowCheckedValid
| FlowCheckedInvalid
| FlowCheckedAllocation

type flow_check_work = { check_pre_shape_nodes : Big_int_Z.big_int;
                         check_conversion : flow_conversion_work;
                         check_scan : flow_scan_work }

(** val flow_conversion_zero : flow_conversion_work **)

let flow_conversion_zero =
  { flow_shape_nodes = Big_int_Z.zero_big_int; flow_column_map_nodes =
    Big_int_Z.zero_big_int; flow_array_construction = construction_zero }

(** val flow_check_units : flow_check_work -> Big_int_Z.big_int **)

let flow_check_units work =
  add
    (add work.check_pre_shape_nodes
      (flow_conversion_units work.check_conversion))
    (flow_scan_units work.check_scan)

(** val flow_complete_check_work :
    flow_graph -> flow_witness -> flow_checked_result * flow_check_work **)

let flow_complete_check_work g w =
  let (shape, shape_work) = flow_input_shape_work g w in
  if shape
  then let (converted, conversion_work) = flow_array_witness_of_list_work g w
       in
       (match converted with
        | Some arrays ->
          let (p, scan_work) = flow_scan_checked g arrays in
          let (admitted, valid) = p in
          ((if admitted
            then if valid then FlowCheckedValid else FlowCheckedInvalid
            else FlowCheckedAllocation),
          { check_pre_shape_nodes = shape_work; check_conversion =
          conversion_work; check_scan = scan_work })
        | None ->
          (FlowCheckedAllocation, { check_pre_shape_nodes = shape_work;
            check_conversion = conversion_work; check_scan = flow_scan_zero }))
  else (FlowCheckedInvalid, { check_pre_shape_nodes = shape_work;
         check_conversion = flow_conversion_zero; check_scan =
         flow_scan_zero })

(** val potential_charge :
    Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let potential_charge sites pc =
  if existsb (Coq_Z.eqb pc) sites
  then Big_int_Z.unit_big_int
  else Big_int_Z.zero_big_int

(** val potential_offset :
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    Big_int_Z.big_int **)

let rec potential_offset offsets pc =
  match offsets with
  | [] -> Big_int_Z.zero_big_int
  | p0 :: rest ->
    let (p, k) = p0 in if Coq_Z.eqb pc p then k else potential_offset rest pc

(** val indexed_offset :
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    Big_int_Z.big_int **)

let indexed_offset bindings =
  let table = integer_table bindings in
  (fun pc ->
  match integer_lookup table pc with
  | Some value -> value
  | None -> Big_int_Z.zero_big_int)

(** val indexed_site : Big_int_Z.big_int list -> Big_int_Z.big_int -> bool **)

let indexed_site sites =
  let table = integer_table (map (fun pc -> (pc, ())) sites) in
  (fun pc ->
  match integer_lookup table pc with
  | Some _ -> true
  | None -> false)

(** val indexed_charge :
    (Big_int_Z.big_int -> bool) -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let indexed_charge site pc =
  if site pc then Big_int_Z.unit_big_int else Big_int_Z.zero_big_int

type affine_terms = (register_name * Big_int_Z.big_int) list

(** val affine_valid : affine_terms -> bool **)

let affine_valid terms =
  forallb (fun term -> loop_regular (fst term)) terms

(** val affine_insert :
    register_name -> Big_int_Z.big_int -> affine_terms -> affine_terms **)

let rec affine_insert r c = function
| [] -> ((canonical_register r), c) :: []
| p :: rest ->
  let (s, d) = p in
  if register_eqb r s
  then (s, (Coq_Z.add c d)) :: rest
  else (s, d) :: (affine_insert r c rest)

(** val affine_normalize :
    (register_name * Big_int_Z.big_int) list ->
    (register_name * Big_int_Z.big_int) list **)

let rec affine_normalize = function
| [] -> []
| y :: rest -> let (r, c) = y in affine_insert r c (affine_normalize rest)

(** val affine_scale_lower :
    Big_int_Z.big_int -> signed_interval -> Big_int_Z.big_int **)

let affine_scale_lower c a =
  if Coq_Z.leb Big_int_Z.zero_big_int c
  then Coq_Z.mul c a.interval_lower
  else Coq_Z.mul c a.interval_upper

(** val affine_scale_upper :
    Big_int_Z.big_int -> signed_interval -> Big_int_Z.big_int **)

let affine_scale_upper c a =
  if Coq_Z.leb Big_int_Z.zero_big_int c
  then Coq_Z.mul c a.interval_upper
  else Coq_Z.mul c a.interval_lower

(** val affine_lower :
    (register_name * Big_int_Z.big_int) list -> signed_interval register_file
    -> Big_int_Z.big_int **)

let rec affine_lower terms regs =
  match terms with
  | [] -> Big_int_Z.zero_big_int
  | y :: rest ->
    let (r, c) = y in
    Coq_Z.add (affine_scale_lower c (register_read regs r))
      (affine_lower rest regs)

(** val affine_upper :
    (register_name * Big_int_Z.big_int) list -> signed_interval register_file
    -> Big_int_Z.big_int **)

let rec affine_upper terms regs =
  match terms with
  | [] -> Big_int_Z.zero_big_int
  | y :: rest ->
    let (r, c) = y in
    Coq_Z.add (affine_scale_upper c (register_read regs r))
      (affine_upper rest regs)

(** val affine_coefficient :
    (register_name * Big_int_Z.big_int) list -> register_name ->
    Big_int_Z.big_int **)

let rec affine_coefficient terms r =
  match terms with
  | [] -> Big_int_Z.zero_big_int
  | y :: rest ->
    let (s, c) = y in
    Coq_Z.add (if register_eqb r s then c else Big_int_Z.zero_big_int)
      (affine_coefficient rest r)

(** val affine_difference :
    (register_name * Big_int_Z.big_int) list -> register_name ->
    register_name -> (register_name * Big_int_Z.big_int) list **)

let affine_difference terms rd rn =
  affine_normalize ((rn, (affine_coefficient terms rd)) :: ((rd,
    (Coq_Z.opp (affine_coefficient terms rd))) :: []))

(** val affine_nonwrap :
    value_state -> register_name -> Big_int_Z.big_int -> bool **)

let affine_nonwrap a rn k =
  (&&)
    (Coq_Z.leb word_minimum
      (Coq_Z.add (register_read a.value_registers rn).interval_lower k))
    (Coq_Z.leb
      (Coq_Z.add (register_read a.value_registers rn).interval_upper k)
      word_maximum)

(** val affine_update_bound :
    (register_name * Big_int_Z.big_int) list -> value_state -> register_name
    -> register_name -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let affine_update_bound terms a rd rn k =
  let c = affine_coefficient terms rd in
  if Coq_Z.eqb c Big_int_Z.zero_big_int
  then Big_int_Z.zero_big_int
  else if affine_nonwrap a rn k
       then Coq_Z.add
              (affine_upper (affine_difference terms rd rn) a.value_registers)
              (Coq_Z.mul c k)
       else Coq_Z.sub
              (affine_scale_upper c
                (value_shift (register_read a.value_registers rn) k))
              (affine_scale_lower c (register_read a.value_registers rd))

(** val affine_effect :
    (register_name * Big_int_Z.big_int) list -> value_state ->
    loop_instruction -> (Big_int_Z.big_int * Big_int_Z.big_int) option **)

let affine_effect terms a = function
| LoopAdd (rd, rn, k) ->
  if (&&) (loop_regular rd) (loop_regular rn)
  then Some ((affine_update_bound terms a rd rn k),
         (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
           (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))))
  else None
| LoopSub (rd, rn, k) ->
  if (&&) (loop_regular rd) (loop_regular rn)
  then Some ((affine_update_bound terms a rd rn (Coq_Z.opp k)),
         (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
           (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))))
  else None
| LoopBranchNE target ->
  Some (Big_int_Z.zero_big_int,
    (if a.value_zero
     then Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
     else target))
| LoopBranchEQ target ->
  Some (Big_int_Z.zero_big_int,
    (if a.value_zero
     then target
     else Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
            (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))))
| _ ->
  Some (Big_int_Z.zero_big_int,
    (Coq_Z.add a.value_pc (Big_int_Z.mult_int_big_int 2
      (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))))

type affine_witness = { affine_witness_terms : affine_terms;
                        affine_witness_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                 list;
                        affine_witness_upper : Big_int_Z.big_int }

(** val order_effects :
    (register_name * Big_int_Z.big_int) list -> order_value ->
    order_instruction -> (Big_int_Z.big_int * Big_int_Z.big_int) list option **)

let order_effects terms a instruction = match instruction with
| OrderBase ins ->
  option_map (fun effect -> effect :: [])
    (affine_effect terms a.order_value_core ins)
| OrderBranch (_, _) ->
  option_map
    (map (fun b -> (Big_int_Z.zero_big_int, b.order_value_core.value_pc)))
    (order_successors (fun _ -> Some instruction) a)

(** val order_potential_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
    -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value -> bool **)

let order_potential_row program sites terms offsets a =
  (&&)
    (Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add (affine_lower terms a.order_value_core.value_registers)
        (potential_offset offsets a.order_value_core.value_pc)))
    (match program a.order_value_core.value_pc with
     | Some ins ->
       (match order_effects terms a ins with
        | Some effects ->
          forallb (fun e ->
            Coq_Z.leb
              (Coq_Z.add
                (Coq_Z.add (fst e) (potential_offset offsets (snd e)))
                (potential_charge sites a.order_value_core.value_pc))
              (potential_offset offsets a.order_value_core.value_pc))
            effects
        | None -> false)
     | None -> true)

(** val order_potential_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value -> order_value list -> Big_int_Z.big_int list -> affine_terms
    -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    bool **)

let order_potential_check program exit initial rows sites terms offsets upper =
  (&&)
    ((&&) ((&&) (order_check program exit initial rows) (affine_valid terms))
      (Coq_Z.leb
        (Coq_Z.add
          (affine_upper terms initial.order_value_core.value_registers)
          (potential_offset offsets initial.order_value_core.value_pc))
        upper))
    (forallb (order_potential_row program sites terms offsets) rows)

(** val order_witness_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value -> order_value list -> Big_int_Z.big_int list ->
    affine_witness -> bool **)

let order_witness_check program exit initial rows sites witness =
  order_potential_check program exit initial rows sites
    (affine_normalize witness.affine_witness_terms)
    witness.affine_witness_offsets witness.affine_witness_upper

(** val memory_access_delta :
    (register_name * Big_int_Z.big_int) list -> word_memory_instruction ->
    memory_cfg_annotation -> memory_cfg_annotation -> Big_int_Z.big_int **)

let memory_access_delta terms ins a b =
  match ins.word_memory_effect_of with
  | WordLoad rd ->
    if Coq_Z.eqb (affine_coefficient terms rd) Big_int_Z.zero_big_int
    then Big_int_Z.zero_big_int
    else Coq_Z.sub
           (affine_upper terms (fst b).order_value_core.value_registers)
           (affine_lower terms (fst a).order_value_core.value_registers)
  | WordStore _ -> Big_int_Z.zero_big_int

(** val memory_affine_effects :
    memory_cfg_problem -> (register_name * Big_int_Z.big_int) list ->
    (order_value * finite_word_memory) ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list option **)

let memory_affine_effects p terms a =
  match p.memory_cfg_image (fst a).order_value_core.value_pc with
  | Some m ->
    (match m with
     | MemoryCfgOrder ins -> order_effects terms (fst a) ins
     | MemoryCfgAccess ins ->
       option_map
         (map (fun b -> ((memory_access_delta terms ins a b),
           (fst b).order_value_core.value_pc)))
         (memory_cfg_outputs p a))
  | None -> Some []

(** val memory_potential_row :
    memory_cfg_problem -> Big_int_Z.big_int list ->
    (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    (order_value * finite_word_memory) -> bool **)

let memory_potential_row p sites terms offsets a =
  (&&)
    (Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add
        (affine_lower terms (fst a).order_value_core.value_registers)
        (potential_offset offsets (fst a).order_value_core.value_pc)))
    (match memory_affine_effects p terms a with
     | Some effects ->
       forallb (fun e ->
         Coq_Z.leb
           (Coq_Z.add (Coq_Z.add (fst e) (potential_offset offsets (snd e)))
             (potential_charge sites (fst a).order_value_core.value_pc))
           (potential_offset offsets (fst a).order_value_core.value_pc))
         effects
     | None -> false)

(** val memory_potential_check :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> affine_terms ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool **)

let memory_potential_check p evidence sites terms offsets upper =
  (&&)
    ((&&)
      ((&&) (check_invariant (memory_cfg_ops p) () evidence)
        (affine_valid terms))
      (Coq_Z.leb
        (Coq_Z.add
          (affine_upper terms
            (fst p.memory_cfg_entry).order_value_core.value_registers)
          (potential_offset offsets
            (fst p.memory_cfg_entry).order_value_core.value_pc))
        upper))
    (forallb (fun i ->
      match bounded_annotation evidence i with
      | Some a ->
        (&&) (memory_cfg_admitted p a)
          (memory_potential_row p sites terms offsets a)
      | None -> false) (seq Big_int_Z.zero_big_int evidence.annotation_count))

(** val memory_progress_row :
    memory_cfg_problem -> Big_int_Z.big_int list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (order_value * finite_word_memory) -> bool **)

let memory_progress_row p sites ranks cap a =
  let pc = (fst a).order_value_core.value_pc in
  (&&)
    ((&&) (Coq_Z.leb Big_int_Z.zero_big_int (potential_offset ranks pc))
      (Coq_Z.leb (potential_offset ranks pc) cap))
    (if existsb (Coq_Z.eqb pc) sites
     then true
     else (match memory_cfg_outputs p a with
           | Some outputs ->
             forallb (fun b ->
               Coq_Z.ltb
                 (potential_offset ranks (fst b).order_value_core.value_pc)
                 (potential_offset ranks pc))
               outputs
           | None -> false))

(** val memory_progress_check :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    Big_int_Z.big_int -> bool **)

let memory_progress_check p evidence sites ranks cap =
  (&&)
    ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
      (match p.memory_cfg_image p.memory_cfg_exit with
       | Some _ -> false
       | None -> true))
    (forallb (fun i ->
      match bounded_annotation evidence i with
      | Some a ->
        (&&) (memory_cfg_admitted p a)
          (memory_progress_row p sites ranks cap a)
      | None -> false) (seq Big_int_Z.zero_big_int evidence.annotation_count))

(** val order_progress_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
    -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    order_value -> bool **)

let order_progress_row program sites ranks cap a =
  let pc = a.order_value_core.value_pc in
  (&&)
    ((&&) (Coq_Z.leb Big_int_Z.zero_big_int (potential_offset ranks pc))
      (Coq_Z.leb (potential_offset ranks pc) cap))
    (if existsb (Coq_Z.eqb pc) sites
     then true
     else (match program pc with
           | Some _ ->
             (match order_successors program a with
              | Some outputs ->
                forallb (fun b ->
                  Coq_Z.ltb
                    (potential_offset ranks b.order_value_core.value_pc)
                    (potential_offset ranks pc))
                  outputs
              | None -> false)
           | None -> true))

(** val order_progress_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value list -> Big_int_Z.big_int list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool **)

let order_progress_check program exit rows sites ranks cap =
  (&&)
    ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
      (match program exit with
       | Some _ -> false
       | None -> true))
    (forallb (order_progress_row program sites ranks cap) rows)

(** val cfg_timing_annotation :
    cfg_local_problem -> (order_value * collecting_prepared) -> cfg_annotation **)

let cfg_timing_annotation p output =
  ((fst output),
    (collecting_reify p.cfg_local_addresses
      (collecting_normalize_names (snd output).collecting_prepared_after)))

(** val cfg_local_timing_successors :
    cfg_local_problem -> cfg_annotation ->
    (cfg_annotation * local_round_label) list option **)

let cfg_local_timing_successors p a =
  if cfg_local_terminal p a
  then Some []
  else (match acfg_prepare p.cfg_local_program p.cfg_local_model (fst a)
                (collecting_finite_core_meaning (snd a)) with
        | RoundCoreSuccess outputs ->
          Some
            (map (fun output -> ((cfg_timing_annotation p output),
              (collecting_prepared_label (snd output)))) outputs)
        | RoundCoreUnknown _ -> None)

(** val cfg_total_round_capacity :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let cfg_total_round_capacity upper cap =
  add
    (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int)))))
      (Coq_Z.to_nat
        (Coq_Z.add (Coq_Z.mul (Coq_Z.add cap Big_int_Z.unit_big_int) upper)
          cap)))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))

(** val cfg_capacity_scan :
    Big_int_Z.big_int -> flow_edge list -> bool * Big_int_Z.big_int **)

let rec cfg_capacity_scan minimum = function
| [] -> (true, Big_int_Z.zero_big_int)
| edge :: rest ->
  let result = cfg_capacity_scan minimum rest in
  (((&&) (Coq_Z.leb minimum edge.flow_capacity) (fst result)),
  (Big_int_Z.succ_big_int (snd result)))

(** val cfg_flow_capacities_work :
    flow_graph -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    bool * Big_int_Z.big_int **)

let cfg_flow_capacities_work g upper cap =
  cfg_capacity_scan (Coq_Z.of_nat (cfg_total_round_capacity upper cap))
    g.flow_edges

(** val cfg_flow_capacities_ok :
    flow_graph -> Big_int_Z.big_int -> Big_int_Z.big_int -> bool **)

let cfg_flow_capacities_ok g upper cap =
  fst (cfg_flow_capacities_work g upper cap)

(** val memory_timing_annotation :
    memory_local_problem -> (memory_cfg_annotation * collecting_prepared) ->
    memory_annotation **)

let memory_timing_annotation p output =
  ((fst output),
    (collecting_reify p.memory_local_addresses
      (collecting_normalize_names (snd output).collecting_prepared_after)))

(** val memory_local_timing_successors :
    memory_local_problem -> memory_annotation ->
    (memory_annotation * local_round_label) list option **)

let memory_local_timing_successors p a =
  if memory_local_terminal p a
  then Some []
  else (match amemory_prepare p.memory_local_program p.memory_local_model
                (fst a) (collecting_finite_core_meaning (snd a)) with
        | RoundCoreSuccess outputs ->
          Some
            (map (fun output -> ((memory_timing_annotation p output),
              (collecting_prepared_label (snd output)))) outputs)
        | RoundCoreUnknown _ -> None)

(** val memory_code_image :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int ->
    memory_cfg_instruction option **)

let memory_code_image code =
  let table = integer_table code in
  (fun address -> integer_lookup table address)

(** val memory_input_value :
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> finite_word_memory -> memory_cfg_annotation **)

let memory_input_value registers entry zero0 signed unsigned cells =
  ((cfg_input_value registers entry zero0 signed unsigned), cells)

(** val memory_input_annotation :
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> finite_word_memory -> memory_annotation **)

let memory_input_annotation registers entry zero0 signed unsigned cells =
  ((memory_input_value registers entry zero0 signed unsigned cells),
    (snd (cfg_input_annotation registers entry zero0 signed unsigned)))

(** val memory_input_program :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int ->
    collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option
    -> bool option -> word_cell list -> Big_int_Z.big_int ->
    memory_cfg_problem **)

let memory_input_program code exit registers entry zero0 signed unsigned cells addressBudget =
  { memory_cfg_image = (memory_code_image code); memory_cfg_exit = exit;
    memory_cfg_size = (length cells); memory_cfg_address_budget =
    addressBudget; memory_cfg_entry =
    (memory_input_value registers entry zero0 signed unsigned cells) }

(** val memory_input_problem :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> machine_round_model
    -> Big_int_Z.big_int -> collecting_finite_registers -> Big_int_Z.big_int
    -> bool -> bool option -> bool option -> word_cell list ->
    Big_int_Z.big_int -> memory_local_problem **)

let memory_input_problem code model exit registers entry zero0 signed unsigned cells addressBudget =
  { memory_local_program =
    (memory_input_program code exit registers entry zero0 signed unsigned
      cells addressBudget);
    memory_local_model = model; memory_local_addresses = (map fst code);
    memory_local_exit = exit; memory_local_entry =
    (memory_input_annotation registers entry zero0 signed unsigned cells) }

(** val memory_code_supported :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> bool **)

let memory_code_supported code =
  forallb (fun item ->
    (&&) (memory_pipeline_supported (snd item))
      (match occurrence_pc (Some { occurrence_number =
               Big_int_Z.zero_big_int; occurrence_address = (fst item) }) with
       | PcOperand _ -> true
       | PcUnknown _ -> false))
    code

(** val memory_source_access :
    (register_name -> word_memory_effect) -> asm_operand list ->
    memory_cfg_instruction option **)

let memory_source_access effect = function
| [] -> None
| value :: l ->
  (match l with
   | [] -> None
   | y :: l0 ->
     (match y with
      | AsmAddress (base, offset) ->
        (match l0 with
         | [] ->
           (match assembly_register value with
            | Some r ->
              (match assembly_register (AsmName base) with
               | Some b ->
                 Some (MemoryCfgAccess { word_memory_base = b;
                   word_memory_offset = offset; word_memory_effect_of =
                   (effect r) })
               | None -> None)
            | None -> None)
         | _ :: _ -> None)
      | _ -> None))

(** val memory_source_instruction :
    (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
    memory_cfg_instruction option **)

let memory_source_instruction labels name operands =
  match order_source_instruction labels name operands with
  | Some ins -> Some (MemoryCfgOrder ins)
  | None ->
    if eqb2 name ('l'::('d'::('r'::[])))
    then memory_source_access (fun x -> WordLoad x) operands
    else if eqb2 name ('s'::('t'::('r'::[])))
         then memory_source_access (fun x -> WordStore x) operands
         else None

(** val memory_source_code :
    (char list * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    asm_statement list -> (Big_int_Z.big_int * memory_cfg_instruction) list
    option **)

let rec memory_source_code labels pc = function
| [] -> Some []
| y :: rest ->
  (match y with
   | AsmLabel _ -> memory_source_code labels pc rest
   | AsmCommand (name, operands) ->
     (match memory_source_instruction labels name operands with
      | Some ins ->
        (match memory_source_code labels
                 (Coq_Z.add pc (Big_int_Z.mult_int_big_int 2
                   (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                 rest with
         | Some code -> Some ((pc, ins) :: code)
         | None -> None)
      | None -> None))

type local_machine_parameters = { local_machine_capacity : Big_int_Z.big_int;
                                  local_machine_delay : q }

(** val local_machine_parameters_admitted :
    local_machine_parameters -> bool **)

let local_machine_parameters_admitted parameters =
  qle_bool { qnum = Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int }
    parameters.local_machine_delay

(** val local_machine_bridge_parameters :
    local_machine_parameters -> machine_round_model **)

let local_machine_bridge_parameters parameters =
  { round_core_model_image = (fun _ -> None); round_core_model_capacity =
    parameters.local_machine_capacity; round_core_model_theta = { qnum =
    Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int };
    round_core_model_rho = { qnum = Big_int_Z.unit_big_int; qden =
    Big_int_Z.unit_big_int }; round_core_model_request_size = { qnum =
    Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int } }

(** val collecting_read_list : 'a1 parser0 -> 'a1 list parser0 **)

let collecting_read_list p =
  pbind read_size (fun size1 -> read_many size1 p)

(** val collecting_read_interval : signed_interval parser0 **)

let collecting_read_interval =
  pbind read_z (fun lower ->
    pbind read_z (fun upper ->
      preturn { interval_lower = lower; interval_upper = upper }))

(** val collecting_nat_tokens :
    Big_int_Z.big_int -> Big_int_Z.big_int list **)

let collecting_nat_tokens value =
  (Coq_Z.of_nat value) :: []

(** val collecting_z_tokens : Big_int_Z.big_int -> Big_int_Z.big_int list **)

let collecting_z_tokens value =
  value :: []

(** val collecting_q_tokens : q -> Big_int_Z.big_int list **)

let collecting_q_tokens value =
  value.qnum :: (value.qden :: [])

(** val collecting_option_nat_tokens :
    Big_int_Z.big_int option -> Big_int_Z.big_int list **)

let collecting_option_nat_tokens = function
| Some n0 -> collecting_nat_tokens n0
| None -> (Big_int_Z.minus_big_int Big_int_Z.unit_big_int) :: []

(** val collecting_many_tokens :
    ('a1 -> Big_int_Z.big_int list) -> 'a1 list -> Big_int_Z.big_int list **)

let collecting_many_tokens encode values =
  concat (map encode values)

(** val collecting_list_tokens :
    ('a1 -> Big_int_Z.big_int list) -> 'a1 list -> Big_int_Z.big_int list **)

let collecting_list_tokens encode values =
  (Coq_Z.of_nat (length values)) :: (collecting_many_tokens encode values)

(** val collecting_interval_tokens :
    signed_interval -> Big_int_Z.big_int list **)

let collecting_interval_tokens value =
  value.interval_lower :: (value.interval_upper :: [])

(** val collecting_cache_entry_tokens :
    (Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int list **)

let collecting_cache_entry_tokens entry =
  (fst entry) :: ((Coq_Z.of_nat (snd entry)) :: [])

(** val collecting_result_tokens :
    (register_name * signed_interval) -> Big_int_Z.big_int list **)

let collecting_result_tokens result =
  (numeric_register_token (fst result)) :: (collecting_interval_tokens
                                             (snd result))

(** val collecting_phase_tokens :
    machine_round_phase -> Big_int_Z.big_int list **)

let collecting_phase_tokens = function
| RoundMissFI -> Big_int_Z.zero_big_int :: []
| RoundDI -> Big_int_Z.unit_big_int :: []
| RoundEX -> (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int) :: []
| RoundMEM ->
  ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: []

(** val collecting_task_tokens :
    collecting_finite_task -> Big_int_Z.big_int list **)

let collecting_task_tokens task =
  app
    ((Coq_Z.of_nat task.collecting_finite_task_occurrence.occurrence_number) :: (task.collecting_finite_task_occurrence.occurrence_address :: (task.collecting_finite_task_sequential_pc :: [])))
    (app (collecting_phase_tokens task.collecting_finite_task_phase)
      (app
        (collecting_list_tokens collecting_interval_tokens
          task.collecting_finite_task_operands)
        (app
          (collecting_list_tokens collecting_result_tokens
            task.collecting_finite_task_results)
          (collecting_list_tokens collecting_cache_entry_tokens
            task.collecting_finite_task_cache))))

(** val collecting_slot_tokens :
    collecting_finite_slot -> Big_int_Z.big_int list **)

let collecting_slot_tokens = function
| CollectingFiniteReusable reuse ->
  (match reuse with
   | RoundReady -> Big_int_Z.zero_big_int :: []
   | RoundOldDone -> Big_int_Z.unit_big_int :: [])
| CollectingFiniteActive task ->
  (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int) :: (collecting_task_tokens task)

(** val collecting_core_tokens :
    collecting_finite_core -> Big_int_Z.big_int list **)

let collecting_core_tokens core =
  app
    (collecting_list_tokens collecting_interval_tokens
      core.collecting_finite_registers_state)
    (app (core.collecting_finite_fetch_pc :: [])
      (app
        (collecting_slot_tokens
          core.collecting_finite_core_slots.collecting_finite_slot0)
        (app
          (collecting_slot_tokens
            core.collecting_finite_core_slots.collecting_finite_slot1)
          (app
            (collecting_slot_tokens
              core.collecting_finite_core_slots.collecting_finite_slot2)
            (app
              ((Coq_Z.of_nat core.collecting_finite_next_issue) :: ((Coq_Z.of_nat
                                                                    core.collecting_finite_next_request) :: []))
              (collecting_list_tokens collecting_cache_entry_tokens
                core.collecting_finite_cache_state))))))

(** val collecting_flow_edge_tokens : flow_edge -> Big_int_Z.big_int list **)

let collecting_flow_edge_tokens edge =
  (Coq_Z.of_nat edge.flow_source) :: ((Coq_Z.of_nat edge.flow_target) :: (edge.flow_capacity :: (edge.flow_cost :: [])))

(** val collecting_flow_graph_tokens :
    flow_graph -> Big_int_Z.big_int list **)

let collecting_flow_graph_tokens graph =
  app
    ((Coq_Z.of_nat graph.flow_vertices) :: ((Coq_Z.of_nat graph.flow_entry) :: (
    (Coq_Z.of_nat graph.flow_exit) :: [])))
    (collecting_list_tokens collecting_flow_edge_tokens graph.flow_edges)

(** val collecting_flow_witness_tokens :
    flow_witness -> Big_int_Z.big_int list **)

let collecting_flow_witness_tokens witness =
  app (collecting_list_tokens collecting_nat_tokens witness.flow_columns)
    (app (collecting_list_tokens collecting_q_tokens witness.flow_primal)
      (app
        (collecting_list_tokens collecting_q_tokens witness.flow_potential)
        (app (collecting_list_tokens collecting_q_tokens witness.flow_lower)
          (app
            (collecting_list_tokens collecting_q_tokens witness.flow_upper)
            (collecting_q_tokens witness.flow_claimed)))))

(** val finite_table_lookup :
    'a1 option array -> Big_int_Z.big_int -> 'a1 option **)

let finite_table_lookup =
  invariant_array_lookup

(** val finite_table_value :
    'a1 -> 'a1 option array -> Big_int_Z.big_int -> 'a1 **)

let finite_table_value default a i =
  match finite_table_lookup a i with
  | Some value -> value
  | None -> default

(** val labelled_flow_edges : flow_graph -> flow_edge option array option **)

let labelled_flow_edges g =
  count_array_of_list None (map (fun x -> Some x) g.flow_edges)

(** val order_indexed_ops :
    order_program -> Big_int_Z.big_int -> order_value -> (unit, order_value)
    invariant_interface **)

let order_indexed_ops program exit initial =
  { initial_annotation = (fun _ -> initial); annotation_admitted = (fun _ ->
    true); annotation_included = order_included; derived_successors =
    (fun _ a ->
    match program a.order_value_core.value_pc with
    | Some _ ->
      option_map (map (fun x -> Some x)) (order_successors program a)
    | None ->
      if Coq_Z.eqb a.order_value_core.value_pc exit then Some [] else None) }

type cfg_finite_value = { cfg_value_pc : Big_int_Z.big_int;
                          cfg_value_registers : signed_interval list;
                          cfg_value_zero : bool;
                          cfg_value_signed : bool option;
                          cfg_value_unsigned : bool option }

(** val cfg_finite_value_meaning : cfg_finite_value -> order_value **)

let cfg_finite_value_meaning value =
  cfg_input_value value.cfg_value_registers value.cfg_value_pc
    value.cfg_value_zero value.cfg_value_signed value.cfg_value_unsigned

(** val cfg_finite_value_admitted : cfg_finite_value -> bool **)

let cfg_finite_value_admitted value =
  collecting_finite_registers_admitb value.cfg_value_registers

type cfg_finite_input = { cfg_input_code : (Big_int_Z.big_int * order_instruction)
                                           list;
                          cfg_input_parameters : local_machine_parameters;
                          cfg_input_exit : Big_int_Z.big_int;
                          cfg_input_region : cfg_finite_value }

(** val cfg_finite_model : cfg_finite_input -> machine_round_model **)

let cfg_finite_model input =
  local_machine_bridge_parameters input.cfg_input_parameters

(** val cfg_finite_problem : cfg_finite_input -> cfg_local_problem **)

let cfg_finite_problem input =
  let region = input.cfg_input_region in
  cfg_input_problem input.cfg_input_code (cfg_finite_model input)
    input.cfg_input_exit region.cfg_value_registers region.cfg_value_pc
    region.cfg_value_zero region.cfg_value_signed region.cfg_value_unsigned

type cfg_finite_certificate = { cfg_certificate_entry : Big_int_Z.big_int;
                                cfg_certificate_annotations : (cfg_finite_value * collecting_finite_core)
                                                              list;
                                cfg_certificate_coverage : Big_int_Z.big_int
                                                           option list list;
                                cfg_certificate_dimensions : Big_int_Z.big_int
                                                             list list;
                                cfg_certificate_projection : Big_int_Z.big_int
                                                             list;
                                cfg_certificate_value_initial : cfg_finite_value;
                                cfg_certificate_value_rows : cfg_finite_value
                                                             list;
                                cfg_certificate_value_entry : Big_int_Z.big_int;
                                cfg_certificate_value_coverage : Big_int_Z.big_int
                                                                 option list
                                                                 list;
                                cfg_certificate_sites : Big_int_Z.big_int list;
                                cfg_certificate_terms : (register_name * Big_int_Z.big_int)
                                                        list;
                                cfg_certificate_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                          list;
                                cfg_certificate_upper : Big_int_Z.big_int;
                                cfg_certificate_ranks : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                        list;
                                cfg_certificate_rank_cap : Big_int_Z.big_int;
                                cfg_certificate_flow : flow_graph;
                                cfg_certificate_lp : flow_witness }

(** val cfg_read_bool : bool parser0 **)

let cfg_read_bool =
  pbind read_z (fun x rest ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Some (false, rest))
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> None)
        (fun _ -> None)
        (fun _ -> Some (true, rest))
        p)
      (fun _ -> None)
      x)

(** val cfg_bool_tokens : bool -> Big_int_Z.big_int list **)

let cfg_bool_tokens = function
| true -> Big_int_Z.unit_big_int :: []
| false -> Big_int_Z.zero_big_int :: []

(** val cfg_read_flag : bool option parser0 **)

let cfg_read_flag =
  pbind read_z (fun x rest ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Some ((Some false), rest))
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> None)
        (fun _ -> None)
        (fun _ -> Some ((Some true), rest))
        p)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> None)
        (fun _ -> None)
        (fun _ -> Some (None, rest))
        p)
      x)

(** val cfg_flag_tokens : bool option -> Big_int_Z.big_int list **)

let cfg_flag_tokens = function
| Some b0 -> cfg_bool_tokens b0
| None -> (Big_int_Z.minus_big_int Big_int_Z.unit_big_int) :: []

(** val cfg_zpair_tokens :
    (Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int list **)

let cfg_zpair_tokens p =
  (fst p) :: ((snd p) :: [])

(** val cfg_term_tokens :
    (register_name * Big_int_Z.big_int) -> Big_int_Z.big_int list **)

let cfg_term_tokens p =
  (numeric_register_token (fst p)) :: ((snd p) :: [])

(** val cfg_read_value : cfg_finite_value parser0 **)

let cfg_read_value =
  pbind read_z (fun pc ->
    pbind (collecting_read_list collecting_read_interval) (fun regs ->
      pbind cfg_read_bool (fun zero0 ->
        pbind cfg_read_flag (fun signed ->
          pbind cfg_read_flag (fun unsigned ->
            preturn { cfg_value_pc = pc; cfg_value_registers = regs;
              cfg_value_zero = zero0; cfg_value_signed = signed;
              cfg_value_unsigned = unsigned })))))

(** val cfg_value_tokens : cfg_finite_value -> Big_int_Z.big_int list **)

let cfg_value_tokens v =
  app (v.cfg_value_pc :: [])
    (app
      (collecting_list_tokens collecting_interval_tokens
        v.cfg_value_registers)
      (app (cfg_bool_tokens v.cfg_value_zero)
        (app (cfg_flag_tokens v.cfg_value_signed)
          (cfg_flag_tokens v.cfg_value_unsigned))))

(** val cfg_annotation_tokens :
    (cfg_finite_value * collecting_finite_core) -> Big_int_Z.big_int list **)

let cfg_annotation_tokens a =
  app (cfg_value_tokens (fst a)) (collecting_core_tokens (snd a))

(** val cfg_certificate_body_tokens :
    cfg_finite_certificate -> Big_int_Z.big_int list **)

let cfg_certificate_body_tokens c =
  app (collecting_nat_tokens c.cfg_certificate_entry)
    (app
      (collecting_list_tokens cfg_annotation_tokens
        c.cfg_certificate_annotations)
      (app
        (collecting_list_tokens
          (collecting_list_tokens collecting_option_nat_tokens)
          c.cfg_certificate_coverage)
        (app
          (collecting_list_tokens
            (collecting_list_tokens collecting_nat_tokens)
            c.cfg_certificate_dimensions)
          (app
            (collecting_list_tokens collecting_nat_tokens
              c.cfg_certificate_projection)
            (app (cfg_value_tokens c.cfg_certificate_value_initial)
              (app
                (collecting_list_tokens cfg_value_tokens
                  c.cfg_certificate_value_rows)
                (app (collecting_nat_tokens c.cfg_certificate_value_entry)
                  (app
                    (collecting_list_tokens
                      (collecting_list_tokens collecting_option_nat_tokens)
                      c.cfg_certificate_value_coverage)
                    (app
                      (collecting_list_tokens collecting_z_tokens
                        c.cfg_certificate_sites)
                      (app
                        (collecting_list_tokens cfg_term_tokens
                          c.cfg_certificate_terms)
                        (app
                          (collecting_list_tokens cfg_zpair_tokens
                            c.cfg_certificate_offsets)
                          (app (collecting_z_tokens c.cfg_certificate_upper)
                            (app
                              (collecting_list_tokens cfg_zpair_tokens
                                c.cfg_certificate_ranks)
                              (app
                                (collecting_z_tokens
                                  c.cfg_certificate_rank_cap)
                                (app
                                  (collecting_flow_graph_tokens
                                    c.cfg_certificate_flow)
                                  (collecting_flow_witness_tokens
                                    c.cfg_certificate_lp))))))))))))))))

(** val cfg_condition_tokens : order_condition -> Big_int_Z.big_int list **)

let cfg_condition_tokens condition =
  (match condition with
   | SignedLT -> Big_int_Z.zero_big_int
   | SignedLE -> Big_int_Z.unit_big_int
   | SignedGE -> (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)
   | SignedGT ->
     ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int)
   | UnsignedLO ->
     (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int))
   | UnsignedLS ->
     ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int))
   | UnsignedHS ->
     (Big_int_Z.mult_int_big_int 2
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int))
   | UnsignedHI ->
     ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int))
   | Always ->
     (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))) :: []

(** val cfg_read_condition : order_condition parser0 **)

let cfg_read_condition =
  pbind read_z (fun tag rest ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> Some (SignedLT, rest))
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p0 ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> None)
            (fun _ -> None)
            (fun _ -> Some (UnsignedHI, rest))
            p1)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> None)
            (fun _ -> None)
            (fun _ -> Some (UnsignedLS, rest))
            p1)
          (fun _ -> Some (SignedGT, rest))
          p0)
        (fun p0 ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> None)
            (fun _ -> None)
            (fun _ -> Some (UnsignedHS, rest))
            p1)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ -> None)
            (fun p2 ->
            (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
              (fun _ -> None)
              (fun _ -> None)
              (fun _ -> Some (Always, rest))
              p2)
            (fun _ -> Some (UnsignedLO, rest))
            p1)
          (fun _ -> Some (SignedGE, rest))
          p0)
        (fun _ -> Some (SignedLE, rest))
        p)
      (fun _ -> None)
      tag)

(** val cfg_instruction_tokens :
    order_instruction -> Big_int_Z.big_int list **)

let cfg_instruction_tokens = function
| OrderBase instruction0 ->
  (match instruction0 with
   | LoopAdd (rd, rn, k) ->
     Big_int_Z.zero_big_int :: ((numeric_register_token rd) :: ((numeric_register_token
                                                                  rn) :: (k :: [])))
   | LoopSub (rd, rn, k) ->
     Big_int_Z.unit_big_int :: ((numeric_register_token rd) :: ((numeric_register_token
                                                                  rn) :: (k :: [])))
   | LoopCompareZero rn ->
     (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int) :: ((numeric_register_token rn) :: [])
   | LoopBranchNE target ->
     ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int) :: (target :: [])
   | LoopCompareImmediate (rn, k) ->
     (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int)) :: ((numeric_register_token rn) :: (k :: []))
   | LoopBranchEQ target ->
     ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int)) :: (target :: []))
| OrderBranch (condition, target) ->
  app ((Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int)) :: [])
    (app (cfg_condition_tokens condition) (target :: []))

(** val cfg_read_instruction : order_instruction parser0 **)

let cfg_read_instruction =
  pbind read_z (fun tag ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ ->
      pbind numeric_read_register (fun rd ->
        pbind numeric_read_register (fun rn ->
          pbind read_z (fun k -> preturn (OrderBase (LoopAdd (rd, rn, k)))))))
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun p0 ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun _ _ -> None)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ _ -> None)
            (fun _ _ -> None)
            (fun _ ->
            pbind read_z (fun target ->
              preturn (OrderBase (LoopBranchEQ target))))
            p1)
          (fun _ ->
          pbind read_z (fun target ->
            preturn (OrderBase (LoopBranchNE target))))
          p0)
        (fun p0 ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ _ -> None)
            (fun _ _ -> None)
            (fun _ ->
            pbind cfg_read_condition (fun condition ->
              pbind read_z (fun target ->
                preturn (OrderBranch (condition, target)))))
            p1)
          (fun p1 ->
          (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
            (fun _ _ -> None)
            (fun _ _ -> None)
            (fun _ ->
            pbind numeric_read_register (fun rn ->
              pbind read_z (fun k ->
                preturn (OrderBase (LoopCompareImmediate (rn, k))))))
            p1)
          (fun _ ->
          pbind numeric_read_register (fun rn ->
            preturn (OrderBase (LoopCompareZero rn))))
          p0)
        (fun _ ->
        pbind numeric_read_register (fun rd ->
          pbind numeric_read_register (fun rn ->
            pbind read_z (fun k -> preturn (OrderBase (LoopSub (rd, rn, k)))))))
        p)
      (fun _ _ -> None)
      tag)

(** val cfg_decode_instruction :
    Big_int_Z.big_int list -> order_instruction numeric_input_result **)

let cfg_decode_instruction tokens = match tokens with
| [] -> NumericInputInvalid
| tag :: _ ->
  if existsb (Coq_Z.eqb tag)
       (Big_int_Z.zero_big_int :: (Big_int_Z.unit_big_int :: ((Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int) :: ((Big_int_Z.mult_int_big_int 2
       (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int)) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       (Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int)) :: ((Big_int_Z.mult_int_big_int 2
       ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
       Big_int_Z.unit_big_int)) :: [])))))))
  then (match cfg_read_instruction tokens with
        | Some p ->
          let (ins, l) = p in
          (match l with
           | [] -> NumericInputDecoded ins
           | _ :: _ -> NumericInputInvalid)
        | None -> NumericInputInvalid)
  else NumericInputUnsupported

(** val cfg_read_code_frame :
    (Big_int_Z.big_int * Big_int_Z.big_int list) parser0 **)

let cfg_read_code_frame =
  pbind read_z (fun address ->
    pbind (collecting_read_list read_z) (fun tokens ->
      preturn (address, tokens)))

type cfg_raw_program = { cfg_raw_exit : Big_int_Z.big_int;
                         cfg_raw_frames : (Big_int_Z.big_int * Big_int_Z.big_int
                                          list) list }

(** val cfg_read_program : cfg_raw_program parser0 **)

let cfg_read_program =
  pbind read_z (fun exit ->
    pbind (collecting_read_list cfg_read_code_frame) (fun code ->
      preturn { cfg_raw_exit = exit; cfg_raw_frames = code }))

(** val cfg_read_model :
    (local_machine_parameters * cfg_finite_value) parser0 **)

let cfg_read_model =
  pbind read_nat (fun capacity ->
    pbind read_q (fun delay ->
      pbind cfg_read_value (fun region ->
        preturn ({ local_machine_capacity = capacity; local_machine_delay =
          delay }, region))))

(** val cfg_decode_program :
    char list -> cfg_raw_program numeric_input_result **)

let cfg_decode_program =
  numeric_decode_document (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_program

(** val cfg_decode_model :
    char list -> (local_machine_parameters * cfg_finite_value)
    numeric_input_result **)

let cfg_decode_model =
  numeric_decode_document
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_model

(** val cfg_decode_code :
    (Big_int_Z.big_int * Big_int_Z.big_int list) list ->
    (Big_int_Z.big_int * order_instruction) list numeric_input_result **)

let rec cfg_decode_code = function
| [] -> NumericInputDecoded []
| y :: rest ->
  let (address, tokens) = y in
  (match cfg_decode_instruction tokens with
   | NumericInputDecoded ins ->
     (match cfg_decode_code rest with
      | NumericInputDecoded code ->
        NumericInputDecoded ((address, ins) :: code)
      | x -> x)
   | NumericInputInvalid -> NumericInputInvalid
   | NumericInputUnsupported ->
     (match cfg_decode_code rest with
      | NumericInputDecoded _ -> NumericInputUnsupported
      | x -> x))

(** val cfg_admit_input :
    cfg_raw_program -> (local_machine_parameters * cfg_finite_value) ->
    cfg_finite_input numeric_input_result **)

let cfg_admit_input program model =
  if (&&) (local_machine_parameters_admitted (fst model))
       (cfg_finite_value_admitted (snd model))
  then (match cfg_decode_code program.cfg_raw_frames with
        | NumericInputDecoded code ->
          if cfg_code_supported code
          then NumericInputDecoded { cfg_input_code = code;
                 cfg_input_parameters = (fst model); cfg_input_exit =
                 program.cfg_raw_exit; cfg_input_region = (snd model) }
          else NumericInputUnsupported
        | NumericInputInvalid -> NumericInputInvalid
        | NumericInputUnsupported -> NumericInputUnsupported)
  else NumericInputInvalid

(** val cfg_decode_inputs :
    char list -> char list -> cfg_finite_input numeric_input_result **)

let cfg_decode_inputs program_bytes model_bytes =
  match cfg_decode_program program_bytes with
  | NumericInputDecoded program ->
    (match cfg_decode_model model_bytes with
     | NumericInputDecoded model -> cfg_admit_input program model
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match cfg_decode_model model_bytes with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val cfg_code_frame_tokens :
    (Big_int_Z.big_int * Big_int_Z.big_int list) -> Big_int_Z.big_int list **)

let cfg_code_frame_tokens frame =
  app ((fst frame) :: [])
    (collecting_list_tokens collecting_z_tokens (snd frame))

(** val cfg_program_tokens :
    Big_int_Z.big_int -> (Big_int_Z.big_int * order_instruction) list ->
    Big_int_Z.big_int list **)

let cfg_program_tokens exit code =
  app ((Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: (exit :: [])))
    (collecting_list_tokens cfg_code_frame_tokens
      (map (fun item -> ((fst item), (cfg_instruction_tokens (snd item))))
        code))

(** val cfg_model_tokens :
    local_machine_parameters -> cfg_finite_value -> Big_int_Z.big_int list **)

let cfg_model_tokens parameters region =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: (
    (Coq_Z.of_nat parameters.local_machine_capacity) :: [])))
    (app (collecting_q_tokens parameters.local_machine_delay)
      (cfg_value_tokens region))

type memory_finite_value = cfg_finite_value * finite_word_memory

(** val memory_finite_value_meaning :
    memory_finite_value -> memory_cfg_annotation **)

let memory_finite_value_meaning a =
  ((cfg_finite_value_meaning (fst a)), (snd a))

(** val memory_finite_value_admitted : memory_finite_value -> bool **)

let memory_finite_value_admitted a =
  cfg_finite_value_admitted (fst a)

type memory_finite_input = { memory_input_code : (Big_int_Z.big_int * memory_cfg_instruction)
                                                 list;
                             memory_input_parameters : local_machine_parameters;
                             memory_input_exit : Big_int_Z.big_int;
                             memory_input_region : memory_finite_value;
                             memory_input_address_budget : Big_int_Z.big_int }

(** val memory_finite_model : memory_finite_input -> machine_round_model **)

let memory_finite_model input =
  local_machine_bridge_parameters input.memory_input_parameters

(** val memory_finite_program : memory_finite_input -> memory_cfg_problem **)

let memory_finite_program input =
  let region = fst input.memory_input_region in
  memory_input_program input.memory_input_code input.memory_input_exit
    region.cfg_value_registers region.cfg_value_pc region.cfg_value_zero
    region.cfg_value_signed region.cfg_value_unsigned
    (snd input.memory_input_region) input.memory_input_address_budget

type memory_finite_certificate = { memory_certificate_entry : Big_int_Z.big_int;
                                   memory_certificate_annotations : (memory_finite_value * collecting_finite_core)
                                                                    list;
                                   memory_certificate_coverage : Big_int_Z.big_int
                                                                 option list
                                                                 list;
                                   memory_certificate_dimensions : Big_int_Z.big_int
                                                                   list list;
                                   memory_certificate_projection : Big_int_Z.big_int
                                                                   list;
                                   memory_certificate_value_entry : Big_int_Z.big_int;
                                   memory_certificate_value_rows : memory_finite_value
                                                                   list;
                                   memory_certificate_value_coverage : 
                                   Big_int_Z.big_int option list list;
                                   memory_certificate_sites : Big_int_Z.big_int
                                                              list;
                                   memory_certificate_terms : (register_name * Big_int_Z.big_int)
                                                              list;
                                   memory_certificate_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                                list;
                                   memory_certificate_upper : Big_int_Z.big_int;
                                   memory_certificate_ranks : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                              list;
                                   memory_certificate_rank_cap : Big_int_Z.big_int;
                                   memory_certificate_flow : flow_graph;
                                   memory_certificate_lp : flow_witness }

(** val memory_read_cell : word_cell parser0 **)

let memory_read_cell =
  pbind read_z (fun tag ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ -> preturn UninitializedWord)
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ _ -> None)
        (fun _ _ -> None)
        (fun _ ->
        pbind collecting_read_interval (fun bounds ->
          preturn (InitializedWord bounds)))
        p)
      (fun _ _ -> None)
      tag)

(** val memory_cell_tokens : word_cell -> Big_int_Z.big_int list **)

let memory_cell_tokens = function
| UninitializedWord -> Big_int_Z.zero_big_int :: []
| InitializedWord bounds ->
  app (Big_int_Z.unit_big_int :: []) (collecting_interval_tokens bounds)

(** val memory_read_value : memory_finite_value parser0 **)

let memory_read_value =
  pbind cfg_read_value (fun value ->
    pbind (collecting_read_list memory_read_cell) (fun cells ->
      preturn (value, cells)))

(** val memory_value_tokens :
    memory_finite_value -> Big_int_Z.big_int list **)

let memory_value_tokens value =
  app (cfg_value_tokens (fst value))
    (collecting_list_tokens memory_cell_tokens (snd value))

(** val memory_annotation_tokens :
    (memory_finite_value * collecting_finite_core) -> Big_int_Z.big_int list **)

let memory_annotation_tokens a =
  app (memory_value_tokens (fst a)) (collecting_core_tokens (snd a))

(** val memory_certificate_body_tokens :
    memory_finite_certificate -> Big_int_Z.big_int list **)

let memory_certificate_body_tokens c =
  app (collecting_nat_tokens c.memory_certificate_entry)
    (app
      (collecting_list_tokens memory_annotation_tokens
        c.memory_certificate_annotations)
      (app
        (collecting_list_tokens
          (collecting_list_tokens collecting_option_nat_tokens)
          c.memory_certificate_coverage)
        (app
          (collecting_list_tokens
            (collecting_list_tokens collecting_nat_tokens)
            c.memory_certificate_dimensions)
          (app
            (collecting_list_tokens collecting_nat_tokens
              c.memory_certificate_projection)
            (app (collecting_nat_tokens c.memory_certificate_value_entry)
              (app
                (collecting_list_tokens memory_value_tokens
                  c.memory_certificate_value_rows)
                (app
                  (collecting_list_tokens
                    (collecting_list_tokens collecting_option_nat_tokens)
                    c.memory_certificate_value_coverage)
                  (app
                    (collecting_list_tokens collecting_z_tokens
                      c.memory_certificate_sites)
                    (app
                      (collecting_list_tokens cfg_term_tokens
                        c.memory_certificate_terms)
                      (app
                        (collecting_list_tokens cfg_zpair_tokens
                          c.memory_certificate_offsets)
                        (app (collecting_z_tokens c.memory_certificate_upper)
                          (app
                            (collecting_list_tokens cfg_zpair_tokens
                              c.memory_certificate_ranks)
                            (app
                              (collecting_z_tokens
                                c.memory_certificate_rank_cap)
                              (app
                                (collecting_flow_graph_tokens
                                  c.memory_certificate_flow)
                                (collecting_flow_witness_tokens
                                  c.memory_certificate_lp)))))))))))))))

(** val memory_instruction_tokens :
    memory_cfg_instruction -> Big_int_Z.big_int list **)

let memory_instruction_tokens = function
| MemoryCfgOrder ins ->
  app (Big_int_Z.zero_big_int :: []) (cfg_instruction_tokens ins)
| MemoryCfgAccess ins ->
  (match ins.word_memory_effect_of with
   | WordLoad _ -> Big_int_Z.unit_big_int
   | WordStore _ -> (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: (
    (numeric_register_token ins.word_memory_base) :: (ins.word_memory_offset :: (
    (numeric_register_token
      (match ins.word_memory_effect_of with
       | WordLoad r -> r
       | WordStore r -> r)) :: [])))

(** val memory_read_instruction : memory_cfg_instruction parser0 **)

let memory_read_instruction =
  pbind read_z (fun tag ->
    (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
      (fun _ ->
      pbind cfg_read_instruction (fun ins -> preturn (MemoryCfgOrder ins)))
      (fun p ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ _ -> None)
        (fun p0 ->
        (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
          (fun _ _ -> None)
          (fun _ _ -> None)
          (fun _ ->
          pbind numeric_read_register (fun base ->
            pbind read_z (fun offset ->
              pbind numeric_read_register (fun rs ->
                preturn (MemoryCfgAccess { word_memory_base = base;
                  word_memory_offset = offset; word_memory_effect_of =
                  (WordStore rs) })))))
          p0)
        (fun _ ->
        pbind numeric_read_register (fun base ->
          pbind read_z (fun offset ->
            pbind numeric_read_register (fun rd ->
              preturn (MemoryCfgAccess { word_memory_base = base;
                word_memory_offset = offset; word_memory_effect_of =
                (WordLoad rd) })))))
        p)
      (fun _ _ -> None)
      tag)

(** val memory_decode_instruction :
    Big_int_Z.big_int list -> memory_cfg_instruction numeric_input_result **)

let memory_decode_instruction tokens = match tokens with
| [] -> NumericInputInvalid
| tag :: _ ->
  if existsb (Coq_Z.eqb tag)
       (Big_int_Z.zero_big_int :: (Big_int_Z.unit_big_int :: ((Big_int_Z.mult_int_big_int 2
       Big_int_Z.unit_big_int) :: [])))
  then (match memory_read_instruction tokens with
        | Some p ->
          let (ins, l) = p in
          (match l with
           | [] -> NumericInputDecoded ins
           | _ :: _ -> NumericInputInvalid)
        | None -> NumericInputInvalid)
  else NumericInputUnsupported

(** val memory_decode_code :
    (Big_int_Z.big_int * Big_int_Z.big_int list) list ->
    (Big_int_Z.big_int * memory_cfg_instruction) list numeric_input_result **)

let rec memory_decode_code = function
| [] -> NumericInputDecoded []
| y :: rest ->
  let (address, tokens) = y in
  (match memory_decode_instruction tokens with
   | NumericInputDecoded ins ->
     (match memory_decode_code rest with
      | NumericInputDecoded code ->
        NumericInputDecoded ((address, ins) :: code)
      | x -> x)
   | NumericInputInvalid -> NumericInputInvalid
   | NumericInputUnsupported ->
     (match memory_decode_code rest with
      | NumericInputDecoded _ -> NumericInputUnsupported
      | x -> x))

(** val memory_read_model :
    ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int)
    parser0 **)

let memory_read_model =
  pbind read_nat (fun capacity ->
    pbind read_q (fun delay ->
      pbind memory_read_value (fun region ->
        pbind read_nat (fun budget ->
          preturn (({ local_machine_capacity = capacity;
            local_machine_delay = delay }, region), budget)))))

(** val memory_decode_program :
    char list -> cfg_raw_program numeric_input_result **)

let memory_decode_program =
  numeric_decode_document (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_program

(** val memory_decode_model :
    char list ->
    ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int)
    numeric_input_result **)

let memory_decode_model =
  numeric_decode_document
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) memory_read_model

(** val memory_admit_input :
    cfg_raw_program ->
    ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int) ->
    memory_finite_input numeric_input_result **)

let memory_admit_input program = function
| (y, budget) ->
  let (parameters, region) = y in
  if (&&) (local_machine_parameters_admitted parameters)
       (memory_finite_value_admitted region)
  then (match memory_decode_code program.cfg_raw_frames with
        | NumericInputDecoded code ->
          if memory_code_supported code
          then NumericInputDecoded { memory_input_code = code;
                 memory_input_parameters = parameters; memory_input_exit =
                 program.cfg_raw_exit; memory_input_region = region;
                 memory_input_address_budget = budget }
          else NumericInputUnsupported
        | NumericInputInvalid -> NumericInputInvalid
        | NumericInputUnsupported -> NumericInputUnsupported)
  else NumericInputInvalid

(** val memory_decode_inputs :
    char list -> char list -> memory_finite_input numeric_input_result **)

let memory_decode_inputs programBytes modelBytes =
  match memory_decode_program programBytes with
  | NumericInputDecoded program ->
    (match memory_decode_model modelBytes with
     | NumericInputDecoded model -> memory_admit_input program model
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match memory_decode_model modelBytes with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val memory_program_tokens :
    Big_int_Z.big_int -> (Big_int_Z.big_int * memory_cfg_instruction) list ->
    Big_int_Z.big_int list **)

let memory_program_tokens exit code =
  app ((Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: (exit :: [])))
    (collecting_list_tokens cfg_code_frame_tokens
      (map (fun item -> ((fst item), (memory_instruction_tokens (snd item))))
        code))

(** val memory_model_tokens :
    local_machine_parameters -> memory_finite_value -> Big_int_Z.big_int ->
    Big_int_Z.big_int list **)

let memory_model_tokens parameters region budget =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: (
    (Coq_Z.of_nat parameters.local_machine_capacity) :: [])))
    (app (collecting_q_tokens parameters.local_machine_delay)
      (app (memory_value_tokens region) (collecting_nat_tokens budget)))

(** val lr_label_delay : q -> q -> q -> q **)

let lr_label_delay theta rho amount =
  qplus theta (qdiv amount rho)

(** val lr_parameters_validb : q -> q -> q -> bool **)

let lr_parameters_validb theta rho amount =
  (&&)
    ((&&)
      (qle_bool { qnum = Big_int_Z.zero_big_int; qden =
        Big_int_Z.unit_big_int } theta)
      (negb
        (qle_bool rho { qnum = Big_int_Z.zero_big_int; qden =
          Big_int_Z.unit_big_int })))
    (qle_bool { qnum = Big_int_Z.zero_big_int; qden =
      Big_int_Z.unit_big_int } amount)

(** val count_list_check_work :
    ('a1 -> bool * Big_int_Z.big_int) -> 'a1 list -> bool * Big_int_Z.big_int **)

let rec count_list_check_work check = function
| [] -> (true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| row :: rest ->
  let (valid, local) = check row in
  if valid
  then let (valid_rest, work) = count_list_check_work check rest in
       (valid_rest, (Big_int_Z.succ_big_int (add local work)))
  else (false, (Big_int_Z.succ_big_int local))

(** val admission_list_work :
    ('a1 -> bool) -> 'a1 list -> bool * Big_int_Z.big_int **)

let admission_list_work predicate rows =
  count_list_check_work (fun row -> ((predicate row), (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))) rows

(** val cfg_finite_shape_work :
    cfg_finite_input -> cfg_finite_certificate -> bool * Big_int_Z.big_int **)

let cfg_finite_shape_work input c =
  let annotations = construction_length c.cfg_certificate_annotations in
  let coverage = construction_length c.cfg_certificate_coverage in
  let dimensions = construction_length c.cfg_certificate_dimensions in
  let projection = construction_length c.cfg_certificate_projection in
  let admitted =
    admission_list_work (fun a -> cfg_finite_value_admitted (fst a))
      c.cfg_certificate_annotations
  in
  let values_admitted =
    admission_list_work cfg_finite_value_admitted c.cfg_certificate_value_rows
  in
  (((&&)
     ((&&)
       ((&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&)
                 ((&&) (Nat.eqb (fst coverage) (fst annotations))
                   (Nat.eqb (fst dimensions) (fst annotations)))
                 (Nat.eqb (fst projection) (fst annotations)))
               (Nat.ltb c.cfg_certificate_entry (fst annotations)))
             (fst admitted))
           (cfg_finite_value_admitted input.cfg_input_region))
         (cfg_finite_value_admitted c.cfg_certificate_value_initial))
       (fst values_admitted))
     (local_machine_parameters_admitted input.cfg_input_parameters)),
  (add
    (add
      (add
        (add (add (add (snd annotations) (snd coverage)) (snd dimensions))
          (snd projection))
        (snd admitted))
      (snd values_admitted))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))))))

(** val memory_finite_shape_work :
    memory_finite_input -> memory_finite_certificate ->
    bool * Big_int_Z.big_int **)

let memory_finite_shape_work input c =
  let annotations = construction_length c.memory_certificate_annotations in
  let coverage = construction_length c.memory_certificate_coverage in
  let dimensions = construction_length c.memory_certificate_dimensions in
  let projection = construction_length c.memory_certificate_projection in
  let value_rows = construction_length c.memory_certificate_value_rows in
  let value_coverage = construction_length c.memory_certificate_value_coverage
  in
  let admitted =
    admission_list_work (fun a -> memory_finite_value_admitted (fst a))
      c.memory_certificate_annotations
  in
  let values_admitted =
    admission_list_work memory_finite_value_admitted
      c.memory_certificate_value_rows
  in
  (((&&)
     ((&&)
       ((&&)
         ((&&)
           ((&&)
             ((&&)
               ((&&)
                 ((&&)
                   ((&&) (Nat.eqb (fst coverage) (fst annotations))
                     (Nat.eqb (fst dimensions) (fst annotations)))
                   (Nat.eqb (fst projection) (fst annotations)))
                 (Nat.ltb c.memory_certificate_entry (fst annotations)))
               (Nat.eqb (fst value_coverage) (fst value_rows)))
             (Nat.ltb c.memory_certificate_value_entry (fst value_rows)))
           (fst admitted))
         (memory_finite_value_admitted input.memory_input_region))
       (fst values_admitted))
     (local_machine_parameters_admitted input.memory_input_parameters)),
  (add
    (add
      (add
        (add
          (add
            (add
              (add (add (snd annotations) (snd coverage)) (snd dimensions))
              (snd projection))
            (snd value_rows))
          (snd value_coverage))
        (snd admitted))
      (snd values_admitted))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))))))))))))))))))

(** val table_construction_units :
    array_construction_work -> Big_int_Z.big_int **)

let table_construction_units work =
  add (add work.construction_list_nodes work.construction_writes)
    work.construction_requested_slots

(** val finite_table_build_work :
    'a1 list -> 'a1 option array option * Big_int_Z.big_int **)

let finite_table_build_work xs =
  let mapped = construction_map (fun x -> Some x) xs in
  let built = count_array_of_list_work None (fst mapped) in
  ((fst built), (add (snd mapped) (table_construction_units (snd built))))

(** val invariant_array_of_lists_work :
    Big_int_Z.big_int -> 'a1 list -> Big_int_Z.big_int option list list ->
    'a1 immutable_invariant_arrays option * Big_int_Z.big_int **)

let invariant_array_of_lists_work entry annotations references =
  let na = construction_length annotations in
  let nr = construction_length references in
  if Nat.eqb (fst na) (fst nr)
  then let aa = finite_table_build_work annotations in
       let rr = finite_table_build_work references in
       ((match fst aa with
         | Some a ->
           (match fst rr with
            | Some r ->
              Some { invariant_array_entry = entry;
                invariant_array_annotations = a; invariant_array_coverage =
                r }
            | None -> None)
         | None -> None),
       (Big_int_Z.succ_big_int
       (add (add (add (snd na) (snd nr)) (snd aa)) (snd rr))))
  else (None, (Big_int_Z.succ_big_int (add (snd na) (snd nr))))

(** val translated_invariant_array_work :
    ('a1 -> 'a2) -> Big_int_Z.big_int -> 'a1 list -> Big_int_Z.big_int option
    list list -> 'a2 immutable_invariant_arrays option * Big_int_Z.big_int **)

let translated_invariant_array_work translate entry annotations references =
  let mapped = construction_map translate annotations in
  let arrays = invariant_array_of_lists_work entry (fst mapped) references in
  ((fst arrays), (add (snd mapped) (snd arrays)))

(** val cfg_finite_arrays_work :
    cfg_finite_certificate -> (order_value * collecting_finite_core)
    immutable_invariant_arrays option * Big_int_Z.big_int **)

let cfg_finite_arrays_work certificate =
  translated_invariant_array_work (fun a ->
    ((cfg_finite_value_meaning (fst a)), (snd a)))
    certificate.cfg_certificate_entry certificate.cfg_certificate_annotations
    certificate.cfg_certificate_coverage

(** val memory_finite_arrays_work :
    memory_finite_certificate ->
    (memory_cfg_annotation * collecting_finite_core)
    immutable_invariant_arrays option * Big_int_Z.big_int **)

let memory_finite_arrays_work certificate =
  translated_invariant_array_work (fun a ->
    ((memory_finite_value_meaning (fst a)), (snd a)))
    certificate.memory_certificate_entry
    certificate.memory_certificate_annotations
    certificate.memory_certificate_coverage

(** val memory_finite_value_arrays_work :
    memory_finite_certificate -> memory_cfg_annotation
    immutable_invariant_arrays option * Big_int_Z.big_int **)

let memory_finite_value_arrays_work certificate =
  translated_invariant_array_work memory_finite_value_meaning
    certificate.memory_certificate_value_entry
    certificate.memory_certificate_value_rows
    certificate.memory_certificate_value_coverage

(** val cfg_lr_shape_input : cfg_finite_input -> cfg_finite_input **)

let cfg_lr_shape_input input =
  { cfg_input_code = input.cfg_input_code; cfg_input_parameters =
    { local_machine_capacity =
    input.cfg_input_parameters.local_machine_capacity; local_machine_delay =
    { qnum = Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int } };
    cfg_input_exit = input.cfg_input_exit; cfg_input_region =
    input.cfg_input_region }

(** val memory_lr_shape_input : memory_finite_input -> memory_finite_input **)

let memory_lr_shape_input input =
  { memory_input_code = input.memory_input_code; memory_input_parameters =
    { local_machine_capacity =
    input.memory_input_parameters.local_machine_capacity;
    local_machine_delay = { qnum = Big_int_Z.zero_big_int; qden =
    Big_int_Z.unit_big_int } }; memory_input_exit = input.memory_input_exit;
    memory_input_region = input.memory_input_region;
    memory_input_address_budget = input.memory_input_address_budget }

type cfg_lr_wire_model = { cfg_lr_capacity : Big_int_Z.big_int;
                           cfg_lr_theta : q; cfg_lr_rho : q;
                           cfg_lr_region : cfg_finite_value }

type memory_lr_wire_model = { memory_lr_capacity : Big_int_Z.big_int;
                              memory_lr_theta : q; memory_lr_rho : q;
                              memory_lr_region : memory_finite_value;
                              memory_lr_budget : Big_int_Z.big_int }

(** val cfg_lr_read_model : cfg_lr_wire_model parser0 **)

let cfg_lr_read_model =
  pbind read_nat (fun capacity ->
    pbind read_q (fun theta ->
      pbind read_q (fun rho ->
        pbind cfg_read_value (fun region ->
          preturn { cfg_lr_capacity = capacity; cfg_lr_theta = theta;
            cfg_lr_rho = rho; cfg_lr_region = region }))))

(** val memory_lr_read_model : memory_lr_wire_model parser0 **)

let memory_lr_read_model =
  pbind read_nat (fun capacity ->
    pbind read_q (fun theta ->
      pbind read_q (fun rho ->
        pbind memory_read_value (fun region ->
          pbind read_nat (fun budget ->
            preturn { memory_lr_capacity = capacity; memory_lr_theta = theta;
              memory_lr_rho = rho; memory_lr_region = region;
              memory_lr_budget = budget })))))

(** val cfg_lr_decode_model :
    char list -> cfg_lr_wire_model numeric_input_result **)

let cfg_lr_decode_model =
  numeric_decode_document
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_lr_read_model

(** val memory_lr_decode_model :
    char list -> memory_lr_wire_model numeric_input_result **)

let memory_lr_decode_model =
  numeric_decode_document
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) memory_lr_read_model

(** val cfg_lr_model_body : cfg_lr_wire_model -> Big_int_Z.big_int list **)

let cfg_lr_model_body model =
  app ((Coq_Z.of_nat model.cfg_lr_capacity) :: [])
    (app (collecting_q_tokens model.cfg_lr_theta)
      (app (collecting_q_tokens model.cfg_lr_rho)
        (cfg_value_tokens model.cfg_lr_region)))

(** val memory_lr_model_body :
    memory_lr_wire_model -> Big_int_Z.big_int list **)

let memory_lr_model_body model =
  app ((Coq_Z.of_nat model.memory_lr_capacity) :: [])
    (app (collecting_q_tokens model.memory_lr_theta)
      (app (collecting_q_tokens model.memory_lr_rho)
        (app (memory_value_tokens model.memory_lr_region)
          ((Coq_Z.of_nat model.memory_lr_budget) :: []))))

(** val cfg_lr_model_tokens : cfg_lr_wire_model -> Big_int_Z.big_int list **)

let cfg_lr_model_tokens model =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: []))
    (cfg_lr_model_body model)

(** val memory_lr_model_tokens :
    memory_lr_wire_model -> Big_int_Z.big_int list **)

let memory_lr_model_tokens model =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (Big_int_Z.unit_big_int :: []))
    (memory_lr_model_body model)

(** val cfg_lr_admit_input :
    cfg_raw_program -> cfg_lr_wire_model -> (cfg_finite_input * (q * q))
    numeric_input_result **)

let cfg_lr_admit_input program model =
  if lr_parameters_validb model.cfg_lr_theta model.cfg_lr_rho { qnum =
       Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int }
  then (match cfg_admit_input program ({ local_machine_capacity =
                model.cfg_lr_capacity; local_machine_delay = { qnum =
                Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int } },
                model.cfg_lr_region) with
        | NumericInputDecoded input ->
          NumericInputDecoded (input, (model.cfg_lr_theta, model.cfg_lr_rho))
        | NumericInputInvalid -> NumericInputInvalid
        | NumericInputUnsupported -> NumericInputUnsupported)
  else NumericInputInvalid

(** val memory_lr_admit_input :
    cfg_raw_program -> memory_lr_wire_model ->
    (memory_finite_input * (q * q)) numeric_input_result **)

let memory_lr_admit_input program model =
  if lr_parameters_validb model.memory_lr_theta model.memory_lr_rho { qnum =
       Big_int_Z.unit_big_int; qden = Big_int_Z.unit_big_int }
  then (match memory_admit_input program (({ local_machine_capacity =
                model.memory_lr_capacity; local_machine_delay = { qnum =
                Big_int_Z.zero_big_int; qden = Big_int_Z.unit_big_int } },
                model.memory_lr_region), model.memory_lr_budget) with
        | NumericInputDecoded input ->
          NumericInputDecoded (input, (model.memory_lr_theta,
            model.memory_lr_rho))
        | NumericInputInvalid -> NumericInputInvalid
        | NumericInputUnsupported -> NumericInputUnsupported)
  else NumericInputInvalid

(** val cfg_lr_decode_inputs :
    char list -> char list -> (cfg_finite_input * (q * q))
    numeric_input_result **)

let cfg_lr_decode_inputs program_bytes model_bytes =
  match cfg_decode_program program_bytes with
  | NumericInputDecoded program ->
    (match cfg_lr_decode_model model_bytes with
     | NumericInputDecoded model -> cfg_lr_admit_input program model
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match cfg_lr_decode_model model_bytes with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val memory_lr_decode_inputs :
    char list -> char list -> (memory_finite_input * (q * q))
    numeric_input_result **)

let memory_lr_decode_inputs program_bytes model_bytes =
  match memory_decode_program program_bytes with
  | NumericInputDecoded program ->
    (match memory_lr_decode_model model_bytes with
     | NumericInputDecoded model -> memory_lr_admit_input program model
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match memory_lr_decode_model model_bytes with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val memory_source_decode_code :
    char list -> (Big_int_Z.big_int * memory_cfg_instruction) list
    numeric_input_result **)

let memory_source_decode_code source =
  match assembly_parse_source source with
  | NumericInputDecoded statements ->
    (match loop_source_symbols Big_int_Z.zero_big_int statements with
     | Some labels ->
       (match memory_source_code labels Big_int_Z.zero_big_int statements with
        | Some code -> NumericInputDecoded code
        | None -> NumericInputUnsupported)
     | None -> NumericInputInvalid)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported -> NumericInputUnsupported

(** val memory_source_exit :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int **)

let memory_source_exit code =
  Coq_Z.mul (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int)) (Coq_Z.of_nat (length code))

(** val memory_source_raw :
    (Big_int_Z.big_int * memory_cfg_instruction) list -> cfg_raw_program **)

let memory_source_raw code =
  { cfg_raw_exit = (memory_source_exit code); cfg_raw_frames =
    (map (fun item -> ((fst item), (memory_instruction_tokens (snd item))))
      code) }

(** val memory_source_decode_inputs :
    char list -> char list -> memory_finite_input numeric_input_result **)

let memory_source_decode_inputs source model =
  match memory_source_decode_code source with
  | NumericInputDecoded code ->
    (match memory_decode_model model with
     | NumericInputDecoded parameters ->
       memory_admit_input (memory_source_raw code) parameters
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match memory_decode_model model with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val memory_source_lr_decode_inputs :
    char list -> char list -> (memory_finite_input * (q * q))
    numeric_input_result **)

let memory_source_lr_decode_inputs source model =
  match memory_source_decode_code source with
  | NumericInputDecoded code ->
    (match memory_lr_decode_model model with
     | NumericInputDecoded parameters ->
       memory_lr_admit_input (memory_source_raw code) parameters
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match memory_lr_decode_model model with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

type 'a work_parser =
  Big_int_Z.big_int list -> ('a * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

(** val read_many_work :
    Big_int_Z.big_int -> 'a1 work_parser -> Big_int_Z.big_int list -> ('a1
    list * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let rec read_many_work n0 p input =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> ((Some ([], input)), (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))
    (fun k ->
    let local = p input in
    (match fst local with
     | Some p0 ->
       let (x, rest) = p0 in
       let tail = read_many_work k p rest in
       ((match fst tail with
         | Some p1 -> let (xs, last) = p1 in Some ((x :: xs), last)
         | None -> None),
       (Big_int_Z.succ_big_int (add (snd local) (snd tail))))
     | None -> (None, (Big_int_Z.succ_big_int (snd local)))))
    n0

(** val read_z_work : Big_int_Z.big_int work_parser **)

let read_z_work input =
  ((read_z input), (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))

(** val read_list_work :
    'a1 work_parser -> Big_int_Z.big_int list -> ('a1
    list * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let read_list_work p input =
  let header = read_size_with_work input in
  (match fst header with
   | Some p0 ->
     let (count, rest) = p0 in
     let body = read_many_work count p rest in
     ((fst body), (add (snd header) (snd body)))
   | None -> (None, (snd header)))

(** val pbind_work :
    'a1 work_parser -> ('a1 -> 'a2 work_parser) -> Big_int_Z.big_int list ->
    ('a2 * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let pbind_work p f input =
  let first = p input in
  (match fst first with
   | Some p0 ->
     let (value, rest) = p0 in
     let second = f value rest in
     ((fst second), (Big_int_Z.succ_big_int (add (snd first) (snd second))))
   | None -> (None, (Big_int_Z.succ_big_int (snd first))))

(** val preturn_work : 'a1 -> 'a1 work_parser **)

let preturn_work value input =
  ((Some (value, input)), (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))

(** val read_tag_work :
    (Big_int_Z.big_int -> 'a1 option) -> 'a1 work_parser **)

let read_tag_work classify = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| tag :: rest ->
  ((option_map (fun value -> (value, rest)) (classify tag)),
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val cfg_bool_classify : Big_int_Z.big_int -> bool option **)

let cfg_bool_classify tag =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> Some false)
    (fun p ->
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun _ -> None)
      (fun _ -> None)
      (fun _ -> Some true)
      p)
    (fun _ -> None)
    tag

(** val cfg_flag_classify : Big_int_Z.big_int -> bool option option **)

let cfg_flag_classify tag =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> Some (Some false))
    (fun p ->
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun _ -> None)
      (fun _ -> None)
      (fun _ -> Some (Some true))
      p)
    (fun p ->
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun _ -> None)
      (fun _ -> None)
      (fun _ -> Some None)
      p)
    tag

(** val cfg_reference_classify :
    Big_int_Z.big_int -> Big_int_Z.big_int option option **)

let cfg_reference_classify tag =
  if Coq_Z.eqb tag (Big_int_Z.minus_big_int Big_int_Z.unit_big_int)
  then Some None
  else if Coq_Z.leb Big_int_Z.zero_big_int tag
       then Some (Some (Coq_Z.to_nat tag))
       else None

(** val cfg_read_bool_work : bool work_parser **)

let cfg_read_bool_work =
  read_tag_work cfg_bool_classify

(** val cfg_read_flag_work : bool option work_parser **)

let cfg_read_flag_work =
  read_tag_work cfg_flag_classify

(** val cfg_read_reference_work : Big_int_Z.big_int option work_parser **)

let cfg_read_reference_work =
  read_tag_work cfg_reference_classify

(** val cfg_read_coverage_work :
    Big_int_Z.big_int list -> (Big_int_Z.big_int option list
    list * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let cfg_read_coverage_work =
  read_list_work (read_list_work cfg_read_reference_work)

(** val read_interval_work :
    Big_int_Z.big_int list -> (signed_interval * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_interval_work =
  pbind_work read_z_work (fun lower ->
    pbind_work read_z_work (fun upper ->
      preturn_work { interval_lower = lower; interval_upper = upper }))

(** val cfg_value_tail_work :
    Big_int_Z.big_int -> Big_int_Z.big_int list ->
    (cfg_finite_value * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let cfg_value_tail_work pc =
  pbind_work (read_list_work read_interval_work) (fun regs ->
    pbind_work cfg_read_bool_work (fun zero0 ->
      pbind_work cfg_read_flag_work (fun signed ->
        pbind_work cfg_read_flag_work (fun unsigned ->
          preturn_work { cfg_value_pc = pc; cfg_value_registers = regs;
            cfg_value_zero = zero0; cfg_value_signed = signed;
            cfg_value_unsigned = unsigned }))))

(** val cfg_read_value_work :
    Big_int_Z.big_int list -> (cfg_finite_value * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_value_work =
  pbind_work read_z_work cfg_value_tail_work

(** val register_find_work :
    Big_int_Z.big_int -> register_name list -> register_name
    option * Big_int_Z.big_int **)

let rec register_find_work tag = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| name :: rest ->
  if Coq_Z.eqb tag (Coq_Z.of_nat (register_tag name))
  then ((Some name), (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
  else let result = register_find_work tag rest in
       ((fst result), (Big_int_Z.succ_big_int (snd result)))

(** val read_register_work : register_name work_parser **)

let read_register_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| tag :: rest ->
  let result = register_find_work tag numeric_register_table in
  ((match fst result with
    | Some name -> Some (name, rest)
    | None -> None),
  (Big_int_Z.succ_big_int (snd result)))

(** val cfg_read_zpair_work :
    Big_int_Z.big_int list ->
    ((Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_zpair_work =
  pbind_work read_z_work (fun a ->
    pbind_work read_z_work (fun b -> preturn_work (a, b)))

(** val cfg_read_term_work :
    Big_int_Z.big_int list ->
    ((register_name * Big_int_Z.big_int) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_term_work =
  pbind_work read_register_work (fun r ->
    pbind_work read_z_work (fun c -> preturn_work (r, c)))

(** val read_nat_work : Big_int_Z.big_int work_parser **)

let read_nat_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| x :: rest ->
  ((if Coq_Z.leb Big_int_Z.zero_big_int x
    then Some ((Coq_Z.to_nat x), rest)
    else None), (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))

(** val read_q_work : q work_parser **)

let read_q_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| numerator :: l ->
  (match l with
   | [] ->
     (None, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       Big_int_Z.zero_big_int)))
   | denominator :: rest ->
     ((if Coq_Z.ltb Big_int_Z.zero_big_int denominator
       then Some ({ qnum = numerator; qden = (Coq_Z.to_pos denominator) },
              rest)
       else None), (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))

(** val read_cache_entry_work :
    Big_int_Z.big_int list ->
    ((Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_cache_entry_work =
  pbind_work read_z_work (fun address ->
    pbind_work read_nat_work (fun age -> preturn_work (address, age)))

(** val read_result_work :
    Big_int_Z.big_int list ->
    ((register_name * signed_interval) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_result_work =
  pbind_work read_register_work (fun name ->
    pbind_work read_interval_work (fun value -> preturn_work (name, value)))

(** val phase_classify : Big_int_Z.big_int -> machine_round_phase option **)

let phase_classify tag =
  (fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
    (fun _ -> Some RoundMissFI)
    (fun p ->
    (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> None)
        (fun _ -> None)
        (fun _ -> Some RoundMEM)
        p0)
      (fun p0 ->
      (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
        (fun _ -> None)
        (fun _ -> None)
        (fun _ -> Some RoundEX)
        p0)
      (fun _ -> Some RoundDI)
      p)
    (fun _ -> None)
    tag

(** val read_phase_work : machine_round_phase work_parser **)

let read_phase_work =
  read_tag_work phase_classify

(** val read_task_tail_work :
    Big_int_Z.big_int -> Big_int_Z.big_int list ->
    (collecting_finite_task * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_task_tail_work serial =
  pbind_work read_z_work (fun address ->
    pbind_work read_z_work (fun pc ->
      pbind_work read_phase_work (fun phase ->
        pbind_work (read_list_work read_interval_work) (fun operands ->
          pbind_work (read_list_work read_result_work) (fun results ->
            pbind_work (read_list_work read_cache_entry_work) (fun cache ->
              preturn_work { collecting_finite_task_occurrence =
                { occurrence_number = serial; occurrence_address = address };
                collecting_finite_task_sequential_pc = pc;
                collecting_finite_task_phase = phase;
                collecting_finite_task_operands = operands;
                collecting_finite_task_results = results;
                collecting_finite_task_cache = cache }))))))

(** val read_task_work :
    Big_int_Z.big_int list -> (collecting_finite_task * Big_int_Z.big_int
    list) option * Big_int_Z.big_int **)

let read_task_work =
  pbind_work read_nat_work read_task_tail_work

(** val read_slot_work : collecting_finite_slot work_parser **)

let read_slot_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| tag :: rest ->
  if Coq_Z.eqb tag Big_int_Z.zero_big_int
  then ((Some ((CollectingFiniteReusable RoundReady), rest)),
         (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         Big_int_Z.zero_big_int)))
  else if Coq_Z.eqb tag Big_int_Z.unit_big_int
       then ((Some ((CollectingFiniteReusable RoundOldDone), rest)),
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int)))
       else if Coq_Z.eqb tag (Big_int_Z.mult_int_big_int 2
                 Big_int_Z.unit_big_int)
            then let task = read_task_work rest in
                 ((option_map (fun result -> ((CollectingFiniteActive
                    (fst result)), (snd result))) (fst task)),
                 (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int)) (snd task)))
            else (None, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int)))

(** val read_core_tail_work :
    collecting_finite_registers -> Big_int_Z.big_int list ->
    (collecting_finite_core * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_core_tail_work registers =
  pbind_work read_z_work (fun pc ->
    pbind_work read_slot_work (fun first ->
      pbind_work read_slot_work (fun second ->
        pbind_work read_slot_work (fun third ->
          pbind_work read_nat_work (fun issue ->
            pbind_work read_nat_work (fun request ->
              pbind_work (read_list_work read_cache_entry_work) (fun cache ->
                preturn_work { collecting_finite_registers_state = registers;
                  collecting_finite_fetch_pc = pc;
                  collecting_finite_core_slots = { collecting_finite_slot0 =
                  first; collecting_finite_slot1 = second;
                  collecting_finite_slot2 = third };
                  collecting_finite_next_issue = issue;
                  collecting_finite_next_request = request;
                  collecting_finite_cache_state = cache })))))))

(** val read_core_work :
    Big_int_Z.big_int list -> (collecting_finite_core * Big_int_Z.big_int
    list) option * Big_int_Z.big_int **)

let read_core_work =
  pbind_work (read_list_work read_interval_work) read_core_tail_work

(** val read_flow_witness_work :
    Big_int_Z.big_int list -> (flow_witness * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_flow_witness_work =
  pbind_work (read_list_work read_nat_work) (fun columns ->
    pbind_work (read_list_work read_q_work) (fun primal ->
      pbind_work (read_list_work read_q_work) (fun potential ->
        pbind_work (read_list_work read_q_work) (fun lower ->
          pbind_work (read_list_work read_q_work) (fun upper ->
            pbind_work read_q_work (fun claimed ->
              preturn_work { flow_columns = columns; flow_primal = primal;
                flow_potential = potential; flow_lower = lower; flow_upper =
                upper; flow_claimed = claimed }))))))

(** val read_flow_edge_work :
    Big_int_Z.big_int list -> (flow_edge * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_flow_edge_work =
  pbind_work read_nat_work (fun source ->
    pbind_work read_nat_work (fun target ->
      pbind_work read_z_work (fun capacity ->
        pbind_work read_z_work (fun cost ->
          preturn_work { flow_source = source; flow_target = target;
            flow_capacity = capacity; flow_cost = cost }))))

(** val read_flow_graph_work :
    Big_int_Z.big_int list -> (flow_graph * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let read_flow_graph_work =
  pbind_work read_nat_work (fun vertices ->
    pbind_work read_nat_work (fun entry ->
      pbind_work read_nat_work (fun exit ->
        pbind_work (read_list_work read_flow_edge_work) (fun edges ->
          preturn_work { flow_vertices = vertices; flow_entry = entry;
            flow_exit = exit; flow_edges = edges }))))

(** val wire_words_work :
    char list -> char list -> char list list * Big_int_Z.big_int **)

let rec wire_words_work input current =
  match input with
  | [] ->
    (match current with
     | [] -> ([], (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
     | _ :: _ ->
       (((string_of_list_ascii (rev_append current [])) :: []),
         (Big_int_Z.succ_big_int
         (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) (length current)))))
  | c::rest ->
    if wire_space c
    then let result = wire_words_work rest [] in
         (match current with
          | [] -> ((fst result), (Big_int_Z.succ_big_int (snd result)))
          | _ :: _ ->
            (((string_of_list_ascii (rev_append current [])) :: (fst result)),
              (Big_int_Z.succ_big_int
              (add
                (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
                  (length current))
                (snd result)))))
    else let result = wire_words_work rest (c :: current) in
         ((fst result), (Big_int_Z.succ_big_int (snd result)))

(** val wire_integers_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    list -> Big_int_Z.big_int list option * Big_int_Z.big_int **)

let rec wire_integers_work convert = function
| [] -> ((Some []), (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| word :: rest ->
  let local = convert word in
  let tail = wire_integers_work convert rest in
  ((match fst local with
    | Some x -> (match fst tail with
                 | Some xs -> Some (x :: xs)
                 | None -> None)
    | None -> None),
  (Big_int_Z.succ_big_int (add (snd local) (snd tail))))

(** val wire_decode_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> Big_int_Z.big_int list option * Big_int_Z.big_int **)

let wire_decode_work convert input =
  let words = wire_words_work input [] in
  let integers = wire_integers_work convert (fst words) in
  ((fst integers), (add (snd words) (snd integers)))

(** val cfg_annotation_tail_work :
    cfg_finite_value -> Big_int_Z.big_int list ->
    ((cfg_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_annotation_tail_work value =
  pbind_work read_core_work (fun core -> preturn_work (value, core))

(** val cfg_read_annotation_work :
    Big_int_Z.big_int list ->
    ((cfg_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_annotation_work =
  pbind_work cfg_read_value_work cfg_annotation_tail_work

(** val cfg_read_certificate_work :
    Big_int_Z.big_int list -> (cfg_finite_certificate * Big_int_Z.big_int
    list) option * Big_int_Z.big_int **)

let cfg_read_certificate_work =
  pbind_work read_nat_work (fun entry ->
    pbind_work (read_list_work cfg_read_annotation_work) (fun annotations ->
      pbind_work cfg_read_coverage_work (fun coverage ->
        pbind_work (read_list_work (read_list_work read_nat_work))
          (fun dimensions ->
          pbind_work (read_list_work read_nat_work) (fun projection ->
            pbind_work cfg_read_value_work (fun value_initial ->
              pbind_work (read_list_work cfg_read_value_work)
                (fun value_rows ->
                pbind_work read_nat_work (fun value_entry ->
                  pbind_work cfg_read_coverage_work (fun value_coverage ->
                    pbind_work (read_list_work read_z_work) (fun sites ->
                      pbind_work (read_list_work cfg_read_term_work)
                        (fun terms ->
                        pbind_work (read_list_work cfg_read_zpair_work)
                          (fun offsets ->
                          pbind_work read_z_work (fun upper ->
                            pbind_work (read_list_work cfg_read_zpair_work)
                              (fun ranks ->
                              pbind_work read_z_work (fun rank_cap ->
                                pbind_work read_flow_graph_work (fun flow ->
                                  pbind_work read_flow_witness_work
                                    (fun lp ->
                                    preturn_work { cfg_certificate_entry =
                                      entry; cfg_certificate_annotations =
                                      annotations; cfg_certificate_coverage =
                                      coverage; cfg_certificate_dimensions =
                                      dimensions;
                                      cfg_certificate_projection =
                                      projection;
                                      cfg_certificate_value_initial =
                                      value_initial;
                                      cfg_certificate_value_rows =
                                      value_rows;
                                      cfg_certificate_value_entry =
                                      value_entry;
                                      cfg_certificate_value_coverage =
                                      value_coverage; cfg_certificate_sites =
                                      sites; cfg_certificate_terms = terms;
                                      cfg_certificate_offsets = offsets;
                                      cfg_certificate_upper = upper;
                                      cfg_certificate_ranks = ranks;
                                      cfg_certificate_rank_cap = rank_cap;
                                      cfg_certificate_flow = flow;
                                      cfg_certificate_lp = lp })))))))))))))))))

(** val memory_read_cell_work : word_cell work_parser **)

let memory_read_cell_work = function
| [] -> (None, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| tag :: rest ->
  ((fun fO fp fn z -> let s = Big_int_Z.sign_big_int z in
  if s = 0 then fO () else if s > 0 then fp z
  else fn (Big_int_Z.minus_big_int z))
     (fun _ -> ((Some (UninitializedWord, rest)), (Big_int_Z.succ_big_int
     (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
     (fun p ->
     (fun f2p1 f2p f1 p ->
  if Big_int_Z.le_big_int p Big_int_Z.unit_big_int then f1 () else
  let (q,r) = Big_int_Z.quomod_big_int p (Big_int_Z.big_int_of_int 2) in
  if Big_int_Z.eq_big_int r Big_int_Z.zero_big_int then f2p q else f2p1 q)
       (fun _ -> (None, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       Big_int_Z.zero_big_int))))
       (fun _ -> (None, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       Big_int_Z.zero_big_int))))
       (fun _ ->
       let parsed = read_interval_work rest in
       ((option_map (fun result -> ((InitializedWord (fst result)),
          (snd result))) (fst parsed)),
       (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         Big_int_Z.zero_big_int)) (snd parsed))))
       p)
     (fun _ -> (None, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
     Big_int_Z.zero_big_int))))
     tag)

(** val memory_read_value_tail_work :
    cfg_finite_value -> Big_int_Z.big_int list ->
    ((cfg_finite_value * word_cell list) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_read_value_tail_work value =
  pbind_work (read_list_work memory_read_cell_work) (fun rest ->
    preturn_work (value, rest))

(** val memory_read_value_work :
    Big_int_Z.big_int list -> ((cfg_finite_value * word_cell
    list) * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let memory_read_value_work =
  pbind_work cfg_read_value_work memory_read_value_tail_work

(** val memory_read_annotation_tail_work :
    memory_finite_value -> Big_int_Z.big_int list ->
    ((memory_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_read_annotation_tail_work value =
  pbind_work read_core_work (fun rest -> preturn_work (value, rest))

(** val memory_read_annotation_work :
    Big_int_Z.big_int list ->
    ((memory_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_read_annotation_work =
  pbind_work memory_read_value_work memory_read_annotation_tail_work

(** val memory_read_certificate_work :
    Big_int_Z.big_int list -> (memory_finite_certificate * Big_int_Z.big_int
    list) option * Big_int_Z.big_int **)

let memory_read_certificate_work =
  pbind_work read_nat_work (fun entry ->
    pbind_work (read_list_work memory_read_annotation_work)
      (fun annotations ->
      pbind_work cfg_read_coverage_work (fun coverage ->
        pbind_work (read_list_work (read_list_work read_nat_work))
          (fun dimensions ->
          pbind_work (read_list_work read_nat_work) (fun projection ->
            pbind_work read_nat_work (fun value_entry ->
              pbind_work (read_list_work memory_read_value_work)
                (fun value_rows ->
                pbind_work cfg_read_coverage_work (fun value_coverage ->
                  pbind_work (read_list_work read_z_work) (fun sites ->
                    pbind_work (read_list_work cfg_read_term_work)
                      (fun terms ->
                      pbind_work (read_list_work cfg_read_zpair_work)
                        (fun offsets ->
                        pbind_work read_z_work (fun upper ->
                          pbind_work (read_list_work cfg_read_zpair_work)
                            (fun ranks ->
                            pbind_work read_z_work (fun rank_cap ->
                              pbind_work read_flow_graph_work (fun flow ->
                                pbind_work read_flow_witness_work (fun lp ->
                                  preturn_work { memory_certificate_entry =
                                    entry; memory_certificate_annotations =
                                    annotations;
                                    memory_certificate_coverage = coverage;
                                    memory_certificate_dimensions =
                                    dimensions;
                                    memory_certificate_projection =
                                    projection;
                                    memory_certificate_value_entry =
                                    value_entry;
                                    memory_certificate_value_rows =
                                    value_rows;
                                    memory_certificate_value_coverage =
                                    value_coverage;
                                    memory_certificate_sites = sites;
                                    memory_certificate_terms = terms;
                                    memory_certificate_offsets = offsets;
                                    memory_certificate_upper = upper;
                                    memory_certificate_ranks = ranks;
                                    memory_certificate_rank_cap = rank_cap;
                                    memory_certificate_flow = flow;
                                    memory_certificate_lp = lp }))))))))))))))))

(** val document_tokens_work :
    Big_int_Z.big_int -> 'a1 work_parser -> Big_int_Z.big_int list -> 'a1
    numeric_input_result * Big_int_Z.big_int **)

let document_tokens_work magic read_body = function
| [] ->
  (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
| actual :: l ->
  (match l with
   | [] ->
     (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
   | version :: body ->
     if Coq_Z.eqb actual magic
     then if Coq_Z.eqb version Big_int_Z.unit_big_int
          then let parsed = read_body body in
               ((match fst parsed with
                 | Some p ->
                   let (value, l0) = p in
                   (match l0 with
                    | [] -> NumericInputDecoded value
                    | _ :: _ -> NumericInputInvalid)
                 | None -> NumericInputInvalid),
               (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
                 (snd parsed)))
          else (NumericInputUnsupported, (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 Big_int_Z.zero_big_int))))
     else (NumericInputInvalid, (Big_int_Z.succ_big_int
            (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
            Big_int_Z.zero_big_int)))))

(** val document_decode_work :
    Big_int_Z.big_int -> 'a1 work_parser -> (char list -> Big_int_Z.big_int
    option * Big_int_Z.big_int) -> char list -> 'a1
    numeric_input_result * Big_int_Z.big_int **)

let document_decode_work magic read_body convert input =
  let decoded = wire_decode_work convert input in
  (match fst decoded with
   | Some tokens ->
     let body = document_tokens_work magic read_body tokens in
     ((fst body), (Big_int_Z.succ_big_int (add (snd decoded) (snd body))))
   | None -> (NumericInputInvalid, (Big_int_Z.succ_big_int (snd decoded))))

(** val cfg_read_code_frame_work :
    Big_int_Z.big_int list -> ((Big_int_Z.big_int * Big_int_Z.big_int
    list) * Big_int_Z.big_int list) option * Big_int_Z.big_int **)

let cfg_read_code_frame_work =
  pbind_work read_z_work (fun address ->
    pbind_work (read_list_work read_z_work) (fun tokens ->
      preturn_work (address, tokens)))

(** val cfg_read_program_work :
    Big_int_Z.big_int list -> (cfg_raw_program * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_program_work =
  pbind_work read_z_work (fun exit ->
    pbind_work (read_list_work cfg_read_code_frame_work) (fun code ->
      preturn_work { cfg_raw_exit = exit; cfg_raw_frames = code }))

(** val cfg_read_model_work :
    Big_int_Z.big_int list ->
    ((local_machine_parameters * cfg_finite_value) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_model_work =
  pbind_work read_nat_work (fun capacity ->
    pbind_work read_q_work (fun delay ->
      pbind_work cfg_read_value_work (fun region ->
        preturn_work ({ local_machine_capacity = capacity;
          local_machine_delay = delay }, region))))

(** val memory_read_model_work :
    Big_int_Z.big_int list ->
    (((local_machine_parameters * (cfg_finite_value * word_cell
    list)) * Big_int_Z.big_int) * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_read_model_work =
  pbind_work read_nat_work (fun capacity ->
    pbind_work read_q_work (fun delay ->
      pbind_work memory_read_value_work (fun region ->
        pbind_work read_nat_work (fun budget ->
          preturn_work (({ local_machine_capacity = capacity;
            local_machine_delay = delay }, region), budget)))))

(** val cfg_lr_read_model_work :
    Big_int_Z.big_int list -> (cfg_lr_wire_model * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_lr_read_model_work =
  pbind_work read_nat_work (fun capacity ->
    pbind_work read_q_work (fun theta ->
      pbind_work read_q_work (fun rho ->
        pbind_work cfg_read_value_work (fun region ->
          preturn_work { cfg_lr_capacity = capacity; cfg_lr_theta = theta;
            cfg_lr_rho = rho; cfg_lr_region = region }))))

(** val memory_lr_read_model_work :
    Big_int_Z.big_int list -> (memory_lr_wire_model * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_lr_read_model_work =
  pbind_work read_nat_work (fun capacity ->
    pbind_work read_q_work (fun theta ->
      pbind_work read_q_work (fun rho ->
        pbind_work memory_read_value_work (fun region ->
          pbind_work read_nat_work (fun budget ->
            preturn_work { memory_lr_capacity = capacity; memory_lr_theta =
              theta; memory_lr_rho = rho; memory_lr_region = region;
              memory_lr_budget = budget })))))

(** val cfg_decode_program_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> cfg_raw_program numeric_input_result * Big_int_Z.big_int **)

let cfg_decode_program_work convert =
  document_decode_work (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_program_work
    convert

(** val memory_decode_program_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> cfg_raw_program numeric_input_result * Big_int_Z.big_int **)

let memory_decode_program_work convert =
  document_decode_work (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_program_work
    convert

(** val cfg_decode_model_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> (local_machine_parameters * cfg_finite_value)
    numeric_input_result * Big_int_Z.big_int **)

let cfg_decode_model_work convert =
  document_decode_work
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_read_model_work
    convert

(** val memory_decode_model_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> ((local_machine_parameters * (cfg_finite_value * word_cell
    list)) * Big_int_Z.big_int) numeric_input_result * Big_int_Z.big_int **)

let memory_decode_model_work convert =
  document_decode_work
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) memory_read_model_work
    convert

(** val cfg_lr_decode_model_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> cfg_lr_wire_model numeric_input_result * Big_int_Z.big_int **)

let cfg_lr_decode_model_work convert =
  document_decode_work
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) cfg_lr_read_model_work
    convert

(** val memory_lr_decode_model_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> memory_lr_wire_model numeric_input_result * Big_int_Z.big_int **)

let memory_lr_decode_model_work convert =
  document_decode_work
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) memory_lr_read_model_work
    convert

(** val memory_decode_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> memory_finite_input
    numeric_input_result * Big_int_Z.big_int **)

let memory_decode_inputs_work convert program_bytes model_bytes =
  let program = memory_decode_program_work convert program_bytes in
  let model = memory_decode_model_work convert model_bytes in
  ((match fst program with
    | NumericInputDecoded p ->
      (match fst model with
       | NumericInputDecoded m -> memory_admit_input p m
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst model with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (add (snd program) (snd model))))

(** val cfg_lr_decode_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> (cfg_finite_input * (q * q))
    numeric_input_result * Big_int_Z.big_int **)

let cfg_lr_decode_inputs_work convert program_bytes model_bytes =
  let program = cfg_decode_program_work convert program_bytes in
  let model = cfg_lr_decode_model_work convert model_bytes in
  ((match fst program with
    | NumericInputDecoded p ->
      (match fst model with
       | NumericInputDecoded m -> cfg_lr_admit_input p m
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst model with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (add (snd program) (snd model))))

(** val memory_lr_decode_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> (memory_finite_input * (q * q))
    numeric_input_result * Big_int_Z.big_int **)

let memory_lr_decode_inputs_work convert program_bytes model_bytes =
  let program = memory_decode_program_work convert program_bytes in
  let model = memory_lr_decode_model_work convert model_bytes in
  ((match fst program with
    | NumericInputDecoded p ->
      (match fst model with
       | NumericInputDecoded m -> memory_lr_admit_input p m
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst model with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (add (snd program) (snd model))))

(** val input_conversion_invocation :
    char list -> Big_int_Z.big_int option * Big_int_Z.big_int **)

let input_conversion_invocation word =
  ((wire_integer word), (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))

(** val cfg_source_code :
    char list -> (Big_int_Z.big_int * order_instruction) list
    numeric_input_result **)

let cfg_source_code source =
  match assembly_parse_source source with
  | NumericInputDecoded statements ->
    (match loop_source_symbols Big_int_Z.zero_big_int statements with
     | Some labels ->
       (match order_source_code labels Big_int_Z.zero_big_int statements with
        | Some code -> NumericInputDecoded code
        | None -> NumericInputUnsupported)
     | None -> NumericInputInvalid)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported -> NumericInputUnsupported

(** val cfg_source_exit :
    (Big_int_Z.big_int * order_instruction) list -> Big_int_Z.big_int **)

let cfg_source_exit code =
  Coq_Z.mul (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int)) (Coq_Z.of_nat (length code))

(** val cfg_source_raw :
    (Big_int_Z.big_int * order_instruction) list -> cfg_raw_program **)

let cfg_source_raw code =
  { cfg_raw_exit = (cfg_source_exit code); cfg_raw_frames =
    (map (fun item -> ((fst item), (cfg_instruction_tokens (snd item)))) code) }

(** val cfg_source_decode_inputs :
    char list -> char list -> cfg_finite_input numeric_input_result **)

let cfg_source_decode_inputs source model =
  match cfg_source_code source with
  | NumericInputDecoded code ->
    (match cfg_decode_model model with
     | NumericInputDecoded parameters ->
       cfg_admit_input (cfg_source_raw code) parameters
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match cfg_decode_model model with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val cfg_source_lr_decode_inputs :
    char list -> char list -> (cfg_finite_input * (q * q))
    numeric_input_result **)

let cfg_source_lr_decode_inputs source model =
  match cfg_source_code source with
  | NumericInputDecoded code ->
    (match cfg_lr_decode_model model with
     | NumericInputDecoded parameters ->
       cfg_lr_admit_input (cfg_source_raw code) parameters
     | NumericInputInvalid -> NumericInputInvalid
     | NumericInputUnsupported -> NumericInputUnsupported)
  | NumericInputInvalid -> NumericInputInvalid
  | NumericInputUnsupported ->
    (match cfg_lr_decode_model model with
     | NumericInputInvalid -> NumericInputInvalid
     | _ -> NumericInputUnsupported)

(** val cfg_source_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> cfg_finite_input numeric_input_result * Big_int_Z.big_int **)

let cfg_source_inputs_work convert source model =
  let code = cfg_source_code source in
  let decoded = cfg_decode_model_work convert model in
  ((match code with
    | NumericInputDecoded loaded ->
      (match fst decoded with
       | NumericInputDecoded parameters ->
         cfg_admit_input (cfg_source_raw loaded) parameters
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst decoded with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (snd decoded)))

(** val cfg_source_lr_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> (cfg_finite_input * (q * q))
    numeric_input_result * Big_int_Z.big_int **)

let cfg_source_lr_inputs_work convert source model =
  let code = cfg_source_code source in
  let decoded = cfg_lr_decode_model_work convert model in
  ((match code with
    | NumericInputDecoded loaded ->
      (match fst decoded with
       | NumericInputDecoded parameters ->
         cfg_lr_admit_input (cfg_source_raw loaded) parameters
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst decoded with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (snd decoded)))

(** val memory_source_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> memory_finite_input
    numeric_input_result * Big_int_Z.big_int **)

let memory_source_inputs_work convert source model =
  let code = memory_source_decode_code source in
  let decoded = memory_decode_model_work convert model in
  ((match code with
    | NumericInputDecoded loaded ->
      (match fst decoded with
       | NumericInputDecoded parameters ->
         memory_admit_input (memory_source_raw loaded) parameters
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst decoded with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (snd decoded)))

(** val memory_source_lr_inputs_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> (memory_finite_input * (q * q))
    numeric_input_result * Big_int_Z.big_int **)

let memory_source_lr_inputs_work convert source model =
  let code = memory_source_decode_code source in
  let decoded = memory_lr_decode_model_work convert model in
  ((match code with
    | NumericInputDecoded loaded ->
      (match fst decoded with
       | NumericInputDecoded parameters ->
         memory_lr_admit_input (memory_source_raw loaded) parameters
       | NumericInputInvalid -> NumericInputInvalid
       | NumericInputUnsupported -> NumericInputUnsupported)
    | NumericInputInvalid -> NumericInputInvalid
    | NumericInputUnsupported ->
      (match fst decoded with
       | NumericInputInvalid -> NumericInputInvalid
       | _ -> NumericInputUnsupported)),
  (Big_int_Z.succ_big_int (snd decoded)))

(** val wire_integer_list_equal_work :
    Big_int_Z.big_int list -> Big_int_Z.big_int list ->
    bool * Big_int_Z.big_int **)

let rec wire_integer_list_equal_work left right =
  match left with
  | [] ->
    (match right with
     | [] -> (true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
     | _ :: _ -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
  | x :: xs ->
    (match right with
     | [] -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
     | y :: ys ->
       if Coq_Z.eqb x y
       then let tail = wire_integer_list_equal_work xs ys in
            ((fst tail),
            (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int)) (snd tail)))
       else (false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int))))

(** val wire_bind_tokens_work :
    Big_int_Z.big_int list -> Big_int_Z.big_int list -> Big_int_Z.big_int
    list -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int **)

let wire_bind_tokens_work program model claimed_program claimed_model =
  let p = wire_integer_list_equal_work program claimed_program in
  if fst p
  then let m = wire_integer_list_equal_work model claimed_model in
       ((fst m), (Big_int_Z.succ_big_int (add (snd p) (snd m))))
  else (false, (Big_int_Z.succ_big_int (snd p)))

type cfg_bound_packet = { cfg_packet_program : Big_int_Z.big_int list;
                          cfg_packet_model : Big_int_Z.big_int list;
                          cfg_packet_certificate : cfg_finite_certificate }

(** val cfg_packet_body_tokens :
    cfg_bound_packet -> Big_int_Z.big_int list **)

let cfg_packet_body_tokens packet =
  app (collecting_list_tokens collecting_z_tokens packet.cfg_packet_program)
    (app (collecting_list_tokens collecting_z_tokens packet.cfg_packet_model)
      (cfg_certificate_body_tokens packet.cfg_packet_certificate))

(** val cfg_packet_tokens : cfg_bound_packet -> Big_int_Z.big_int list **)

let cfg_packet_tokens packet =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: ((Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int) :: ((Big_int_Z.minus_big_int
    (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: []))))
    (cfg_packet_body_tokens packet)

type memory_bound_packet = { memory_packet_program : Big_int_Z.big_int list;
                             memory_packet_model : Big_int_Z.big_int list;
                             memory_packet_certificate : memory_finite_certificate }

(** val memory_packet_body_tokens :
    memory_bound_packet -> Big_int_Z.big_int list **)

let memory_packet_body_tokens packet =
  app
    (collecting_list_tokens collecting_z_tokens packet.memory_packet_program)
    (app
      (collecting_list_tokens collecting_z_tokens packet.memory_packet_model)
      (memory_certificate_body_tokens packet.memory_packet_certificate))

(** val memory_packet_tokens :
    memory_bound_packet -> Big_int_Z.big_int list **)

let memory_packet_tokens packet =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: ((Big_int_Z.minus_big_int
    (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: []))))
    (memory_packet_body_tokens packet)

(** val bind_bytes_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> char list -> Big_int_Z.big_int list -> Big_int_Z.big_int list ->
    bool * Big_int_Z.big_int **)

let bind_bytes_work convert program model claimed_program claimed_model =
  let p = wire_decode_work convert program in
  let m = wire_decode_work convert model in
  let compared =
    match fst p with
    | Some ps ->
      (match fst m with
       | Some ms -> wire_bind_tokens_work ps ms claimed_program claimed_model
       | None -> (false, Big_int_Z.zero_big_int))
    | None -> (false, Big_int_Z.zero_big_int)
  in
  ((fst compared), (Big_int_Z.succ_big_int
  (add (add (snd p) (snd m)) (snd compared))))

(** val cfg_packet_bound_work :
    char list -> char list -> cfg_bound_packet -> bool * Big_int_Z.big_int **)

let cfg_packet_bound_work program model packet =
  bind_bytes_work input_conversion_invocation program model
    packet.cfg_packet_program packet.cfg_packet_model

(** val memory_packet_bound_work :
    char list -> char list -> memory_bound_packet -> bool * Big_int_Z.big_int **)

let memory_packet_bound_work program model packet =
  bind_bytes_work input_conversion_invocation program model
    packet.memory_packet_program packet.memory_packet_model

(** val source_binding_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) ->
    Big_int_Z.big_int list -> char list -> Big_int_Z.big_int list ->
    Big_int_Z.big_int list -> bool * Big_int_Z.big_int **)

let source_binding_work convert program model claimed_program claimed_model =
  let decoded = wire_decode_work convert model in
  (match fst decoded with
   | Some tokens ->
     let checked =
       wire_bind_tokens_work program tokens claimed_program claimed_model
     in
     ((fst checked), (Big_int_Z.succ_big_int
     (add (snd decoded) (snd checked))))
   | None -> (false, (Big_int_Z.succ_big_int (snd decoded))))

(** val cfg_source_binding_work :
    cfg_finite_input -> char list -> cfg_bound_packet ->
    bool * Big_int_Z.big_int **)

let cfg_source_binding_work input model packet =
  source_binding_work input_conversion_invocation
    (cfg_program_tokens input.cfg_input_exit input.cfg_input_code) model
    packet.cfg_packet_program packet.cfg_packet_model

(** val memory_source_binding_work :
    memory_finite_input -> char list -> memory_bound_packet ->
    bool * Big_int_Z.big_int **)

let memory_source_binding_work input model packet =
  source_binding_work input_conversion_invocation
    (memory_program_tokens input.memory_input_exit input.memory_input_code)
    model packet.memory_packet_program packet.memory_packet_model

(** val labelled_flow_edge_work :
    ('a1 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 ->
    Big_int_Z.big_int -> bool * Big_int_Z.big_int **)

let labelled_flow_edge_work charge edges project source target label dimension =
  match invariant_array_lookup edges dimension with
  | Some edge ->
    (((&&)
       ((&&) (Nat.eqb edge.flow_source (project source))
         (Nat.eqb edge.flow_target (project target)))
       (qle_bool (charge label) (inject_Z edge.flow_cost))),
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))))
  | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))

(** val labelled_flow_outputs_work :
    ('a2 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> ('a1 * 'a2) list ->
    Big_int_Z.big_int option list -> Big_int_Z.big_int list ->
    bool * Big_int_Z.big_int **)

let rec labelled_flow_outputs_work charge edges project source outputs refs dimensions =
  match outputs with
  | [] ->
    (match refs with
     | [] ->
       (match dimensions with
        | [] -> (true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
        | _ :: _ -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
     | _ :: _ -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
  | output :: rest ->
    (match refs with
     | [] -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
     | o :: targets ->
       (match o with
        | Some target ->
          (match dimensions with
           | [] -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
           | dimension :: dims ->
             let head =
               labelled_flow_edge_work charge edges project source target
                 (snd output) dimension
             in
             if fst head
             then let tail =
                    labelled_flow_outputs_work charge edges project source
                      rest targets dims
                  in
                  ((fst tail), (Big_int_Z.succ_big_int
                  (add (snd head) (snd tail))))
             else (false, (Big_int_Z.succ_big_int (snd head))))
        | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))

(** val timing_row_work :
    ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
    invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> Big_int_Z.big_int ->
    bool * Big_int_Z.big_int **)

let timing_row_work successors terminal0 charge evidence edges project exit dimensions source =
  match bounded_annotation evidence source with
  | Some a ->
    (match evidence.coverage_at source with
     | Some refs ->
       (match dimensions source with
        | Some dims ->
          (match successors a with
           | Some outputs ->
             let checked =
               labelled_flow_outputs_work charge edges project source outputs
                 refs dims
             in
             (((&&)
                (if terminal0 a then Nat.eqb (project source) exit else true)
                (fst checked)),
             (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int)))))))) (snd checked)))
           | None ->
             (false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int))))))
        | None ->
          (false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
            (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
     | None ->
       (false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
  | None ->
    (false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))

(** val timing_rows_work :
    ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
    invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> Big_int_Z.big_int list ->
    bool * Big_int_Z.big_int **)

let timing_rows_work successors terminal0 charge evidence edges project exit dimensions indices =
  count_list_check_work
    (timing_row_work successors terminal0 charge evidence edges project exit
      dimensions)
    indices

(** val timing_edge_detailed :
    ('a1 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 ->
    Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let timing_edge_detailed charge edges project source target label dimension =
  match invariant_array_lookup edges dimension with
  | Some edge ->
    ((((&&)
        ((&&) (Nat.eqb edge.flow_source (project source))
          (Nat.eqb edge.flow_target (project target)))
        (qle_bool (charge label) (inject_Z edge.flow_cost))),
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))),
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
  | None ->
    ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
      Big_int_Z.zero_big_int)

(** val timing_outputs_detailed :
    ('a2 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> ('a1 * 'a2) list ->
    Big_int_Z.big_int option list -> Big_int_Z.big_int list ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let rec timing_outputs_detailed charge edges project source outputs refs dimensions =
  match outputs with
  | [] ->
    (match refs with
     | [] ->
       (match dimensions with
        | [] ->
          ((true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
            Big_int_Z.zero_big_int)
        | _ :: _ ->
          ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
            Big_int_Z.zero_big_int))
     | _ :: _ ->
       ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
         Big_int_Z.zero_big_int))
  | output :: rest ->
    (match refs with
     | [] ->
       ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
         Big_int_Z.zero_big_int)
     | o :: targets ->
       (match o with
        | Some target ->
          (match dimensions with
           | [] ->
             ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
               Big_int_Z.zero_big_int)
           | dimension :: dims ->
             let head =
               timing_edge_detailed charge edges project source target
                 (snd output) dimension
             in
             if fst (fst head)
             then let tail =
                    timing_outputs_detailed charge edges project source rest
                      targets dims
                  in
                  (((fst (fst tail)), (Big_int_Z.succ_big_int
                  (add (snd (fst head)) (snd (fst tail))))),
                  (add (snd head) (snd tail)))
             else ((false, (Big_int_Z.succ_big_int (snd (fst head)))),
                    (snd head)))
        | None ->
          ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
            Big_int_Z.zero_big_int)))

(** val timing_row_detailed :
    ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
    invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> Big_int_Z.big_int ->
    (bool * Big_int_Z.big_int) * timing_operation_work **)

let timing_row_detailed successors terminal0 charge evidence edges project exit dimensions source =
  match bounded_annotation evidence source with
  | Some a ->
    (match evidence.coverage_at source with
     | Some refs ->
       (match dimensions source with
        | Some dims ->
          (match successors a with
           | Some outputs ->
             let checked =
               timing_outputs_detailed charge edges project source outputs
                 refs dims
             in
             ((((&&)
                 (if terminal0 a then Nat.eqb (project source) exit else true)
                 (fst (fst checked))),
             (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int)))))))) (snd (fst checked)))),
             { timing_successors = (Big_int_Z.succ_big_int
             Big_int_Z.zero_big_int); timing_terminals =
             (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
             timing_charges = (snd checked) })
           | None ->
             ((false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
               Big_int_Z.zero_big_int))))), { timing_successors =
               (Big_int_Z.succ_big_int Big_int_Z.zero_big_int);
               timing_terminals = Big_int_Z.zero_big_int; timing_charges =
               Big_int_Z.zero_big_int }))
        | None ->
          ((false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
            (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))),
            timing_operation_zero))
     | None ->
       ((false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
         (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))),
         timing_operation_zero))
  | None ->
    ((false, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))),
      timing_operation_zero)

(** val timing_rows_detailed :
    ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
    invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> Big_int_Z.big_int list ->
    (bool * Big_int_Z.big_int) * timing_operation_work **)

let rec timing_rows_detailed successors terminal0 charge evidence edges project exit dimensions = function
| [] ->
  ((true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
    timing_operation_zero)
| source :: rest ->
  let head =
    timing_row_detailed successors terminal0 charge evidence edges project
      exit dimensions source
  in
  if fst (fst head)
  then let tail =
         timing_rows_detailed successors terminal0 charge evidence edges
           project exit dimensions rest
       in
       (((fst (fst tail)), (Big_int_Z.succ_big_int
       (add (snd (fst head)) (snd (fst tail))))),
       (timing_operation_add (snd head) (snd tail)))
  else ((false, (Big_int_Z.succ_big_int (snd (fst head)))), (snd head))

(** val order_potential_row_work :
    (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
    bool) -> (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int
    -> Big_int_Z.big_int) -> order_value -> bool * Big_int_Z.big_int **)

let order_potential_row_work program site terms offset a =
  let nonnegative =
    Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add (affine_lower terms a.order_value_core.value_registers)
        (offset a.order_value_core.value_pc))
  in
  (match program a.order_value_core.value_pc with
   | Some ins ->
     (match order_effects terms a ins with
      | Some effects ->
        let (valid, work) =
          count_list_check_work (fun e ->
            ((Coq_Z.leb
               (Coq_Z.add (Coq_Z.add (fst e) (offset (snd e)))
                 (indexed_charge site a.order_value_core.value_pc))
               (offset a.order_value_core.value_pc)),
            (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) effects
        in
        (((&&) nonnegative valid), (Big_int_Z.succ_big_int work))
      | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
   | None -> (nonnegative, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val order_potential_rows_work :
    (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
    bool) -> (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int
    -> Big_int_Z.big_int) -> order_value list -> bool * Big_int_Z.big_int **)

let order_potential_rows_work program site terms offset rows =
  count_list_check_work (order_potential_row_work program site terms offset)
    rows

(** val order_progress_row_work :
    (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
    bool) -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> Big_int_Z.big_int ->
    order_value -> bool * Big_int_Z.big_int **)

let order_progress_row_work program site rank cap a =
  let pc = a.order_value_core.value_pc in
  let bounded =
    (&&) (Coq_Z.leb Big_int_Z.zero_big_int (rank pc))
      (Coq_Z.leb (rank pc) cap)
  in
  if site pc
  then (bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
  else (match program pc with
        | Some _ ->
          (match order_successors program a with
           | Some outputs ->
             let (valid, work) =
               count_list_check_work (fun b ->
                 ((Coq_Z.ltb (rank b.order_value_core.value_pc) (rank pc)),
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) outputs
             in
             (((&&) bounded valid), (Big_int_Z.succ_big_int work))
           | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
        | None -> (bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val order_progress_work :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value list -> (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> bool * Big_int_Z.big_int **)

let order_progress_work program exit rows site rank cap =
  let (valid, work) =
    count_list_check_work (order_progress_row_work program site rank cap) rows
  in
  (((&&)
     ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
       (match program exit with
        | Some _ -> false
        | None -> true))
     valid),
  work)

(** val order_potential_work :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    order_value list -> (Big_int_Z.big_int -> bool) ->
    (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> Big_int_Z.big_int -> bool * Big_int_Z.big_int **)

let order_potential_work program initial rows site terms offset upper =
  let (valid, work) = order_potential_rows_work program site terms offset rows
  in
  (((&&)
     ((&&) (affine_valid terms)
       (Coq_Z.leb
         (Coq_Z.add
           (affine_upper terms initial.order_value_core.value_registers)
           (offset initial.order_value_core.value_pc))
         upper))
     valid),
  work)

(** val cfg_timing_rows_work :
    cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
    -> flow_edge option array -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) -> Big_int_Z.big_int
    list -> bool * Big_int_Z.big_int **)

let cfg_timing_rows_work p evidence delay g edges project dimensions indices =
  timing_rows_work (cfg_local_timing_successors p) (cfg_local_terminal p)
    (local_round_charge delay) evidence edges project g.flow_exit dimensions
    indices

(** val memory_timing_rows_work :
    memory_local_problem -> memory_annotation invariant_evidence -> q ->
    flow_graph -> flow_edge option array -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> (Big_int_Z.big_int -> Big_int_Z.big_int list
    option) -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int **)

let memory_timing_rows_work p evidence delay g edges project dimensions indices =
  timing_rows_work (memory_local_timing_successors p)
    (memory_local_terminal p) (local_round_charge delay) evidence edges
    project g.flow_exit dimensions indices

type cfg_component =
| CfgInput
| CfgShape
| CfgAllocation
| CfgInitial
| CfgInvariant
| CfgValueInvariant
| CfgPotential
| CfgProgress
| CfgTiming
| CfgCapacity
| CfgLP
| CfgDocumentLimit
| CfgWorkLimit
| CfgIdentity
| CfgEncoding

type cfg_component_result =
| CfgComponentValid
| CfgComponentInvalid of cfg_component
| CfgComponentUnknown of cfg_component

(** val cfg_component_bool : cfg_component_result -> bool **)

let cfg_component_bool = function
| CfgComponentValid -> true
| _ -> false

(** val cfg_invariant_result :
    cfg_component -> invariant_result -> cfg_component_result **)

let cfg_invariant_result part = function
| InvariantValid -> CfgComponentValid
| InvariantInvalid -> CfgComponentInvalid part
| InvariantUnsupported -> CfgComponentUnknown part

(** val cfg_count_result_detailed :
    order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
    Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (cfg_component_result * Big_int_Z.big_int) * invariant_local_work **)

let cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap =
  let site = indexed_site sites in
  let offset = indexed_offset offsets in
  let rank = indexed_offset ranks in
  if Nat.eqb (length rows) (length refs)
  then (match fst (invariant_array_of_lists_work entry rows refs) with
        | Some arrays ->
          let invariant =
            invariant_array_detailed (order_indexed_ops program exit initial)
              () arrays
          in
          ((match fst invariant with
            | InvariantValid ->
              let potential =
                order_potential_work program initial rows site terms offset
                  upper
              in
              if fst potential
              then let progress =
                     order_progress_work program exit rows site rank cap
                   in
                   ((if fst progress
                     then CfgComponentValid
                     else CfgComponentInvalid CfgProgress),
                   (add (snd potential) (snd progress)))
              else ((CfgComponentInvalid CfgPotential), (snd potential))
            | InvariantInvalid ->
              ((CfgComponentInvalid CfgValueInvariant),
                Big_int_Z.zero_big_int)
            | InvariantUnsupported ->
              ((CfgComponentUnknown CfgValueInvariant),
                Big_int_Z.zero_big_int)),
          (snd invariant))
        | None ->
          (((CfgComponentUnknown CfgAllocation), Big_int_Z.zero_big_int),
            local_work_zero))
  else (((CfgComponentInvalid CfgValueInvariant), Big_int_Z.zero_big_int),
         local_work_zero)

(** val cfg_count_result_work :
    order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
    Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    cfg_component_result * Big_int_Z.big_int **)

let cfg_count_result_work program exit initial rows entry refs sites terms offsets upper ranks cap =
  fst
    (cfg_count_result_detailed program exit initial rows entry refs sites
      terms offsets upper ranks cap)

(** val cfg_count_result :
    order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
    Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    cfg_component_result **)

let cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap =
  fst
    (cfg_count_result_work program exit initial rows entry refs sites terms
      offsets upper ranks cap)

(** val cfg_timing_result_work :
    cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
    -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> cfg_component_result * Big_int_Z.big_int **)

let cfg_timing_result_work p evidence delay graph project dimensions =
  match labelled_flow_edges graph with
  | Some edges ->
    if Nat.eqb (project evidence.entry_reference) graph.flow_entry
    then let rows =
           cfg_timing_rows_work p evidence delay graph edges project
             dimensions (seq Big_int_Z.zero_big_int evidence.annotation_count)
         in
         ((if fst rows
           then CfgComponentValid
           else CfgComponentInvalid CfgTiming),
         (Big_int_Z.succ_big_int (snd rows)))
    else ((CfgComponentInvalid CfgTiming), (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int))
  | None ->
    ((CfgComponentUnknown CfgAllocation), (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))

(** val cfg_timing_result :
    cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
    -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> cfg_component_result **)

let cfg_timing_result p evidence delay graph project dimensions =
  fst (cfg_timing_result_work p evidence delay graph project dimensions)

(** val cfg_lp_result_work :
    flow_graph -> flow_witness -> cfg_component_result * flow_check_work **)

let cfg_lp_result_work graph witness =
  let (result, work) = flow_complete_check_work graph witness in
  ((match result with
    | FlowCheckedValid -> CfgComponentValid
    | FlowCheckedInvalid -> CfgComponentInvalid CfgLP
    | FlowCheckedAllocation -> CfgComponentUnknown CfgAllocation),
  work)

(** val cfg_lp_result : flow_graph -> flow_witness -> cfg_component_result **)

let cfg_lp_result graph witness =
  fst (cfg_lp_result_work graph witness)

(** val memory_potential_row_work :
    memory_cfg_problem -> (Big_int_Z.big_int -> bool) ->
    (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> (order_value * finite_word_memory) ->
    bool * Big_int_Z.big_int **)

let memory_potential_row_work p site terms offset a =
  let nonnegative =
    Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add
        (affine_lower terms (fst a).order_value_core.value_registers)
        (offset (fst a).order_value_core.value_pc))
  in
  (match memory_affine_effects p terms a with
   | Some effects ->
     let (valid, work) =
       count_list_check_work (fun e ->
         ((Coq_Z.leb
            (Coq_Z.add (Coq_Z.add (fst e) (offset (snd e)))
              (indexed_charge site (fst a).order_value_core.value_pc))
            (offset (fst a).order_value_core.value_pc)),
         (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) effects
     in
     (((&&) nonnegative valid), (Big_int_Z.succ_big_int work))
   | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val memory_progress_row_work :
    memory_cfg_problem -> (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int
    -> Big_int_Z.big_int) -> Big_int_Z.big_int ->
    (order_value * finite_word_memory) -> bool * Big_int_Z.big_int **)

let memory_progress_row_work p site rank cap a =
  let pc = (fst a).order_value_core.value_pc in
  let bounded =
    (&&) (Coq_Z.leb Big_int_Z.zero_big_int (rank pc))
      (Coq_Z.leb (rank pc) cap)
  in
  if site pc
  then (bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
  else (match memory_cfg_outputs p a with
        | Some outputs ->
          let (valid, work) =
            count_list_check_work (fun b ->
              ((Coq_Z.ltb (rank (fst b).order_value_core.value_pc) (rank pc)),
              (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))) outputs
          in
          (((&&) bounded valid), (Big_int_Z.succ_big_int work))
        | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val memory_count_index_work :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (memory_cfg_annotation -> bool * Big_int_Z.big_int) -> Big_int_Z.big_int
    -> bool * Big_int_Z.big_int **)

let memory_count_index_work p evidence check i =
  match bounded_annotation evidence i with
  | Some a ->
    let result = check a in
    (((&&) (memory_cfg_admitted p a) (fst result)), (Big_int_Z.succ_big_int
    (snd result)))
  | None -> (false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))

(** val memory_count_rows_work :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (memory_cfg_annotation -> bool * Big_int_Z.big_int) ->
    bool * Big_int_Z.big_int **)

let memory_count_rows_work p evidence check =
  count_list_check_work (memory_count_index_work p evidence check)
    (seq Big_int_Z.zero_big_int evidence.annotation_count)

(** val memory_potential_work :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> bool) -> (register_name * Big_int_Z.big_int) list
    -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> Big_int_Z.big_int ->
    bool * Big_int_Z.big_int **)

let memory_potential_work p evidence site terms offset upper =
  let result =
    memory_count_rows_work p evidence
      (memory_potential_row_work p site terms offset)
  in
  (((&&)
     ((&&) (affine_valid terms)
       (Coq_Z.leb
         (Coq_Z.add
           (affine_upper terms
             (fst p.memory_cfg_entry).order_value_core.value_registers)
           (offset (fst p.memory_cfg_entry).order_value_core.value_pc))
         upper))
     (fst result)),
  (snd result))

(** val memory_progress_work :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int -> Big_int_Z.big_int)
    -> Big_int_Z.big_int -> bool * Big_int_Z.big_int **)

let memory_progress_work p evidence site rank cap =
  let result =
    memory_count_rows_work p evidence
      (memory_progress_row_work p site rank cap)
  in
  (((&&)
     ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
       (match p.memory_cfg_image p.memory_cfg_exit with
        | Some _ -> false
        | None -> true))
     (fst result)),
  (snd result))

(** val memory_count_result_detailed :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (cfg_component_result * Big_int_Z.big_int) * invariant_local_work **)

let memory_count_result_detailed p evidence sites terms offsets upper ranks cap =
  let site = indexed_site sites in
  let offset = indexed_offset offsets in
  let rank = indexed_offset ranks in
  let invariant = invariant_detailed (memory_cfg_ops p) () evidence in
  ((match fst invariant with
    | InvariantValid ->
      let potential = memory_potential_work p evidence site terms offset upper
      in
      if fst potential
      then let progress = memory_progress_work p evidence site rank cap in
           ((if fst progress
             then CfgComponentValid
             else CfgComponentInvalid CfgProgress),
           (add (snd potential) (snd progress)))
      else ((CfgComponentInvalid CfgPotential), (snd potential))
    | InvariantInvalid ->
      ((CfgComponentInvalid CfgValueInvariant), Big_int_Z.zero_big_int)
    | InvariantUnsupported ->
      ((CfgComponentUnknown CfgValueInvariant), Big_int_Z.zero_big_int)),
  (snd invariant))

(** val memory_count_result_work :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    cfg_component_result * Big_int_Z.big_int **)

let memory_count_result_work p evidence sites terms offsets upper ranks cap =
  fst
    (memory_count_result_detailed p evidence sites terms offsets upper ranks
      cap)

(** val memory_count_result :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    cfg_component_result **)

let memory_count_result p evidence sites terms offsets upper ranks cap =
  fst
    (memory_count_result_work p evidence sites terms offsets upper ranks cap)

(** val memory_timing_result_work :
    memory_local_problem -> memory_annotation invariant_evidence -> q ->
    flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * Big_int_Z.big_int **)

let memory_timing_result_work p evidence delay graph project dimensions =
  match labelled_flow_edges graph with
  | Some edges ->
    if Nat.eqb (project evidence.entry_reference) graph.flow_entry
    then let rows =
           memory_timing_rows_work p evidence delay graph edges project
             dimensions (seq Big_int_Z.zero_big_int evidence.annotation_count)
         in
         ((if fst rows
           then CfgComponentValid
           else CfgComponentInvalid CfgTiming),
         (Big_int_Z.succ_big_int (snd rows)))
    else ((CfgComponentInvalid CfgTiming), (Big_int_Z.succ_big_int
           Big_int_Z.zero_big_int))
  | None ->
    ((CfgComponentUnknown CfgAllocation), (Big_int_Z.succ_big_int
      Big_int_Z.zero_big_int))

(** val memory_timing_result :
    memory_local_problem -> memory_annotation invariant_evidence -> q ->
    flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result **)

let memory_timing_result p evidence delay graph project dimensions =
  fst (memory_timing_result_work p evidence delay graph project dimensions)

(** val memory_diagnostic_problem :
    memory_finite_input -> memory_local_problem **)

let memory_diagnostic_problem input =
  let region = fst input.memory_input_region in
  memory_input_problem input.memory_input_code (memory_finite_model input)
    input.memory_input_exit region.cfg_value_registers region.cfg_value_pc
    region.cfg_value_zero region.cfg_value_signed region.cfg_value_unsigned
    (snd input.memory_input_region) input.memory_input_address_budget

(** val memory_diagnostic_prepared_detailed :
    memory_finite_input -> memory_finite_certificate -> memory_annotation
    invariant_evidence -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) ->
    cfg_component_result * invariant_local_work **)

let memory_diagnostic_prepared_detailed input certificate evidence values project dimensions =
  let p = memory_diagnostic_problem input in
  if memory_code_supported input.memory_input_code
  then if (&&)
            (collecting_finite_registers_admitb
              (fst input.memory_input_region).cfg_value_registers)
            (Coq_Z.eqb p.memory_local_exit
              p.memory_local_program.memory_cfg_exit)
       then let invariant =
              invariant_detailed (memory_local_interface p) () evidence
            in
            ((match fst invariant with
              | InvariantValid ->
                (match memory_timing_result p evidence
                         input.memory_input_parameters.local_machine_delay
                         certificate.memory_certificate_flow project
                         dimensions with
                 | CfgComponentValid ->
                   (match memory_count_result p.memory_local_program values
                            certificate.memory_certificate_sites
                            certificate.memory_certificate_terms
                            certificate.memory_certificate_offsets
                            certificate.memory_certificate_upper
                            certificate.memory_certificate_ranks
                            certificate.memory_certificate_rank_cap with
                    | CfgComponentValid ->
                      if cfg_flow_capacities_ok
                           certificate.memory_certificate_flow
                           certificate.memory_certificate_upper
                           certificate.memory_certificate_rank_cap
                      then cfg_lp_result certificate.memory_certificate_flow
                             certificate.memory_certificate_lp
                      else CfgComponentInvalid CfgCapacity
                    | x -> x)
                 | x -> x)
              | InvariantInvalid -> CfgComponentInvalid CfgInvariant
              | InvariantUnsupported -> CfgComponentUnknown CfgInvariant),
            (snd invariant))
       else ((CfgComponentInvalid CfgInitial), local_work_zero)
  else ((CfgComponentUnknown CfgInput), local_work_zero)

(** val memory_diagnostic_prepared :
    memory_finite_input -> memory_finite_certificate -> memory_annotation
    invariant_evidence -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> cfg_component_result **)

let memory_diagnostic_prepared input certificate evidence values project dimensions =
  fst
    (memory_diagnostic_prepared_detailed input certificate evidence values
      project dimensions)

type memory_result =
| MemoryAccepted of q
| MemoryInvalidEvidence of cfg_component
| MemoryUnknown of cfg_component

(** val memory_diagnostic_finite :
    memory_finite_input -> memory_finite_certificate -> memory_result **)

let memory_diagnostic_finite input certificate =
  if fst (memory_finite_shape_work input certificate)
  then (match fst (memory_finite_arrays_work certificate) with
        | Some arrays ->
          (match fst (memory_finite_value_arrays_work certificate) with
           | Some values ->
             (match fst
                      (finite_table_build_work
                        certificate.memory_certificate_projection) with
              | Some project ->
                (match fst
                         (finite_table_build_work
                           certificate.memory_certificate_dimensions) with
                 | Some dimensions ->
                   (match memory_diagnostic_prepared input certificate
                            (invariant_array_evidence arrays)
                            (invariant_array_evidence values)
                            (finite_table_value Big_int_Z.zero_big_int
                              project)
                            (finite_table_lookup dimensions) with
                    | CfgComponentValid ->
                      MemoryAccepted
                        certificate.memory_certificate_lp.flow_claimed
                    | CfgComponentInvalid part -> MemoryInvalidEvidence part
                    | CfgComponentUnknown part -> MemoryUnknown part)
                 | None -> MemoryUnknown CfgAllocation)
              | None -> MemoryUnknown CfgAllocation)
           | None -> MemoryUnknown CfgAllocation)
        | None -> MemoryUnknown CfgAllocation)
  else MemoryInvalidEvidence CfgShape

(** val timing_result_detailed :
    ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
    invariant_evidence -> flow_graph -> (Big_int_Z.big_int ->
    Big_int_Z.big_int) -> (Big_int_Z.big_int -> Big_int_Z.big_int list
    option) ->
    ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work **)

let timing_result_detailed successors terminal0 charge evidence graph project dimensions =
  let built = finite_table_build_work graph.flow_edges in
  (match fst built with
   | Some edges ->
     if Nat.eqb (project evidence.entry_reference) graph.flow_entry
     then let indices =
            flow_vertex_indices Big_int_Z.zero_big_int
              evidence.annotation_count
          in
          let rows =
            timing_rows_detailed successors terminal0 charge evidence edges
              project graph.flow_exit dimensions (fst indices)
          in
          ((((if fst (fst rows)
              then CfgComponentValid
              else CfgComponentInvalid CfgTiming),
          (Big_int_Z.succ_big_int (snd (fst rows)))),
          (add (snd built) (snd indices))), (snd rows))
     else ((((CfgComponentInvalid CfgTiming), (Big_int_Z.succ_big_int
            Big_int_Z.zero_big_int)), (snd built)), timing_operation_zero)
   | None ->
     ((((CfgComponentUnknown CfgAllocation), (Big_int_Z.succ_big_int
       Big_int_Z.zero_big_int)), (snd built)), timing_operation_zero))

(** val cfg_timing_detailed :
    cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
    -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) ->
    ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work **)

let cfg_timing_detailed p evidence delay graph project dimensions =
  timing_result_detailed (cfg_local_timing_successors p)
    (cfg_local_terminal p) (local_round_charge delay) evidence graph project
    dimensions

(** val memory_timing_detailed :
    memory_local_problem -> memory_annotation invariant_evidence -> q ->
    flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work **)

let memory_timing_detailed p evidence delay graph project dimensions =
  timing_result_detailed (memory_local_timing_successors p)
    (memory_local_terminal p) (local_round_charge delay) evidence graph
    project dimensions

(** val indexed_offset_queries :
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int **)

let indexed_offset_queries bindings =
  let built = integer_table_with_work bindings in
  ((fun pc ->
  let found = integer_lookup_work (fst built) pc in
  ((match fst found with
    | Some value -> value
    | None -> Big_int_Z.zero_big_int),
  (snd found))), (snd built))

(** val indexed_site_queries :
    Big_int_Z.big_int list -> (Big_int_Z.big_int ->
    bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let indexed_site_queries sites =
  let mapped = construction_map (fun pc -> (pc, ())) sites in
  let built = integer_table_with_work (fst mapped) in
  ((fun pc ->
  let found = integer_lookup_work (fst built) pc in
  ((match fst found with
    | Some _ -> true
    | None -> false), (snd found))),
  (add (snd mapped) (snd built)))

(** val count_query_list :
    ('a1 -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int) -> 'a1 list ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let rec count_query_list check = function
| [] ->
  ((true, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
    Big_int_Z.zero_big_int)
| row :: rest ->
  let checked = check row in
  if fst (fst checked)
  then let tail = count_query_list check rest in
       (((fst (fst tail)), (Big_int_Z.succ_big_int
       (add (snd (fst checked)) (snd (fst tail))))),
       (add (snd checked) (snd tail)))
  else ((false, (Big_int_Z.succ_big_int (snd (fst checked)))), (snd checked))

(** val potential_query_effect :
    (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> bool * Big_int_Z.big_int) -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> (Big_int_Z.big_int * Big_int_Z.big_int) ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let potential_query_effect offset site pc current e =
  let target = offset (snd e) in
  let selected = site pc in
  (((Coq_Z.leb
      (Coq_Z.add (Coq_Z.add (fst e) (fst target))
        (if fst selected
         then Big_int_Z.unit_big_int
         else Big_int_Z.zero_big_int))
      current),
  (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
  (add (snd target) (snd selected)))

(** val order_potential_row_queries :
    (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
    bool * Big_int_Z.big_int) -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
    order_value -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let order_potential_row_queries program site terms offset a =
  let pc = a.order_value_core.value_pc in
  let current = offset pc in
  let nonnegative =
    Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add (affine_lower terms a.order_value_core.value_registers)
        (fst current))
  in
  (match program pc with
   | Some ins ->
     (match order_effects terms a ins with
      | Some effects ->
        let checked =
          count_query_list
            (potential_query_effect offset site pc (fst current)) effects
        in
        ((((&&) nonnegative (fst (fst checked))), (Big_int_Z.succ_big_int
        (snd (fst checked)))), (add (snd current) (snd checked)))
      | None ->
        ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
          (snd current)))
   | None ->
     ((nonnegative, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
       (snd current)))

(** val progress_query_output :
    (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
    Big_int_Z.big_int -> order_value ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let progress_query_output rank current b =
  let target = rank b.order_value_core.value_pc in
  (((Coq_Z.ltb (fst target) current), (Big_int_Z.succ_big_int
  Big_int_Z.zero_big_int)), (snd target))

(** val order_progress_row_queries :
    (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
    bool * Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
    order_value -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let order_progress_row_queries program site rank cap a =
  let pc = a.order_value_core.value_pc in
  let current = rank pc in
  let selected = site pc in
  let bounded =
    (&&) (Coq_Z.leb Big_int_Z.zero_big_int (fst current))
      (Coq_Z.leb (fst current) cap)
  in
  if fst selected
  then ((bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
         (add (snd current) (snd selected)))
  else (match program pc with
        | Some _ ->
          (match order_successors program a with
           | Some outputs ->
             let checked =
               count_query_list (progress_query_output rank (fst current))
                 outputs
             in
             ((((&&) bounded (fst (fst checked))), (Big_int_Z.succ_big_int
             (snd (fst checked)))),
             (add (add (snd current) (snd selected)) (snd checked)))
           | None ->
             ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
               (add (snd current) (snd selected))))
        | None ->
          ((bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
            (add (snd current) (snd selected))))

(** val order_potential_queries :
    (Big_int_Z.big_int -> order_instruction option) -> order_value ->
    order_value list -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
    (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let order_potential_queries program initial rows site terms offset upper =
  let checked =
    count_query_list (order_potential_row_queries program site terms offset)
      rows
  in
  let first = offset initial.order_value_core.value_pc in
  ((((&&)
      ((&&) (affine_valid terms)
        (Coq_Z.leb
          (Coq_Z.add
            (affine_upper terms initial.order_value_core.value_registers)
            (fst first))
          upper))
      (fst (fst checked))),
  (snd (fst checked))), (add (snd checked) (snd first)))

(** val order_progress_queries :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value list -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
    Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let order_progress_queries program exit rows site rank cap =
  let checked =
    count_query_list (order_progress_row_queries program site rank cap) rows
  in
  ((((&&)
      ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
        (match program exit with
         | Some _ -> false
         | None -> true))
      (fst (fst checked))),
  (snd (fst checked))), (snd checked))

(** val memory_potential_row_queries :
    memory_cfg_problem -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
    (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) ->
    (order_value * finite_word_memory) ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let memory_potential_row_queries p site terms offset a =
  let pc = (fst a).order_value_core.value_pc in
  let current = offset pc in
  let nonnegative =
    Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add
        (affine_lower terms (fst a).order_value_core.value_registers)
        (fst current))
  in
  (match memory_affine_effects p terms a with
   | Some effects ->
     let checked =
       count_query_list (potential_query_effect offset site pc (fst current))
         effects
     in
     ((((&&) nonnegative (fst (fst checked))), (Big_int_Z.succ_big_int
     (snd (fst checked)))), (add (snd current) (snd checked)))
   | None ->
     ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)), (snd current)))

(** val memory_progress_row_queries :
    memory_cfg_problem -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
    Big_int_Z.big_int -> (order_value * finite_word_memory) ->
    (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let memory_progress_row_queries p site rank cap a =
  let pc = (fst a).order_value_core.value_pc in
  let current = rank pc in
  let selected = site pc in
  let bounded =
    (&&) (Coq_Z.leb Big_int_Z.zero_big_int (fst current))
      (Coq_Z.leb (fst current) cap)
  in
  if fst selected
  then ((bounded, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
         (add (snd current) (snd selected)))
  else (match memory_cfg_outputs p a with
        | Some outputs ->
          let checked =
            count_query_list (fun b ->
              progress_query_output rank (fst current) (fst b)) outputs
          in
          ((((&&) bounded (fst (fst checked))), (Big_int_Z.succ_big_int
          (snd (fst checked)))),
          (add (add (snd current) (snd selected)) (snd checked)))
        | None ->
          ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
            (add (snd current) (snd selected))))

(** val memory_count_index_queries :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (memory_cfg_annotation -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int)
    -> Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int **)

let memory_count_index_queries p evidence check i =
  match bounded_annotation evidence i with
  | Some a ->
    let checked = check a in
    ((((&&) (memory_cfg_admitted p a) (fst (fst checked))),
    (Big_int_Z.succ_big_int (snd (fst checked)))), (snd checked))
  | None ->
    ((false, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)),
      Big_int_Z.zero_big_int)

(** val memory_count_rows_queries :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (memory_cfg_annotation -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int)
    -> (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let memory_count_rows_queries p evidence check =
  let indices =
    flow_vertex_indices Big_int_Z.zero_big_int evidence.annotation_count
  in
  let checked =
    count_query_list (memory_count_index_queries p evidence check)
      (fst indices)
  in
  ((fst checked), ((snd indices), (snd checked)))

(** val memory_potential_queries :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
    (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
    (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let memory_potential_queries p evidence site terms offset upper =
  let checked =
    memory_count_rows_queries p evidence
      (memory_potential_row_queries p site terms offset)
  in
  let first = offset (fst p.memory_cfg_entry).order_value_core.value_pc in
  ((((&&)
      ((&&) (affine_valid terms)
        (Coq_Z.leb
          (Coq_Z.add
            (affine_upper terms
              (fst p.memory_cfg_entry).order_value_core.value_registers)
            (fst first))
          upper))
      (fst (fst checked))),
  (snd (fst checked))), ((fst (snd checked)),
  (add (snd (snd checked)) (snd first))))

(** val memory_progress_queries :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> bool * Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
    (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let memory_progress_queries p evidence site rank cap =
  let checked =
    memory_count_rows_queries p evidence
      (memory_progress_row_queries p site rank cap)
  in
  ((((&&)
      ((&&) (Coq_Z.leb Big_int_Z.zero_big_int cap)
        (match p.memory_cfg_image p.memory_cfg_exit with
         | Some _ -> false
         | None -> true))
      (fst (fst checked))),
  (snd (fst checked))), (snd checked))

(** val cfg_count_queries_prepared :
    order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
    Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    ((cfg_component_result * Big_int_Z.big_int) * invariant_local_work) * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap =
  let site = indexed_site_queries sites in
  let offset = indexed_offset_queries offsets in
  let rank = indexed_offset_queries ranks in
  let nr = construction_length rows in
  let nf = construction_length refs in
  let preparation =
    add
      (add (add (add (add (snd site) (snd offset)) (snd rank)) (snd nr))
        (snd nf))
      (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
  in
  if Nat.eqb (fst nr) (fst nf)
  then let built = invariant_array_of_lists_work entry rows refs in
       (match fst built with
        | Some arrays ->
          let invariant =
            invariant_array_detailed (order_indexed_ops program exit initial)
              () arrays
          in
          let checked =
            match fst invariant with
            | InvariantValid ->
              let potential =
                order_potential_queries program initial rows (fst site) terms
                  (fst offset) upper
              in
              if fst (fst potential)
              then let progress =
                     order_progress_queries program exit rows (fst site)
                       (fst rank) cap
                   in
                   (((if fst (fst progress)
                      then CfgComponentValid
                      else CfgComponentInvalid CfgProgress),
                   (add (snd (fst potential)) (snd (fst progress)))),
                   (add (snd potential) (snd progress)))
              else (((CfgComponentInvalid CfgPotential),
                     (snd (fst potential))), (snd potential))
            | InvariantInvalid ->
              (((CfgComponentInvalid CfgValueInvariant),
                Big_int_Z.zero_big_int), Big_int_Z.zero_big_int)
            | InvariantUnsupported ->
              (((CfgComponentUnknown CfgValueInvariant),
                Big_int_Z.zero_big_int), Big_int_Z.zero_big_int)
          in
          (((fst checked), (snd invariant)), ((add preparation (snd built)),
          (snd checked)))
        | None ->
          ((((CfgComponentUnknown CfgAllocation), Big_int_Z.zero_big_int),
            local_work_zero), ((add preparation (snd built)),
            Big_int_Z.zero_big_int)))
  else ((((CfgComponentInvalid CfgValueInvariant), Big_int_Z.zero_big_int),
         local_work_zero), (preparation, Big_int_Z.zero_big_int))

(** val memory_count_queries_prepared :
    memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    ((cfg_component_result * Big_int_Z.big_int) * invariant_local_work) * (Big_int_Z.big_int * Big_int_Z.big_int) **)

let memory_count_queries_prepared p evidence sites terms offsets upper ranks cap =
  let site = indexed_site_queries sites in
  let offset = indexed_offset_queries offsets in
  let rank = indexed_offset_queries ranks in
  let invariant = invariant_detailed (memory_cfg_ops p) () evidence in
  let checked =
    match fst invariant with
    | InvariantValid ->
      let potential =
        memory_potential_queries p evidence (fst site) terms (fst offset)
          upper
      in
      if fst (fst potential)
      then let progress =
             memory_progress_queries p evidence (fst site) (fst rank) cap
           in
           ((((if fst (fst progress)
               then CfgComponentValid
               else CfgComponentInvalid CfgProgress),
           (add (snd (fst potential)) (snd (fst progress)))),
           (add (fst (snd potential)) (fst (snd progress)))),
           (add (snd (snd potential)) (snd (snd progress))))
      else ((((CfgComponentInvalid CfgPotential), (snd (fst potential))),
             (fst (snd potential))), (snd (snd potential)))
    | InvariantInvalid ->
      ((((CfgComponentInvalid CfgValueInvariant), Big_int_Z.zero_big_int),
        Big_int_Z.zero_big_int), Big_int_Z.zero_big_int)
    | InvariantUnsupported ->
      ((((CfgComponentUnknown CfgValueInvariant), Big_int_Z.zero_big_int),
        Big_int_Z.zero_big_int), Big_int_Z.zero_big_int)
  in
  (((fst (fst checked)), (snd invariant)),
  ((add (add (add (snd site) (snd offset)) (snd rank)) (snd (fst checked))),
  (snd checked)))

(** val cfg_problem_work :
    cfg_finite_input -> cfg_local_problem * Big_int_Z.big_int **)

let cfg_problem_work input =
  let code = integer_table_with_work input.cfg_input_code in
  let addresses = construction_map fst input.cfg_input_code in
  let region = input.cfg_input_region in
  ({ cfg_local_program = (fun pc -> integer_lookup (fst code) pc);
  cfg_local_model = (cfg_finite_model input); cfg_local_addresses =
  (fst addresses); cfg_local_exit = input.cfg_input_exit; cfg_local_entry =
  (cfg_input_annotation region.cfg_value_registers region.cfg_value_pc
    region.cfg_value_zero region.cfg_value_signed region.cfg_value_unsigned) },
  (add (add (snd code) (snd addresses)) (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))

(** val memory_problem_work :
    memory_finite_input -> memory_local_problem * Big_int_Z.big_int **)

let memory_problem_work input =
  let code = integer_table_with_work input.memory_input_code in
  let addresses = construction_map fst input.memory_input_code in
  let cells = snd input.memory_input_region in
  let size1 = construction_length cells in
  let region = fst input.memory_input_region in
  let initial =
    memory_input_value region.cfg_value_registers region.cfg_value_pc
      region.cfg_value_zero region.cfg_value_signed region.cfg_value_unsigned
      cells
  in
  let program = { memory_cfg_image = (fun pc ->
    integer_lookup (fst code) pc); memory_cfg_exit = input.memory_input_exit;
    memory_cfg_size = (fst size1); memory_cfg_address_budget =
    input.memory_input_address_budget; memory_cfg_entry = initial }
  in
  ({ memory_local_program = program; memory_local_model =
  (memory_finite_model input); memory_local_addresses = (fst addresses);
  memory_local_exit = input.memory_input_exit; memory_local_entry =
  (memory_input_annotation region.cfg_value_registers region.cfg_value_pc
    region.cfg_value_zero region.cfg_value_signed region.cfg_value_unsigned
    cells) },
  (add (add (add (snd code) (snd addresses)) (snd size1))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))

(** val cfg_code_supported_work :
    (Big_int_Z.big_int * order_instruction) list -> bool * Big_int_Z.big_int **)

let cfg_code_supported_work code =
  admission_list_work (fun item ->
    (&&) (comparison_round_fetch_supported (snd item))
      (match occurrence_pc (Some { occurrence_number =
               Big_int_Z.zero_big_int; occurrence_address = (fst item) }) with
       | PcOperand _ -> true
       | PcUnknown _ -> false))
    code

(** val memory_code_supported_work :
    (Big_int_Z.big_int * memory_cfg_instruction) list ->
    bool * Big_int_Z.big_int **)

let memory_code_supported_work code =
  admission_list_work (fun item ->
    (&&) (memory_pipeline_supported (snd item))
      (match occurrence_pc (Some { occurrence_number =
               Big_int_Z.zero_big_int; occurrence_address = (fst item) }) with
       | PcOperand _ -> true
       | PcUnknown _ -> false))
    code

(** val cfg_diagnostic_prepared_detailed :
    cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * invariant_local_work **)

let cfg_diagnostic_prepared_detailed input certificate evidence project dimensions =
  let p = cfg_finite_problem input in
  let region = input.cfg_input_region in
  let initial =
    cfg_finite_value_meaning certificate.cfg_certificate_value_initial
  in
  if cfg_code_supported input.cfg_input_code
  then if (&&)
            (collecting_finite_registers_admitb region.cfg_value_registers)
            (cfg_input_count_initial_ok region.cfg_value_registers
              region.cfg_value_pc region.cfg_value_zero
              region.cfg_value_signed region.cfg_value_unsigned initial)
       then let measured =
              invariant_detailed (cfg_local_interface p) () evidence
            in
            ((match fst measured with
              | InvariantValid ->
                (match cfg_count_result p.cfg_local_program p.cfg_local_exit
                         initial
                         (map cfg_finite_value_meaning
                           certificate.cfg_certificate_value_rows)
                         certificate.cfg_certificate_value_entry
                         certificate.cfg_certificate_value_coverage
                         certificate.cfg_certificate_sites
                         certificate.cfg_certificate_terms
                         certificate.cfg_certificate_offsets
                         certificate.cfg_certificate_upper
                         certificate.cfg_certificate_ranks
                         certificate.cfg_certificate_rank_cap with
                 | CfgComponentValid ->
                   (match cfg_timing_result p evidence
                            input.cfg_input_parameters.local_machine_delay
                            certificate.cfg_certificate_flow project
                            dimensions with
                    | CfgComponentValid ->
                      if cfg_flow_capacities_ok
                           certificate.cfg_certificate_flow
                           certificate.cfg_certificate_upper
                           certificate.cfg_certificate_rank_cap
                      then cfg_lp_result certificate.cfg_certificate_flow
                             certificate.cfg_certificate_lp
                      else CfgComponentInvalid CfgCapacity
                    | x -> x)
                 | x -> x)
              | InvariantInvalid -> CfgComponentInvalid CfgInvariant
              | InvariantUnsupported -> CfgComponentUnknown CfgInvariant),
            (snd measured))
       else ((CfgComponentInvalid CfgInitial), local_work_zero)
  else ((CfgComponentUnknown CfgInput), local_work_zero)

(** val cfg_diagnostic_prepared_work :
    cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * Big_int_Z.big_int **)

let cfg_diagnostic_prepared_work input certificate evidence project dimensions =
  let result =
    cfg_diagnostic_prepared_detailed input certificate evidence project
      dimensions
  in
  ((fst result), (snd result).local_rows)

(** val cfg_diagnostic_prepared :
    cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result **)

let cfg_diagnostic_prepared input certificate evidence project dimensions =
  fst
    (cfg_diagnostic_prepared_work input certificate evidence project
      dimensions)

type cfg_result =
| CfgAccepted of q
| CfgInvalidEvidence of cfg_component
| CfgUnknown of cfg_component

(** val cfg_diagnostic_finite :
    cfg_finite_input -> cfg_finite_certificate -> cfg_result **)

let cfg_diagnostic_finite input certificate =
  if fst (cfg_finite_shape_work input certificate)
  then (match fst (cfg_finite_arrays_work certificate) with
        | Some arrays ->
          (match fst
                   (finite_table_build_work
                     certificate.cfg_certificate_projection) with
           | Some project ->
             (match fst
                      (finite_table_build_work
                        certificate.cfg_certificate_dimensions) with
              | Some dimensions ->
                (match cfg_diagnostic_prepared input certificate
                         (invariant_array_evidence arrays)
                         (finite_table_value Big_int_Z.zero_big_int project)
                         (finite_table_lookup dimensions) with
                 | CfgComponentValid ->
                   CfgAccepted certificate.cfg_certificate_lp.flow_claimed
                 | CfgComponentInvalid part -> CfgInvalidEvidence part
                 | CfgComponentUnknown part -> CfgUnknown part)
              | None -> CfgUnknown CfgAllocation)
           | None -> CfgUnknown CfgAllocation)
        | None -> CfgUnknown CfgAllocation)
  else CfgInvalidEvidence CfgShape

(** val cfg_validation_next :
    (cfg_component_result * validation_work) -> (unit ->
    cfg_component_result * validation_work) ->
    cfg_component_result * validation_work **)

let cfg_validation_next measured next =
  match fst measured with
  | CfgComponentValid -> validation_charge (snd measured) (next ())
  | x -> (x, (snd measured))

(** val cfg_validation_count :
    cfg_finite_input -> cfg_finite_certificate ->
    cfg_component_result * validation_work **)

let cfg_validation_count input certificate =
  let built = cfg_problem_work input in
  let p = fst built in
  let mapped =
    construction_map cfg_finite_value_meaning
      certificate.cfg_certificate_value_rows
  in
  let measured =
    cfg_count_queries_prepared p.cfg_local_program p.cfg_local_exit
      (cfg_finite_value_meaning certificate.cfg_certificate_value_initial)
      (fst mapped) certificate.cfg_certificate_value_entry
      certificate.cfg_certificate_value_coverage
      certificate.cfg_certificate_sites certificate.cfg_certificate_terms
      certificate.cfg_certificate_offsets certificate.cfg_certificate_upper
      certificate.cfg_certificate_ranks certificate.cfg_certificate_rank_cap
  in
  let result = fst measured in
  ((fst (fst result)),
  (validation_record_invariants local_work_zero (snd result)
    (validationWork Big_int_Z.zero_big_int
      (add (add (snd built) (fst (snd measured))) (snd mapped))
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      (local_work_units (snd result))
      (add (snd (fst result)) (snd (snd measured))) Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int)))

(** val cfg_validation_timing :
    cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * validation_work **)

let cfg_validation_timing input certificate evidence project dimensions =
  let built = cfg_problem_work input in
  let detailed =
    cfg_timing_detailed (fst built) evidence
      input.cfg_input_parameters.local_machine_delay
      certificate.cfg_certificate_flow project dimensions
  in
  let measured = fst detailed in
  let result = fst measured in
  ((fst result),
  (validation_record_timing (snd detailed)
    (validationWork Big_int_Z.zero_big_int (add (snd built) (snd measured))
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int (snd result) Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int)))

(** val cfg_validation_capacity :
    cfg_finite_certificate -> cfg_component_result * validation_work **)

let cfg_validation_capacity certificate =
  let result =
    cfg_flow_capacities_work certificate.cfg_certificate_flow
      certificate.cfg_certificate_upper certificate.cfg_certificate_rank_cap
  in
  ((if fst result then CfgComponentValid else CfgComponentInvalid CfgCapacity),
  (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int (snd result)
    Big_int_Z.zero_big_int))

(** val cfg_validation_lp :
    cfg_finite_certificate -> cfg_component_result * validation_work **)

let cfg_validation_lp certificate =
  let result =
    cfg_lp_result_work certificate.cfg_certificate_flow
      certificate.cfg_certificate_lp
  in
  ((fst result),
  (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    (flow_check_units (snd result))))

(** val cfg_validation_prepared :
    cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * validation_work **)

let cfg_validation_prepared input certificate evidence project dimensions =
  let built = cfg_problem_work input in
  let p = fst built in
  let region = input.cfg_input_region in
  let supported = cfg_code_supported_work input.cfg_input_code in
  validation_charge
    (validationWork Big_int_Z.zero_big_int (add (snd built) (snd supported))
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int)
    (if fst supported
     then if (&&)
               (collecting_finite_registers_admitb region.cfg_value_registers)
               (cfg_input_count_initial_ok region.cfg_value_registers
                 region.cfg_value_pc region.cfg_value_zero
                 region.cfg_value_signed region.cfg_value_unsigned
                 (cfg_finite_value_meaning
                   certificate.cfg_certificate_value_initial))
          then let invariant =
                 invariant_detailed (cfg_local_interface p) () evidence
               in
               validation_charge
                 (validationWork Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int))) Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int)
                 (cfg_validation_next
                   ((cfg_invariant_result CfgInvariant (fst invariant)),
                   (validation_record_invariants (snd invariant)
                     local_work_zero
                     (validationWork Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       (local_work_units (snd invariant))
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int)))
                   (fun _ ->
                   cfg_validation_next
                     (cfg_validation_count input certificate) (fun _ ->
                     cfg_validation_next
                       (cfg_validation_timing input certificate evidence
                         project dimensions)
                       (fun _ ->
                       cfg_validation_next
                         (cfg_validation_capacity certificate) (fun _ ->
                         cfg_validation_lp certificate)))))
          else ((CfgComponentInvalid CfgInitial),
                 (validationWork Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int))) Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int))
     else ((CfgComponentUnknown CfgInput),
            (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int)))

(** val cfg_validation_finite :
    cfg_finite_input -> cfg_finite_certificate -> cfg_result * validation_work **)

let cfg_validation_finite input certificate =
  let shape = cfg_finite_shape_work input certificate in
  validation_charge
    (validationWork (snd shape) Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
    (if fst shape
     then let arrays = cfg_finite_arrays_work certificate in
          let project =
            finite_table_build_work certificate.cfg_certificate_projection
          in
          let dimensions =
            finite_table_build_work certificate.cfg_certificate_dimensions
          in
          validation_charge
            (validationWork Big_int_Z.zero_big_int
              (add (add (snd arrays) (snd project)) (snd dimensions))
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int)
            (match fst arrays with
             | Some a ->
               (match fst project with
                | Some p ->
                  (match fst dimensions with
                   | Some d ->
                     let result =
                       cfg_validation_prepared input certificate
                         (invariant_array_evidence a)
                         (finite_table_value Big_int_Z.zero_big_int p)
                         (finite_table_lookup d)
                     in
                     ((match fst result with
                       | CfgComponentValid ->
                         CfgAccepted
                           certificate.cfg_certificate_lp.flow_claimed
                       | CfgComponentInvalid part -> CfgInvalidEvidence part
                       | CfgComponentUnknown part -> CfgUnknown part),
                     (snd result))
                   | None -> ((CfgUnknown CfgAllocation), validation_zero))
                | None -> ((CfgUnknown CfgAllocation), validation_zero))
             | None -> ((CfgUnknown CfgAllocation), validation_zero))
     else ((CfgInvalidEvidence CfgShape), validation_zero))

(** val memory_validation_count :
    memory_finite_input -> memory_finite_certificate -> memory_cfg_annotation
    invariant_evidence -> cfg_component_result * validation_work **)

let memory_validation_count input certificate values =
  let built = memory_problem_work input in
  let measured =
    memory_count_queries_prepared (fst built).memory_local_program values
      certificate.memory_certificate_sites
      certificate.memory_certificate_terms
      certificate.memory_certificate_offsets
      certificate.memory_certificate_upper
      certificate.memory_certificate_ranks
      certificate.memory_certificate_rank_cap
  in
  let result = fst measured in
  ((fst (fst result)),
  (validation_record_invariants local_work_zero (snd result)
    (validationWork Big_int_Z.zero_big_int
      (add (snd built) (fst (snd measured))) Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int (local_work_units (snd result))
      (add (snd (fst result)) (snd (snd measured))) Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int)))

(** val memory_validation_timing :
    memory_finite_input -> memory_finite_certificate -> memory_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    cfg_component_result * validation_work **)

let memory_validation_timing input certificate evidence project dimensions =
  let built = memory_problem_work input in
  let detailed =
    memory_timing_detailed (fst built) evidence
      input.memory_input_parameters.local_machine_delay
      certificate.memory_certificate_flow project dimensions
  in
  let measured = fst detailed in
  let result = fst measured in
  ((fst result),
  (validation_record_timing (snd detailed)
    (validationWork Big_int_Z.zero_big_int (add (snd built) (snd measured))
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int (snd result) Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int)))

(** val memory_validation_capacity :
    memory_finite_certificate -> cfg_component_result * validation_work **)

let memory_validation_capacity certificate =
  let result =
    cfg_flow_capacities_work certificate.memory_certificate_flow
      certificate.memory_certificate_upper
      certificate.memory_certificate_rank_cap
  in
  ((if fst result then CfgComponentValid else CfgComponentInvalid CfgCapacity),
  (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int (snd result)
    Big_int_Z.zero_big_int))

(** val memory_validation_lp :
    memory_finite_certificate -> cfg_component_result * validation_work **)

let memory_validation_lp certificate =
  let result =
    cfg_lp_result_work certificate.memory_certificate_flow
      certificate.memory_certificate_lp
  in
  ((fst result),
  (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
    (flow_check_units (snd result))))

(** val memory_validation_prepared :
    memory_finite_input -> memory_finite_certificate -> memory_annotation
    invariant_evidence -> memory_cfg_annotation invariant_evidence ->
    (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
    Big_int_Z.big_int list option) -> cfg_component_result * validation_work **)

let memory_validation_prepared input certificate evidence values project dimensions =
  let built = memory_problem_work input in
  let p = fst built in
  let supported = memory_code_supported_work input.memory_input_code in
  validation_charge
    (validationWork Big_int_Z.zero_big_int (add (snd built) (snd supported))
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int)
    (if fst supported
     then if (&&)
               (collecting_finite_registers_admitb
                 (fst input.memory_input_region).cfg_value_registers)
               (Coq_Z.eqb p.memory_local_exit
                 p.memory_local_program.memory_cfg_exit)
          then let invariant =
                 invariant_detailed (memory_local_interface p) () evidence
               in
               validation_charge
                 (validationWork Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int))) Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int)
                 (cfg_validation_next
                   ((cfg_invariant_result CfgInvariant (fst invariant)),
                   (validation_record_invariants (snd invariant)
                     local_work_zero
                     (validationWork Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       (local_work_units (snd invariant))
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                       Big_int_Z.zero_big_int)))
                   (fun _ ->
                   cfg_validation_next
                     (memory_validation_timing input certificate evidence
                       project dimensions)
                     (fun _ ->
                     cfg_validation_next
                       (memory_validation_count input certificate values)
                       (fun _ ->
                       cfg_validation_next
                         (memory_validation_capacity certificate) (fun _ ->
                         memory_validation_lp certificate)))))
          else ((CfgComponentInvalid CfgInitial),
                 (validationWork Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int (Big_int_Z.succ_big_int
                   (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                   Big_int_Z.zero_big_int))) Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int Big_int_Z.zero_big_int
                   Big_int_Z.zero_big_int))
     else ((CfgComponentUnknown CfgInput),
            (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int)))

(** val memory_validation_finite :
    memory_finite_input -> memory_finite_certificate ->
    memory_result * validation_work **)

let memory_validation_finite input certificate =
  let shape = memory_finite_shape_work input certificate in
  validation_charge
    (validationWork (snd shape) Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
    (if fst shape
     then let arrays = memory_finite_arrays_work certificate in
          let values = memory_finite_value_arrays_work certificate in
          let project =
            finite_table_build_work certificate.memory_certificate_projection
          in
          let dimensions =
            finite_table_build_work certificate.memory_certificate_dimensions
          in
          validation_charge
            (validationWork Big_int_Z.zero_big_int
              (add (add (add (snd arrays) (snd values)) (snd project))
                (snd dimensions))
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int)
            (match fst arrays with
             | Some a ->
               (match fst values with
                | Some v ->
                  (match fst project with
                   | Some p ->
                     (match fst dimensions with
                      | Some d ->
                        let result =
                          memory_validation_prepared input certificate
                            (invariant_array_evidence a)
                            (invariant_array_evidence v)
                            (finite_table_value Big_int_Z.zero_big_int p)
                            (finite_table_lookup d)
                        in
                        ((match fst result with
                          | CfgComponentValid ->
                            MemoryAccepted
                              certificate.memory_certificate_lp.flow_claimed
                          | CfgComponentInvalid part ->
                            MemoryInvalidEvidence part
                          | CfgComponentUnknown part -> MemoryUnknown part),
                        (snd result))
                      | None ->
                        ((MemoryUnknown CfgAllocation), validation_zero))
                   | None -> ((MemoryUnknown CfgAllocation), validation_zero))
                | None -> ((MemoryUnknown CfgAllocation), validation_zero))
             | None -> ((MemoryUnknown CfgAllocation), validation_zero))
     else ((MemoryInvalidEvidence CfgShape), validation_zero))

type collecting_limits = { collecting_document_limit : Big_int_Z.big_int;
                           collecting_obligation_limit : Big_int_Z.big_int }

(** val collecting_default_limits : collecting_limits **)

let collecting_default_limits =
  { collecting_document_limit =
    (of_num_uint (UIntDecimal (D1 (D0 (D4 (D8 (D5 (D7 (D6 Nil)))))))));
    collecting_obligation_limit =
    (of_num_uint (UIntDecimal (D4 (D0 (D0 (D0 (D0 (D0 (D0 Nil))))))))) }

(** val budget_string_acc :
    Big_int_Z.big_int -> char list -> Big_int_Z.big_int ->
    bool * Big_int_Z.big_int **)

let rec budget_string_acc fuel input spent =
  match input with
  | [] -> (true, (Big_int_Z.succ_big_int spent))
  | _::rest ->
    ((fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
       (fun _ -> (false, (Big_int_Z.succ_big_int spent)))
       (fun next ->
       budget_string_acc next rest (Big_int_Z.succ_big_int spent))
       fuel)

(** val budget_string_work :
    Big_int_Z.big_int -> char list -> bool * Big_int_Z.big_int **)

let budget_string_work fuel input =
  budget_string_acc fuel input Big_int_Z.zero_big_int

(** val budget_documents_work :
    collecting_limits -> char list -> char list -> char list ->
    bool * Big_int_Z.big_int **)

let budget_documents_work limits p m c =
  let wp = budget_string_work limits.collecting_document_limit p in
  if fst wp
  then let wm = budget_string_work limits.collecting_document_limit m in
       if fst wm
       then let wc = budget_string_work limits.collecting_document_limit c in
            ((fst wc),
            (add (add (add (snd wp) (snd wm)) (snd wc))
              (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
              Big_int_Z.zero_big_int))))
       else (false,
              (add (add (snd wp) (snd wm)) (Big_int_Z.succ_big_int
                (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
  else (false, (add (snd wp) (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))

(** val budget_nested_work :
    ('a1 -> 'a2 list) -> 'a1 list -> Big_int_Z.big_int * Big_int_Z.big_int **)

let rec budget_nested_work items = function
| [] ->
  (Big_int_Z.zero_big_int, (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
| row :: rest ->
  let size1 = construction_length (items row) in
  let next = budget_nested_work items rest in
  ((add (fst size1) (fst next)),
  (add (add (snd size1) (snd next)) (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))

(** val cfg_structural_size_work :
    cfg_finite_certificate -> Big_int_Z.big_int * Big_int_Z.big_int **)

let cfg_structural_size_work c =
  let annotations = construction_length c.cfg_certificate_annotations in
  let coverage = construction_length c.cfg_certificate_coverage in
  let dimensions = construction_length c.cfg_certificate_dimensions in
  let projection = construction_length c.cfg_certificate_projection in
  let value_rows = construction_length c.cfg_certificate_value_rows in
  let value_coverage = construction_length c.cfg_certificate_value_coverage in
  let sites = construction_length c.cfg_certificate_sites in
  let terms = construction_length c.cfg_certificate_terms in
  let offsets = construction_length c.cfg_certificate_offsets in
  let ranks = construction_length c.cfg_certificate_ranks in
  let coverage_inner =
    budget_nested_work (fun row -> row) c.cfg_certificate_coverage
  in
  let dimensions_inner =
    budget_nested_work (fun row -> row) c.cfg_certificate_dimensions
  in
  let value_coverage_inner =
    budget_nested_work (fun row -> row) c.cfg_certificate_value_coverage
  in
  let edges = construction_length c.cfg_certificate_flow.flow_edges in
  let columns = construction_length c.cfg_certificate_lp.flow_columns in
  let primal = construction_length c.cfg_certificate_lp.flow_primal in
  let potential = construction_length c.cfg_certificate_lp.flow_potential in
  let lower = construction_length c.cfg_certificate_lp.flow_lower in
  let upper = construction_length c.cfg_certificate_lp.flow_upper in
  ((add
     (add
       (add
         (add
           (add
             (add
               (add
                 (add
                   (add
                     (add
                       (add
                         (add
                           (add
                             (add
                               (add
                                 (add
                                   (add
                                     (add
                                       (add (fst annotations) (fst coverage))
                                       (fst dimensions))
                                     (fst projection))
                                   (fst value_rows))
                                 (fst value_coverage))
                               (fst sites))
                             (fst terms))
                           (fst offsets))
                         (fst ranks))
                       (fst coverage_inner))
                     (fst dimensions_inner))
                   (fst value_coverage_inner))
                 (fst edges))
               (fst columns))
             (fst primal))
           (fst potential))
         (fst lower))
       (fst upper))
     c.cfg_certificate_flow.flow_vertices),
  (add
    (add
      (add
        (add
          (add
            (add
              (add
                (add
                  (add
                    (add
                      (add
                        (add
                          (add
                            (add
                              (add
                                (add
                                  (add
                                    (add
                                      (add (snd annotations) (snd coverage))
                                      (snd dimensions))
                                    (snd projection))
                                  (snd value_rows))
                                (snd value_coverage))
                              (snd sites))
                            (snd terms))
                          (snd offsets))
                        (snd ranks))
                      (snd coverage_inner))
                    (snd dimensions_inner))
                  (snd value_coverage_inner))
                (snd edges))
              (snd columns))
            (snd primal))
          (snd potential))
        (snd lower))
      (snd upper))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))))))))))))))))))

(** val cfg_work_within_work :
    collecting_limits -> cfg_finite_certificate -> bool * Big_int_Z.big_int **)

let cfg_work_within_work limits c =
  let measured = cfg_structural_size_work c in
  ((Nat.leb (fst measured) limits.collecting_obligation_limit),
  (Big_int_Z.succ_big_int (snd measured)))

(** val memory_structural_size_work :
    memory_finite_certificate -> Big_int_Z.big_int * Big_int_Z.big_int **)

let memory_structural_size_work c =
  let annotations = construction_length c.memory_certificate_annotations in
  let coverage = construction_length c.memory_certificate_coverage in
  let dimensions = construction_length c.memory_certificate_dimensions in
  let projection = construction_length c.memory_certificate_projection in
  let value_rows = construction_length c.memory_certificate_value_rows in
  let value_coverage = construction_length c.memory_certificate_value_coverage
  in
  let sites = construction_length c.memory_certificate_sites in
  let terms = construction_length c.memory_certificate_terms in
  let offsets = construction_length c.memory_certificate_offsets in
  let ranks = construction_length c.memory_certificate_ranks in
  let coverage_inner =
    budget_nested_work (fun row -> row) c.memory_certificate_coverage
  in
  let dimensions_inner =
    budget_nested_work (fun row -> row) c.memory_certificate_dimensions
  in
  let value_coverage_inner =
    budget_nested_work (fun row -> row) c.memory_certificate_value_coverage
  in
  let annotation_cells =
    budget_nested_work (fun a -> snd (fst a)) c.memory_certificate_annotations
  in
  let value_cells = budget_nested_work snd c.memory_certificate_value_rows in
  let edges = construction_length c.memory_certificate_flow.flow_edges in
  let columns = construction_length c.memory_certificate_lp.flow_columns in
  let primal = construction_length c.memory_certificate_lp.flow_primal in
  let potential = construction_length c.memory_certificate_lp.flow_potential
  in
  let lower = construction_length c.memory_certificate_lp.flow_lower in
  let upper = construction_length c.memory_certificate_lp.flow_upper in
  ((add
     (add
       (add
         (add
           (add
             (add
               (add
                 (add
                   (add
                     (add
                       (add
                         (add
                           (add
                             (add
                               (add
                                 (add
                                   (add
                                     (add
                                       (add
                                         (add
                                           (add (fst annotations)
                                             (fst coverage))
                                           (fst dimensions))
                                         (fst projection))
                                       (fst value_rows))
                                     (fst value_coverage))
                                   (fst sites))
                                 (fst terms))
                               (fst offsets))
                             (fst ranks))
                           (fst coverage_inner))
                         (fst dimensions_inner))
                       (fst value_coverage_inner))
                     (fst annotation_cells))
                   (fst value_cells))
                 (fst edges))
               (fst columns))
             (fst primal))
           (fst potential))
         (fst lower))
       (fst upper))
     c.memory_certificate_flow.flow_vertices),
  (add
    (add
      (add
        (add
          (add
            (add
              (add
                (add
                  (add
                    (add
                      (add
                        (add
                          (add
                            (add
                              (add
                                (add
                                  (add
                                    (add
                                      (add
                                        (add
                                          (add (snd annotations)
                                            (snd coverage))
                                          (snd dimensions))
                                        (snd projection))
                                      (snd value_rows))
                                    (snd value_coverage))
                                  (snd sites))
                                (snd terms))
                              (snd offsets))
                            (snd ranks))
                          (snd coverage_inner))
                        (snd dimensions_inner))
                      (snd value_coverage_inner))
                    (snd annotation_cells))
                  (snd value_cells))
                (snd edges))
              (snd columns))
            (snd primal))
          (snd potential))
        (snd lower))
      (snd upper))
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int)))))))))))))))))))))))

(** val memory_work_within_work :
    collecting_limits -> memory_finite_certificate -> bool * Big_int_Z.big_int **)

let memory_work_within_work limits c =
  let measured = memory_structural_size_work c in
  ((Nat.leb (fst measured) limits.collecting_obligation_limit),
  (Big_int_Z.succ_big_int (snd measured)))

(** val cfg_lr_packet_tokens : cfg_bound_packet -> Big_int_Z.big_int list **)

let cfg_lr_packet_tokens packet =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: ((Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int)) :: ((Big_int_Z.minus_big_int
    (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: []))))
    (cfg_packet_body_tokens packet)

(** val memory_lr_packet_tokens :
    memory_bound_packet -> Big_int_Z.big_int list **)

let memory_lr_packet_tokens packet =
  app (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int))))))))))))))))))))))))) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    Big_int_Z.unit_big_int) :: (((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
    (Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int)) :: ((Big_int_Z.minus_big_int
    (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: []))))
    (memory_packet_body_tokens packet)

(** val cfg_lr_validation_input :
    cfg_finite_input -> q -> q -> cfg_finite_input **)

let cfg_lr_validation_input input theta rho =
  { cfg_input_code = input.cfg_input_code; cfg_input_parameters =
    { local_machine_capacity =
    input.cfg_input_parameters.local_machine_capacity; local_machine_delay =
    (lr_label_delay theta rho { qnum = Big_int_Z.unit_big_int; qden =
      Big_int_Z.unit_big_int }) };
    cfg_input_exit = input.cfg_input_exit; cfg_input_region =
    input.cfg_input_region }

(** val memory_lr_validation_input :
    memory_finite_input -> q -> q -> memory_finite_input **)

let memory_lr_validation_input input theta rho =
  { memory_input_code = input.memory_input_code; memory_input_parameters =
    { local_machine_capacity =
    input.memory_input_parameters.local_machine_capacity;
    local_machine_delay =
    (lr_label_delay theta rho { qnum = Big_int_Z.unit_big_int; qden =
      Big_int_Z.unit_big_int }) };
    memory_input_exit = input.memory_input_exit; memory_input_region =
    input.memory_input_region; memory_input_address_budget =
    input.memory_input_address_budget }

(** val cfg_lr_validation_prepared :
    cfg_finite_input -> q -> q -> cfg_finite_certificate -> cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    bool * validation_work **)

let cfg_lr_validation_prepared input theta rho certificate evidence project dimensions =
  if lr_parameters_validb theta rho { qnum = Big_int_Z.unit_big_int; qden =
       Big_int_Z.unit_big_int }
  then let result =
         cfg_validation_prepared (cfg_lr_validation_input input theta rho)
           certificate evidence project dimensions
       in
       validation_charge
         (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
         ((cfg_component_bool (fst result)), (snd result))
  else (false,
         (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int))

(** val memory_lr_validation_prepared :
    memory_finite_input -> q -> q -> memory_finite_certificate ->
    memory_annotation invariant_evidence -> memory_cfg_annotation
    invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
    (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
    bool * validation_work **)

let memory_lr_validation_prepared input theta rho certificate evidence values project dimensions =
  if lr_parameters_validb theta rho { qnum = Big_int_Z.unit_big_int; qden =
       Big_int_Z.unit_big_int }
  then let result =
         memory_validation_prepared
           (memory_lr_validation_input input theta rho) certificate evidence
           values project dimensions
       in
       validation_charge
         (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
         ((cfg_component_bool (fst result)), (snd result))
  else (false,
         (validationWork Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int
           Big_int_Z.zero_big_int Big_int_Z.zero_big_int))

(** val cfg_lr_validation_finite :
    cfg_finite_input -> q -> q -> cfg_finite_certificate -> q
    option * validation_work **)

let cfg_lr_validation_finite input theta rho certificate =
  let shape = cfg_finite_shape_work (cfg_lr_shape_input input) certificate in
  validation_charge
    (validationWork (snd shape) Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
    (if fst shape
     then let arrays = cfg_finite_arrays_work certificate in
          let project =
            finite_table_build_work certificate.cfg_certificate_projection
          in
          let dimensions =
            finite_table_build_work certificate.cfg_certificate_dimensions
          in
          validation_charge
            (validationWork Big_int_Z.zero_big_int
              (add (add (snd arrays) (snd project)) (snd dimensions))
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int)
            (match fst arrays with
             | Some arrays0 ->
               (match fst project with
                | Some project0 ->
                  (match fst dimensions with
                   | Some dimensions0 ->
                     let result =
                       cfg_lr_validation_prepared input theta rho certificate
                         (invariant_array_evidence arrays0)
                         (finite_table_value Big_int_Z.zero_big_int project0)
                         (finite_table_lookup dimensions0)
                     in
                     ((if fst result
                       then Some certificate.cfg_certificate_lp.flow_claimed
                       else None),
                     (snd result))
                   | None -> (None, validation_zero))
                | None -> (None, validation_zero))
             | None -> (None, validation_zero))
     else (None, validation_zero))

(** val memory_lr_validation_finite :
    memory_finite_input -> q -> q -> memory_finite_certificate -> q
    option * validation_work **)

let memory_lr_validation_finite input theta rho certificate =
  let shape =
    memory_finite_shape_work (memory_lr_shape_input input) certificate
  in
  validation_charge
    (validationWork (snd shape) Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int
      Big_int_Z.zero_big_int Big_int_Z.zero_big_int Big_int_Z.zero_big_int)
    (if fst shape
     then let arrays = memory_finite_arrays_work certificate in
          let values = memory_finite_value_arrays_work certificate in
          let project =
            finite_table_build_work certificate.memory_certificate_projection
          in
          let dimensions =
            finite_table_build_work certificate.memory_certificate_dimensions
          in
          validation_charge
            (validationWork Big_int_Z.zero_big_int
              (add (add (add (snd arrays) (snd values)) (snd project))
                (snd dimensions))
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int Big_int_Z.zero_big_int
              Big_int_Z.zero_big_int)
            (match fst arrays with
             | Some arrays0 ->
               (match fst values with
                | Some values0 ->
                  (match fst project with
                   | Some project0 ->
                     (match fst dimensions with
                      | Some dimensions0 ->
                        let result =
                          memory_lr_validation_prepared input theta rho
                            certificate (invariant_array_evidence arrays0)
                            (invariant_array_evidence values0)
                            (finite_table_value Big_int_Z.zero_big_int
                              project0)
                            (finite_table_lookup dimensions0)
                        in
                        ((if fst result
                          then Some
                                 certificate.memory_certificate_lp.flow_claimed
                          else None),
                        (snd result))
                      | None -> (None, validation_zero))
                   | None -> (None, validation_zero))
                | None -> (None, validation_zero))
             | None -> (None, validation_zero))
     else (None, validation_zero))

(** val wire_words_tail_acc :
    char list -> char list -> char list list -> Big_int_Z.big_int ->
    char list list * Big_int_Z.big_int **)

let rec wire_words_tail_acc input current done0 spent =
  match input with
  | [] ->
    (match current with
     | [] ->
       ((rev_append done0 []),
         (add (add spent (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))
           (length done0)))
     | _ :: _ ->
       ((rev_append done0
          ((string_of_list_ascii (rev_append current [])) :: [])),
         (add
           (add
             (add spent (Big_int_Z.succ_big_int
               (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                 (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
                 (length current))))
             (length done0))
           (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))
  | c::rest ->
    if wire_space c
    then (match current with
          | [] ->
            wire_words_tail_acc rest [] done0 (Big_int_Z.succ_big_int spent)
          | _ :: _ ->
            wire_words_tail_acc rest []
              ((string_of_list_ascii (rev_append current [])) :: done0)
              (add spent (Big_int_Z.succ_big_int
                (mul (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))
                  (length current)))))
    else wire_words_tail_acc rest (c :: current) done0
           (Big_int_Z.succ_big_int spent)

(** val wire_words_tail_work :
    char list -> char list list * Big_int_Z.big_int **)

let wire_words_tail_work input =
  wire_words_tail_acc input [] [] Big_int_Z.zero_big_int

(** val packet_transport_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> Big_int_Z.big_int list option * Big_int_Z.big_int **)

let packet_transport_work convert input =
  let words = wire_words_tail_work input in
  let integers = wire_integers_work convert (fst words) in
  ((fst integers), (add (snd words) (snd integers)))

(** val packet_decode_work :
    (Big_int_Z.big_int list -> 'a1 numeric_input_result * Big_int_Z.big_int)
    -> (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) ->
    char list -> 'a1 numeric_input_result * Big_int_Z.big_int **)

let packet_decode_work decode convert input =
  let decoded = packet_transport_work convert input in
  (match fst decoded with
   | Some tokens ->
     let packet = decode tokens in
     ((fst packet), (Big_int_Z.succ_big_int (add (snd decoded) (snd packet))))
   | None -> (NumericInputInvalid, (Big_int_Z.succ_big_int (snd decoded))))

(** val cfg_read_packet_work :
    Big_int_Z.big_int list -> (cfg_bound_packet * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let cfg_read_packet_work =
  pbind_work (read_list_work read_z_work) (fun program ->
    pbind_work (read_list_work read_z_work) (fun model ->
      pbind_work cfg_read_certificate_work (fun certificate ->
        preturn_work { cfg_packet_program = program; cfg_packet_model =
          model; cfg_packet_certificate = certificate })))

(** val cfg_decode_packet_tokens_work :
    Big_int_Z.big_int list -> cfg_bound_packet
    numeric_input_result * Big_int_Z.big_int **)

let cfg_decode_packet_tokens_work = function
| [] ->
  (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))
| magic :: l ->
  (match l with
   | [] ->
     (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
   | version :: l0 ->
     (match l0 with
      | [] ->
        (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
      | profile :: l1 ->
        (match l1 with
         | [] ->
           (NumericInputInvalid, (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             Big_int_Z.zero_big_int))))))
         | binding :: body ->
           if Coq_Z.eqb magic
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                Big_int_Z.unit_big_int)))))))))))))))))))))))))
           then if (&&)
                     ((&&)
                       (Coq_Z.eqb version
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         Big_int_Z.unit_big_int))
                       (Coq_Z.eqb profile (Big_int_Z.mult_int_big_int 2
                         Big_int_Z.unit_big_int)))
                     (Coq_Z.eqb binding (Big_int_Z.minus_big_int
                       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                then let parsed = cfg_read_packet_work body in
                     ((match fst parsed with
                       | Some p ->
                         let (c, l2) = p in
                         (match l2 with
                          | [] -> NumericInputDecoded c
                          | _ :: _ -> NumericInputInvalid)
                       | None -> NumericInputInvalid),
                     (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
                       (snd parsed)))
                else (NumericInputUnsupported, (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       Big_int_Z.zero_big_int))))))
           else (NumericInputInvalid, (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int)))))))))

(** val cfg_lr_decode_packet_tokens_work :
    Big_int_Z.big_int list -> cfg_bound_packet
    numeric_input_result * Big_int_Z.big_int **)

let cfg_lr_decode_packet_tokens_work = function
| [] ->
  (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))
| magic :: l ->
  (match l with
   | [] ->
     (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
   | version :: l0 ->
     (match l0 with
      | [] ->
        (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
      | profile :: l1 ->
        (match l1 with
         | [] ->
           (NumericInputInvalid, (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             Big_int_Z.zero_big_int))))))
         | binding :: body ->
           if Coq_Z.eqb magic
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                Big_int_Z.unit_big_int)))))))))))))))))))))))))
           then if (&&)
                     ((&&)
                       (Coq_Z.eqb version
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         Big_int_Z.unit_big_int))
                       (Coq_Z.eqb profile (Big_int_Z.mult_int_big_int 2
                         (Big_int_Z.mult_int_big_int 2
                         Big_int_Z.unit_big_int))))
                     (Coq_Z.eqb binding (Big_int_Z.minus_big_int
                       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                then let parsed = cfg_read_packet_work body in
                     ((match fst parsed with
                       | Some p ->
                         let (c, l2) = p in
                         (match l2 with
                          | [] -> NumericInputDecoded c
                          | _ :: _ -> NumericInputInvalid)
                       | None -> NumericInputInvalid),
                     (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
                       (snd parsed)))
                else (NumericInputUnsupported, (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       Big_int_Z.zero_big_int))))))
           else (NumericInputInvalid, (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int)))))))))

(** val memory_read_packet_work :
    Big_int_Z.big_int list -> (memory_bound_packet * Big_int_Z.big_int list)
    option * Big_int_Z.big_int **)

let memory_read_packet_work =
  pbind_work (read_list_work read_z_work) (fun program ->
    pbind_work (read_list_work read_z_work) (fun model ->
      pbind_work memory_read_certificate_work (fun certificate ->
        preturn_work { memory_packet_program = program; memory_packet_model =
          model; memory_packet_certificate = certificate })))

(** val memory_decode_packet_tokens_work :
    Big_int_Z.big_int list -> memory_bound_packet
    numeric_input_result * Big_int_Z.big_int **)

let memory_decode_packet_tokens_work = function
| [] ->
  (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))
| magic :: l ->
  (match l with
   | [] ->
     (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
   | version :: l0 ->
     (match l0 with
      | [] ->
        (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
      | profile :: l1 ->
        (match l1 with
         | [] ->
           (NumericInputInvalid, (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             Big_int_Z.zero_big_int))))))
         | binding :: body ->
           if Coq_Z.eqb magic
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                Big_int_Z.unit_big_int)))))))))))))))))))))))))
           then if (&&)
                     ((&&)
                       (Coq_Z.eqb version
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         Big_int_Z.unit_big_int))
                       (Coq_Z.eqb profile
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         Big_int_Z.unit_big_int)))
                     (Coq_Z.eqb binding (Big_int_Z.minus_big_int
                       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                then let parsed = memory_read_packet_work body in
                     ((match fst parsed with
                       | Some p ->
                         let (c, l2) = p in
                         (match l2 with
                          | [] -> NumericInputDecoded c
                          | _ :: _ -> NumericInputInvalid)
                       | None -> NumericInputInvalid),
                     (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
                       (snd parsed)))
                else (NumericInputUnsupported, (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       Big_int_Z.zero_big_int))))))
           else (NumericInputInvalid, (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int)))))))))

(** val memory_lr_decode_packet_tokens_work :
    Big_int_Z.big_int list -> memory_bound_packet
    numeric_input_result * Big_int_Z.big_int **)

let memory_lr_decode_packet_tokens_work = function
| [] ->
  (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
    Big_int_Z.zero_big_int))))))
| magic :: l ->
  (match l with
   | [] ->
     (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
   | version :: l0 ->
     (match l0 with
      | [] ->
        (NumericInputInvalid, (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
          (Big_int_Z.succ_big_int Big_int_Z.zero_big_int))))))
      | profile :: l1 ->
        (match l1 with
         | [] ->
           (NumericInputInvalid, (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
             Big_int_Z.zero_big_int))))))
         | binding :: body ->
           if Coq_Z.eqb magic
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2 (Big_int_Z.mult_int_big_int 2
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                (Big_int_Z.mult_int_big_int 2
                ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                Big_int_Z.unit_big_int)))))))))))))))))))))))))
           then if (&&)
                     ((&&)
                       (Coq_Z.eqb version
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         Big_int_Z.unit_big_int))
                       (Coq_Z.eqb profile
                         ((fun x -> Big_int_Z.succ_big_int (Big_int_Z.mult_int_big_int 2 x))
                         (Big_int_Z.mult_int_big_int 2
                         Big_int_Z.unit_big_int))))
                     (Coq_Z.eqb binding (Big_int_Z.minus_big_int
                       (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)))
                then let parsed = memory_read_packet_work body in
                     ((match fst parsed with
                       | Some p ->
                         let (c, l2) = p in
                         (match l2 with
                          | [] -> NumericInputDecoded c
                          | _ :: _ -> NumericInputInvalid)
                       | None -> NumericInputInvalid),
                     (add (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int Big_int_Z.zero_big_int)))))
                       (snd parsed)))
                else (NumericInputUnsupported, (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                       Big_int_Z.zero_big_int))))))
           else (NumericInputInvalid, (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  (Big_int_Z.succ_big_int (Big_int_Z.succ_big_int
                  Big_int_Z.zero_big_int)))))))))

(** val cfg_decode_packet_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> cfg_bound_packet numeric_input_result * Big_int_Z.big_int **)

let cfg_decode_packet_work convert =
  packet_decode_work cfg_decode_packet_tokens_work convert

(** val memory_decode_packet_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> memory_bound_packet numeric_input_result * Big_int_Z.big_int **)

let memory_decode_packet_work convert =
  packet_decode_work memory_decode_packet_tokens_work convert

(** val cfg_lr_decode_packet_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> cfg_bound_packet numeric_input_result * Big_int_Z.big_int **)

let cfg_lr_decode_packet_work convert =
  packet_decode_work cfg_lr_decode_packet_tokens_work convert

(** val memory_lr_decode_packet_work :
    (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
    -> memory_bound_packet numeric_input_result * Big_int_Z.big_int **)

let memory_lr_decode_packet_work convert =
  packet_decode_work memory_lr_decode_packet_tokens_work convert

type lr_result =
| LRAccepted of q
| LRInvalidEvidence of cfg_component
| LRUnknown of cfg_component

(** val cfg_lr_diagnostic_input :
    cfg_finite_input -> q -> q -> cfg_finite_input **)

let cfg_lr_diagnostic_input input theta rho =
  { cfg_input_code = input.cfg_input_code; cfg_input_parameters =
    { local_machine_capacity =
    input.cfg_input_parameters.local_machine_capacity; local_machine_delay =
    (lr_label_delay theta rho { qnum = Big_int_Z.unit_big_int; qden =
      Big_int_Z.unit_big_int }) };
    cfg_input_exit = input.cfg_input_exit; cfg_input_region =
    input.cfg_input_region }

(** val memory_lr_diagnostic_input :
    memory_finite_input -> q -> q -> memory_finite_input **)

let memory_lr_diagnostic_input input theta rho =
  { memory_input_code = input.memory_input_code; memory_input_parameters =
    { local_machine_capacity =
    input.memory_input_parameters.local_machine_capacity;
    local_machine_delay =
    (lr_label_delay theta rho { qnum = Big_int_Z.unit_big_int; qden =
      Big_int_Z.unit_big_int }) };
    memory_input_exit = input.memory_input_exit; memory_input_region =
    input.memory_input_region; memory_input_address_budget =
    input.memory_input_address_budget }

(** val cfg_lr_diagnostic_finite_work :
    cfg_finite_input -> q -> q -> cfg_finite_certificate ->
    lr_result * validation_work **)

let cfg_lr_diagnostic_finite_work input theta rho certificate =
  let checked = cfg_lr_validation_finite input theta rho certificate in
  validation_charge (snd checked)
    (match fst checked with
     | Some bound -> ((LRAccepted bound), validation_zero)
     | None ->
       let fallback =
         cfg_validation_finite (cfg_lr_diagnostic_input input theta rho)
           certificate
       in
       ((match fst fallback with
         | CfgAccepted _ -> LRUnknown CfgInput
         | CfgInvalidEvidence part -> LRInvalidEvidence part
         | CfgUnknown part -> LRUnknown part),
       (snd fallback)))

(** val memory_lr_diagnostic_finite_work :
    memory_finite_input -> q -> q -> memory_finite_certificate ->
    lr_result * validation_work **)

let memory_lr_diagnostic_finite_work input theta rho certificate =
  let checked = memory_lr_validation_finite input theta rho certificate in
  validation_charge (snd checked)
    (match fst checked with
     | Some bound -> ((LRAccepted bound), validation_zero)
     | None ->
       let fallback =
         memory_validation_finite
           (memory_lr_diagnostic_input input theta rho) certificate
       in
       ((match fst fallback with
         | MemoryAccepted _ -> LRUnknown CfgInput
         | MemoryInvalidEvidence part -> LRInvalidEvidence part
         | MemoryUnknown part -> LRUnknown part),
       (snd fallback)))

(** val cfg_lr_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    lr_result * consumer_work **)

let cfg_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes =
  let documents =
    budget_documents_work limits program_bytes model_bytes certificate_bytes
  in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            cfg_lr_decode_inputs_work input_conversion_invocation
              program_bytes model_bytes
          in
          let packet =
            cfg_lr_decode_packet_work input_conversion_invocation
              certificate_bytes
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded value ->
               let (input, p) = value in
               let (theta, rho) = p in
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    cfg_work_within_work limits decoded.cfg_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            cfg_packet_bound_work program_bytes model_bytes
                              decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    cfg_lr_diagnostic_finite_work input theta
                                      rho decoded.cfg_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((LRInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((LRUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((LRUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((LRInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((LRUnknown CfgInput), consumer_zero)))
     else ((LRUnknown CfgDocumentLimit), consumer_zero))

(** val cfg_lr_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> lr_result **)

let cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes =
  fst
    (cfg_lr_diagnostic_bytes_work limits program_bytes model_bytes
      certificate_bytes)

(** val memory_lr_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    lr_result * consumer_work **)

let memory_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes =
  let documents =
    budget_documents_work limits program_bytes model_bytes certificate_bytes
  in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            memory_lr_decode_inputs_work input_conversion_invocation
              program_bytes model_bytes
          in
          let packet =
            memory_lr_decode_packet_work input_conversion_invocation
              certificate_bytes
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded value ->
               let (input, p) = value in
               let (theta, rho) = p in
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    memory_work_within_work limits
                      decoded.memory_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            memory_packet_bound_work program_bytes
                              model_bytes decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    memory_lr_diagnostic_finite_work input
                                      theta rho
                                      decoded.memory_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((LRInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((LRUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((LRUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((LRInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((LRUnknown CfgInput), consumer_zero)))
     else ((LRUnknown CfgDocumentLimit), consumer_zero))

(** val memory_lr_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> lr_result **)

let memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes =
  fst
    (memory_lr_diagnostic_bytes_work limits program_bytes model_bytes
      certificate_bytes)

(** val memory_source_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    memory_result * consumer_work **)

let memory_source_diagnostic_bytes_work limits source model certificate =
  let documents = budget_documents_work limits source model certificate in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            memory_source_inputs_work input_conversion_invocation source model
          in
          let packet =
            memory_decode_packet_work input_conversion_invocation certificate
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded input ->
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    memory_work_within_work limits
                      decoded.memory_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            memory_source_binding_work input model decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    memory_validation_finite input
                                      decoded.memory_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((MemoryInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((MemoryUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((MemoryUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((MemoryUnknown CfgInput), consumer_zero)))
     else ((MemoryUnknown CfgDocumentLimit), consumer_zero))

(** val memory_source_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> memory_result **)

let memory_source_diagnostic_bytes limits source model certificate =
  fst (memory_source_diagnostic_bytes_work limits source model certificate)

(** val memory_source_lr_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    lr_result * consumer_work **)

let memory_source_lr_diagnostic_bytes_work limits source model certificate =
  let documents = budget_documents_work limits source model certificate in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            memory_source_lr_inputs_work input_conversion_invocation source
              model
          in
          let packet =
            memory_lr_decode_packet_work input_conversion_invocation
              certificate
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded value ->
               let (input, p) = value in
               let (theta, rho) = p in
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    memory_work_within_work limits
                      decoded.memory_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            memory_source_binding_work input model decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    memory_lr_diagnostic_finite_work input
                                      theta rho
                                      decoded.memory_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((LRInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((LRUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((LRUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((LRInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((LRUnknown CfgInput), consumer_zero)))
     else ((LRUnknown CfgDocumentLimit), consumer_zero))

(** val memory_source_lr_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> lr_result **)

let memory_source_lr_diagnostic_bytes limits source model certificate =
  fst (memory_source_lr_diagnostic_bytes_work limits source model certificate)

(** val cfg_source_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    cfg_result * consumer_work **)

let cfg_source_diagnostic_bytes_work limits source model certificate =
  let documents = budget_documents_work limits source model certificate in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            cfg_source_inputs_work input_conversion_invocation source model
          in
          let packet =
            cfg_decode_packet_work input_conversion_invocation certificate
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded input ->
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    cfg_work_within_work limits decoded.cfg_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            cfg_source_binding_work input model decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    cfg_validation_finite input
                                      decoded.cfg_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((CfgInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((CfgUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((CfgInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((CfgUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((CfgInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((CfgInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((CfgUnknown CfgInput), consumer_zero)))
     else ((CfgUnknown CfgDocumentLimit), consumer_zero))

(** val cfg_source_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> cfg_result **)

let cfg_source_diagnostic_bytes limits source model certificate =
  fst (cfg_source_diagnostic_bytes_work limits source model certificate)

(** val cfg_source_lr_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    lr_result * consumer_work **)

let cfg_source_lr_diagnostic_bytes_work limits source model certificate =
  let documents = budget_documents_work limits source model certificate in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            cfg_source_lr_inputs_work input_conversion_invocation source model
          in
          let packet =
            cfg_lr_decode_packet_work input_conversion_invocation certificate
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded value ->
               let (input, p) = value in
               let (theta, rho) = p in
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    cfg_work_within_work limits decoded.cfg_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            cfg_source_binding_work input model decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    cfg_lr_diagnostic_finite_work input theta
                                      rho decoded.cfg_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((LRInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((LRUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((LRUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((LRInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((LRInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((LRUnknown CfgInput), consumer_zero)))
     else ((LRUnknown CfgDocumentLimit), consumer_zero))

(** val cfg_source_lr_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> lr_result **)

let cfg_source_lr_diagnostic_bytes limits source model certificate =
  fst (cfg_source_lr_diagnostic_bytes_work limits source model certificate)

(** val memory_diagnostic_bytes_work :
    collecting_limits -> char list -> char list -> char list ->
    memory_result * consumer_work **)

let memory_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes =
  let documents =
    budget_documents_work limits program_bytes model_bytes certificate_bytes
  in
  consumer_charge { consumer_documents = (snd documents); consumer_decoding =
    Big_int_Z.zero_big_int; consumer_budget = Big_int_Z.zero_big_int;
    consumer_binding = Big_int_Z.zero_big_int; consumer_validation =
    validation_zero }
    (if fst documents
     then let inputs =
            memory_decode_inputs_work input_conversion_invocation
              program_bytes model_bytes
          in
          let packet =
            memory_decode_packet_work input_conversion_invocation
              certificate_bytes
          in
          consumer_charge { consumer_documents = Big_int_Z.zero_big_int;
            consumer_decoding = (add (snd inputs) (snd packet));
            consumer_budget = Big_int_Z.zero_big_int; consumer_binding =
            Big_int_Z.zero_big_int; consumer_validation = validation_zero }
            (match fst inputs with
             | NumericInputDecoded input ->
               (match fst packet with
                | NumericInputDecoded decoded ->
                  let budget =
                    memory_work_within_work limits
                      decoded.memory_packet_certificate
                  in
                  consumer_charge { consumer_documents =
                    Big_int_Z.zero_big_int; consumer_decoding =
                    Big_int_Z.zero_big_int; consumer_budget = (snd budget);
                    consumer_binding = Big_int_Z.zero_big_int;
                    consumer_validation = validation_zero }
                    (if fst budget
                     then let binding =
                            memory_packet_bound_work program_bytes
                              model_bytes decoded
                          in
                          consumer_charge { consumer_documents =
                            Big_int_Z.zero_big_int; consumer_decoding =
                            Big_int_Z.zero_big_int; consumer_budget =
                            Big_int_Z.zero_big_int; consumer_binding =
                            (snd binding); consumer_validation =
                            validation_zero }
                            (if fst binding
                             then let result =
                                    memory_validation_finite input
                                      decoded.memory_packet_certificate
                                  in
                                  ((fst result), { consumer_documents =
                                  Big_int_Z.zero_big_int; consumer_decoding =
                                  Big_int_Z.zero_big_int; consumer_budget =
                                  Big_int_Z.zero_big_int; consumer_binding =
                                  Big_int_Z.zero_big_int;
                                  consumer_validation = (snd result) })
                             else ((MemoryInvalidEvidence CfgIdentity),
                                    consumer_zero))
                     else ((MemoryUnknown CfgWorkLimit), consumer_zero))
                | NumericInputInvalid ->
                  ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
                | NumericInputUnsupported ->
                  ((MemoryUnknown CfgInput), consumer_zero))
             | NumericInputInvalid ->
               ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
             | NumericInputUnsupported ->
               (match fst packet with
                | NumericInputInvalid ->
                  ((MemoryInvalidEvidence CfgEncoding), consumer_zero)
                | _ -> ((MemoryUnknown CfgInput), consumer_zero)))
     else ((MemoryUnknown CfgDocumentLimit), consumer_zero))

(** val memory_diagnostic_bytes :
    collecting_limits -> char list -> char list -> char list -> memory_result **)

let memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes =
  fst
    (memory_diagnostic_bytes_work limits program_bytes model_bytes
      certificate_bytes)

(** val value_threshold_lower :
    Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec value_threshold_lower thresholds v =
  match thresholds with
  | [] -> word_minimum
  | t0 :: rest ->
    if Coq_Z.leb t0 v
    then Coq_Z.max t0 (value_threshold_lower rest v)
    else value_threshold_lower rest v

(** val value_threshold_upper :
    Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int **)

let rec value_threshold_upper thresholds v =
  match thresholds with
  | [] -> word_maximum
  | t0 :: rest ->
    if Coq_Z.leb v t0
    then Coq_Z.min t0 (value_threshold_upper rest v)
    else value_threshold_upper rest v

(** val value_widen_thresholds :
    Big_int_Z.big_int list -> signed_interval -> signed_interval ->
    signed_interval **)

let value_widen_thresholds thresholds a b =
  { interval_lower =
    (if Coq_Z.ltb b.interval_lower a.interval_lower
     then value_threshold_lower thresholds b.interval_lower
     else a.interval_lower);
    interval_upper =
    (if Coq_Z.ltb a.interval_upper b.interval_upper
     then value_threshold_upper thresholds b.interval_upper
     else a.interval_upper) }

(** val value_merge_thresholds :
    Big_int_Z.big_int list -> value_state -> value_state -> value_state **)

let value_merge_thresholds thresholds a b =
  { value_pc = a.value_pc; value_registers = (fun k ->
    value_widen_thresholds thresholds (a.value_registers k)
      (b.value_registers k));
    value_zero = a.value_zero }

(** val value_instruction_thresholds :
    loop_instruction -> Big_int_Z.big_int list **)

let value_instruction_thresholds = function
| LoopCompareZero _ ->
  (Big_int_Z.minus_big_int
    Big_int_Z.unit_big_int) :: (Big_int_Z.zero_big_int :: (Big_int_Z.unit_big_int :: []))
| LoopCompareImmediate (_, k) ->
  let t0 = word_wrap k in
  (Coq_Z.sub t0 Big_int_Z.unit_big_int) :: (t0 :: ((Coq_Z.add t0
                                                     Big_int_Z.unit_big_int) :: []))
| _ -> []

(** val order_flags_same : bool option -> bool option -> bool **)

let order_flags_same x y =
  match x with
  | Some a -> (match y with
               | Some b -> eqb0 a b
               | None -> false)
  | None -> (match y with
             | Some _ -> false
             | None -> true)

(** val order_value_same : order_value -> order_value -> bool **)

let order_value_same a b =
  (&&)
    ((&&) (value_same a.order_value_core b.order_value_core)
      (order_flags_same a.order_value_signed b.order_value_signed))
    (order_flags_same a.order_value_unsigned b.order_value_unsigned)

(** val order_value_merge :
    Big_int_Z.big_int list -> order_value -> order_value -> order_value **)

let order_value_merge thresholds a b =
  { order_value_core =
    (value_merge_thresholds thresholds a.order_value_core b.order_value_core);
    order_value_signed = a.order_value_signed; order_value_unsigned =
    a.order_value_unsigned }

(** val order_value_insert :
    Big_int_Z.big_int list -> order_value -> order_value list -> order_value
    list **)

let rec order_value_insert thresholds a = function
| [] -> a :: []
| b :: rest ->
  if order_value_same b a
  then (order_value_merge thresholds b a) :: rest
  else b :: (order_value_insert thresholds a rest)

(** val order_value_expand :
    Big_int_Z.big_int list -> (Big_int_Z.big_int -> order_instruction option)
    -> order_value list -> order_value list **)

let order_value_expand thresholds program frozen =
  fold_left (fun rows a ->
    match order_successors program a with
    | Some outputs ->
      fold_left (fun acc b -> order_value_insert thresholds b acc) outputs
        rows
    | None -> rows) frozen frozen

(** val order_value_iterate :
    Big_int_Z.big_int -> Big_int_Z.big_int list -> (Big_int_Z.big_int ->
    order_instruction option) -> Big_int_Z.big_int -> order_value ->
    order_value list -> order_value list option **)

let rec order_value_iterate fuel thresholds program exit initial rows =
  if order_check program exit initial rows
  then Some rows
  else ((fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
          (fun _ -> None)
          (fun remaining ->
          order_value_iterate remaining thresholds program exit initial
            (order_value_expand thresholds program rows))
          fuel)

(** val order_value_analyze :
    Big_int_Z.big_int -> Big_int_Z.big_int list -> (Big_int_Z.big_int ->
    order_instruction option) -> Big_int_Z.big_int -> order_value ->
    order_value list option **)

let order_value_analyze fuel thresholds program exit initial =
  order_value_iterate fuel thresholds program exit initial (initial :: [])

(** val order_program_thresholds :
    (Big_int_Z.big_int * order_instruction) list -> Big_int_Z.big_int list **)

let order_program_thresholds code =
  Big_int_Z.zero_big_int :: (flat_map (fun entry ->
                              match snd entry with
                              | OrderBase ins ->
                                value_instruction_thresholds ins
                              | OrderBranch (_, _) -> []) code)

(** val potential_raise :
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let potential_raise offsets pc needed =
  (pc,
    (Coq_Z.max needed (potential_offset offsets pc))) :: (filter (fun pair ->
                                                           negb
                                                             (Coq_Z.eqb
                                                               (fst pair) pc))
                                                           offsets)

(** val potential_registers : register_name list **)

let potential_registers =
  R0 :: (R1 :: (R2 :: (R3 :: (R4 :: (R5 :: (R6 :: (R7 :: (R8 :: (R9 :: (R10 :: (R11 :: (R12 :: (R13 :: (R14 :: []))))))))))))))

(** val affine_seed :
    (register_name * Big_int_Z.big_int) list -> value_state list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let affine_seed terms rows =
  fold_left (fun offsets a ->
    let pc = a.value_pc in
    let lower = Coq_Z.opp (affine_lower terms a.value_registers) in
    if existsb (fun pair -> Coq_Z.eqb (fst pair) pc) offsets
    then potential_raise offsets pc lower
    else (pc, lower) :: offsets) rows []

(** val affine_coefficients : Big_int_Z.big_int list **)

let affine_coefficients =
  Big_int_Z.unit_big_int :: ((Big_int_Z.minus_big_int
    Big_int_Z.unit_big_int) :: ((Big_int_Z.mult_int_big_int 2
    Big_int_Z.unit_big_int) :: ((Big_int_Z.minus_big_int
    (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: [])))

(** val affine_pairs : register_name list -> affine_terms list **)

let rec affine_pairs = function
| [] -> []
| r :: rest ->
  app
    (flat_map (fun s ->
      flat_map (fun c ->
        map (fun d -> (r, c) :: ((s, d) :: [])) affine_coefficients)
        affine_coefficients)
      rest)
    (affine_pairs rest)

(** val affine_candidates : (register_name * Big_int_Z.big_int) list list **)

let affine_candidates =
  app (map (fun r -> (r, Big_int_Z.unit_big_int) :: []) potential_registers)
    (app
      (flat_map (fun c -> map (fun r -> (r, c) :: []) potential_registers)
        ((Big_int_Z.minus_big_int
        Big_int_Z.unit_big_int) :: ((Big_int_Z.mult_int_big_int 2
        Big_int_Z.unit_big_int) :: ((Big_int_Z.minus_big_int
        (Big_int_Z.mult_int_big_int 2 Big_int_Z.unit_big_int)) :: []))))
      (affine_pairs potential_registers))

(** val order_relax_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
    -> (register_name * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let order_relax_row program sites terms offsets a =
  let v = a.order_value_core in
  let offsets' =
    potential_raise offsets v.value_pc
      (Coq_Z.opp (affine_lower terms v.value_registers))
  in
  (match program v.value_pc with
   | Some ins ->
     (match order_effects terms a ins with
      | Some effects ->
        fold_left (fun acc e ->
          potential_raise acc v.value_pc
            (Coq_Z.add (Coq_Z.add (potential_offset acc (snd e)) (fst e))
              (potential_charge sites v.value_pc)))
          effects offsets'
      | None -> offsets')
   | None -> offsets')

(** val order_relax :
    Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    order_value list -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let rec order_relax fuel program sites terms rows offsets =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> offsets)
    (fun rest ->
    order_relax rest program sites terms rows
      (fold_left (order_relax_row program sites terms) rows offsets))
    fuel

(** val order_candidate :
    Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
    Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
    order_value -> order_value list -> affine_witness **)

let order_candidate fuel program sites raw initial rows =
  let terms = affine_normalize raw in
  let offsets =
    order_relax fuel program sites terms rows
      (affine_seed terms (map (fun o -> o.order_value_core) rows))
  in
  { affine_witness_terms = terms; affine_witness_offsets = offsets;
  affine_witness_upper =
  (Coq_Z.max Big_int_Z.zero_big_int
    (Coq_Z.add (affine_upper terms initial.order_value_core.value_registers)
      (potential_offset offsets initial.order_value_core.value_pc))) }

(** val order_try :
    Big_int_Z.big_int -> (register_name * Big_int_Z.big_int) list list ->
    Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
    Big_int_Z.big_int -> order_value -> order_value list -> Big_int_Z.big_int
    list -> affine_witness option **)

let rec order_try budget candidates fuel program exit initial rows sites =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> None)
    (fun remaining ->
    match candidates with
    | [] -> None
    | terms :: rest ->
      let witness = order_candidate fuel program sites terms initial rows in
      if order_witness_check program exit initial rows sites witness
      then Some witness
      else order_try remaining rest fuel program exit initial rows sites)
    budget

(** val order_infer :
    Big_int_Z.big_int -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
    order_instruction option) -> Big_int_Z.big_int -> order_value ->
    order_value list -> Big_int_Z.big_int list -> affine_witness option **)

let order_infer budget fuel program exit initial rows sites =
  order_try budget affine_candidates fuel program exit initial rows sites

(** val order_progress_relax_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
    -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let order_progress_relax_row program sites ranks a =
  let pc = a.order_value_core.value_pc in
  if existsb (Coq_Z.eqb pc) sites
  then ranks
  else (match order_successors program a with
        | Some outputs ->
          fold_left (fun acc b ->
            potential_raise acc pc
              (Coq_Z.add Big_int_Z.unit_big_int
                (potential_offset acc b.order_value_core.value_pc)))
            outputs ranks
        | None -> ranks)

(** val order_progress_relax :
    Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
    Big_int_Z.big_int list -> order_value list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list **)

let rec order_progress_relax fuel program sites rows ranks =
  (fun fO fS n -> if Big_int_Z.sign_big_int n <= 0 then fO ()
  else fS (Big_int_Z.pred_big_int n))
    (fun _ -> ranks)
    (fun remaining ->
    order_progress_relax remaining program sites rows
      (fold_left (order_progress_relax_row program sites) rows ranks))
    fuel

(** val order_progress_infer :
    Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
    Big_int_Z.big_int -> order_value list -> Big_int_Z.big_int list ->
    ((Big_int_Z.big_int * Big_int_Z.big_int) list * Big_int_Z.big_int) option **)

let order_progress_infer fuel program exit rows sites =
  let ranks = order_progress_relax fuel program sites rows [] in
  let cap =
    fold_left (fun bound a ->
      Coq_Z.max bound (potential_offset ranks a.order_value_core.value_pc))
      rows Big_int_Z.zero_big_int
  in
  if order_progress_check program exit rows sites ranks cap
  then Some (ranks, cap)
  else None

type location_forms = (Big_int_Z.big_int * affine_terms) list

(** val location_terms :
    location_forms -> Big_int_Z.big_int ->
    (register_name * Big_int_Z.big_int) list **)

let rec location_terms forms pc =
  match forms with
  | [] -> []
  | p0 :: rest ->
    let (p, terms) = p0 in
    if Coq_Z.eqb pc p then affine_normalize terms else location_terms rest pc

(** val affine_delta :
    (register_name * Big_int_Z.big_int) list ->
    (register_name * Big_int_Z.big_int) list ->
    (register_name * Big_int_Z.big_int) list **)

let affine_delta after before =
  affine_normalize
    (app after (map (fun rc -> ((fst rc), (Coq_Z.opp (snd rc)))) before))

(** val location_effects :
    location_forms -> order_value -> order_instruction ->
    (Big_int_Z.big_int * Big_int_Z.big_int) list option **)

let location_effects forms a ins =
  let before = location_terms forms a.order_value_core.value_pc in
  (match order_effects before a ins with
   | Some effects ->
     (match order_successors (fun _ -> Some ins) a with
      | Some outputs ->
        if forallb (fun b ->
             affine_valid
               (affine_delta
                 (location_terms forms b.order_value_core.value_pc) before))
             outputs
        then Some
               (flat_map (fun e ->
                 map (fun b ->
                   ((Coq_Z.add (fst e)
                      (affine_upper
                        (affine_delta
                          (location_terms forms b.order_value_core.value_pc)
                          before)
                        b.order_value_core.value_registers)),
                   (snd e)))
                   (filter (fun b ->
                     Coq_Z.eqb b.order_value_core.value_pc (snd e)) outputs))
                 effects)
        else None
      | None -> None)
   | None -> None)

(** val location_valid : location_forms -> bool **)

let location_valid forms =
  forallb (fun p -> affine_valid (snd p)) forms

(** val location_potential_row :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
    -> location_forms -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    order_value -> bool **)

let location_potential_row program sites forms offsets a =
  (&&)
    (Coq_Z.leb Big_int_Z.zero_big_int
      (Coq_Z.add
        (affine_lower (location_terms forms a.order_value_core.value_pc)
          a.order_value_core.value_registers)
        (potential_offset offsets a.order_value_core.value_pc)))
    (match program a.order_value_core.value_pc with
     | Some ins ->
       (match location_effects forms a ins with
        | Some effects ->
          forallb (fun e ->
            Coq_Z.leb
              (Coq_Z.add
                (Coq_Z.add (fst e) (potential_offset offsets (snd e)))
                (potential_charge sites a.order_value_core.value_pc))
              (potential_offset offsets a.order_value_core.value_pc))
            effects
        | None -> false)
     | None -> true)

(** val location_potential_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value -> order_value list -> Big_int_Z.big_int list ->
    location_forms -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
    Big_int_Z.big_int -> bool **)

let location_potential_check program exit initial rows sites forms offsets upper =
  (&&)
    ((&&)
      ((&&) (order_check program exit initial rows) (location_valid forms))
      (Coq_Z.leb
        (Coq_Z.add
          (affine_upper
            (location_terms forms initial.order_value_core.value_pc)
            initial.order_value_core.value_registers)
          (potential_offset offsets initial.order_value_core.value_pc))
        upper))
    (forallb (location_potential_row program sites forms offsets) rows)

type location_witness = { location_witness_forms : location_forms;
                          location_witness_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                     list;
                          location_witness_upper : Big_int_Z.big_int }

(** val location_witness_check :
    (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
    order_value -> order_value list -> Big_int_Z.big_int list ->
    location_witness -> bool **)

let location_witness_check program exit initial rows sites witness =
  location_potential_check program exit initial rows sites
    witness.location_witness_forms witness.location_witness_offsets
    witness.location_witness_upper
