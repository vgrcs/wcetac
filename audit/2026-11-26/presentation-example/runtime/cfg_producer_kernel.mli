
type __ = Obj.t

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> Big_int_Z.big_int

val app : 'a1 list -> 'a1 list -> 'a1 list

type comparison =
| Eq
| Lt
| Gt

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

type ('a, 'p) sigT =
| ExistT of 'a * 'p

val projT1 : ('a1, 'a2) sigT -> 'a1

val projT2 : ('a1, 'a2) sigT -> 'a2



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

val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val sub : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

val tail_add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val tail_addmul :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  Big_int_Z.big_int

val tail_mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val of_uint_acc : uint -> Big_int_Z.big_int -> Big_int_Z.big_int

val of_uint : uint -> Big_int_Z.big_int

val of_hex_uint_acc : uint0 -> Big_int_Z.big_int -> Big_int_Z.big_int

val of_hex_uint : uint0 -> Big_int_Z.big_int

val of_num_uint : uint1 -> Big_int_Z.big_int

val eqb0 : bool -> bool -> bool

val gmax : ('a1 -> 'a1 -> comparison) -> 'a1 -> 'a1 -> 'a1

module Nat :
 sig
  val pred : Big_int_Z.big_int -> Big_int_Z.big_int

  val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val leb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val ltb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val log2_iter :
    Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int -> Big_int_Z.big_int

  val log2 : Big_int_Z.big_int -> Big_int_Z.big_int

  val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool
 end

module Pos :
 sig
  val succ : Big_int_Z.big_int -> Big_int_Z.big_int

  val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val add_carry : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val pred_N : Big_int_Z.big_int -> Big_int_Z.big_int

  val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val iter : ('a1 -> 'a1) -> 'a1 -> Big_int_Z.big_int -> 'a1

  val div2 : Big_int_Z.big_int -> Big_int_Z.big_int

  val div2_up : Big_int_Z.big_int -> Big_int_Z.big_int

  val compare_cont :
    comparison -> Big_int_Z.big_int -> Big_int_Z.big_int -> comparison

  val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison

  val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val coq_Nsucc_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_Ndouble : Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_land : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val ldiff : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lxor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Big_int_Z.big_int -> 'a1 -> 'a1

  val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int

  val of_succ_nat : Big_int_Z.big_int -> Big_int_Z.big_int
 end

module Coq_Pos :
 sig
  val succ : Big_int_Z.big_int -> Big_int_Z.big_int

  val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val add_carry : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val pred_N : Big_int_Z.big_int -> Big_int_Z.big_int

  val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val iter : ('a1 -> 'a1) -> 'a1 -> Big_int_Z.big_int -> 'a1

  val compare_cont :
    comparison -> Big_int_Z.big_int -> Big_int_Z.big_int -> comparison

  val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison

  val coq_Nsucc_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_Ndouble : Big_int_Z.big_int -> Big_int_Z.big_int

  val ldiff : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val size : Big_int_Z.big_int -> Big_int_Z.big_int

  val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val of_uint_acc : uint -> Big_int_Z.big_int -> Big_int_Z.big_int

  val of_uint : uint -> Big_int_Z.big_int

  val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool
 end

module N :
 sig
  val succ_pos : Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_land : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val ldiff : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lxor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int
 end

module Coq_N :
 sig
  val succ_pos : Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_land : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val ldiff : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int

  val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val seq : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int list

val nth : Big_int_Z.big_int -> 'a1 list -> 'a1 -> 'a1

val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool

val nth_error : 'a1 list -> Big_int_Z.big_int -> 'a1 option

val rev_append : 'a1 list -> 'a1 list -> 'a1 list

val concat : 'a1 list list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list

module Z :
 sig
  val double : Big_int_Z.big_int -> Big_int_Z.big_int

  val succ_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pow_pos : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pow : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int
 end

module Coq_Z :
 sig
  val double : Big_int_Z.big_int -> Big_int_Z.big_int

  val succ_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val pred_double : Big_int_Z.big_int -> Big_int_Z.big_int

  val pos_sub : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val add : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val opp : Big_int_Z.big_int -> Big_int_Z.big_int

  val sub : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val mul : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pow_pos : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pow : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val compare : Big_int_Z.big_int -> Big_int_Z.big_int -> comparison

  val leb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val ltb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val eqb : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val max : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val min : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val to_nat : Big_int_Z.big_int -> Big_int_Z.big_int

  val of_nat : Big_int_Z.big_int -> Big_int_Z.big_int

  val of_N : Big_int_Z.big_int -> Big_int_Z.big_int

  val to_pos : Big_int_Z.big_int -> Big_int_Z.big_int

  val pos_div_eucl :
    Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int

  val div_eucl :
    Big_int_Z.big_int -> Big_int_Z.big_int ->
    Big_int_Z.big_int * Big_int_Z.big_int

  val div : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val modulo : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val div2 : Big_int_Z.big_int -> Big_int_Z.big_int

  val shiftl : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val shiftr : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_land : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val coq_lxor : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val pred : Big_int_Z.big_int -> Big_int_Z.big_int

  val of_uint : uint -> Big_int_Z.big_int

  val of_int : signed_int -> Big_int_Z.big_int

  val odd : Big_int_Z.big_int -> bool

  val log2 : Big_int_Z.big_int -> Big_int_Z.big_int

  val testbit : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val ldiff : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val eq_dec : Big_int_Z.big_int -> Big_int_Z.big_int -> bool

  val setbit : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val clearbit : Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

  val lnot : Big_int_Z.big_int -> Big_int_Z.big_int

  val ones : Big_int_Z.big_int -> Big_int_Z.big_int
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

val bounded_annotation :
  'a1 invariant_evidence -> Big_int_Z.big_int -> 'a1 option

val check_coverage :
  ('a1 -> 'a1 -> bool) -> 'a1 invariant_evidence -> 'a1 option list ->
  Big_int_Z.big_int option list -> bool

val check_annotation :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
  Big_int_Z.big_int -> bool

val check_invariant :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence -> bool

val lsl0 : Uint63.t -> Uint63.t -> Uint63.t

val lsr0 : Uint63.t -> Uint63.t -> Uint63.t

val land0 : Uint63.t -> Uint63.t -> Uint63.t

val lor0 : Uint63.t -> Uint63.t -> Uint63.t

val sub0 : Uint63.t -> Uint63.t -> Uint63.t

val eqb1 : Uint63.t -> Uint63.t -> bool

val ltb0 : Uint63.t -> Uint63.t -> bool

val size0 : Big_int_Z.big_int

val is_zero : Uint63.t -> bool

val is_even : Uint63.t -> bool

val to_Z_rec : Big_int_Z.big_int -> Uint63.t -> Big_int_Z.big_int

val to_Z : Uint63.t -> Big_int_Z.big_int

val of_pos_rec : Big_int_Z.big_int -> Big_int_Z.big_int -> Uint63.t

val of_pos : Big_int_Z.big_int -> Uint63.t

val of_Z : Big_int_Z.big_int -> Uint63.t

val wB : Big_int_Z.big_int

type 'a array = 'a Parray.t

val make : Uint63.t -> 'a1 -> 'a1 array

val get : 'a1 array -> Uint63.t -> 'a1

val set : 'a1 array -> Uint63.t -> 'a1 -> 'a1 array

val length0 : 'a1 array -> Uint63.t

val count_array_index : Big_int_Z.big_int -> Uint63.t

val count_array_length : 'a1 array -> Big_int_Z.big_int

val count_array_get : 'a1 array -> Big_int_Z.big_int -> 'a1

val count_array_dimension_ok : Big_int_Z.big_int -> bool

val count_array_set : 'a1 array -> Big_int_Z.big_int -> 'a1 -> 'a1 array

val count_array_fill : 'a1 list -> Big_int_Z.big_int -> 'a1 array -> 'a1 array

val count_array_of_list : 'a1 -> 'a1 list -> 'a1 array option

val count_scan_with_work :
  ('a1 -> bool * Big_int_Z.big_int) -> 'a1 list -> bool * Big_int_Z.big_int

type 'a immutable_invariant_arrays = { invariant_array_entry : Big_int_Z.big_int;
                                       invariant_array_annotations : 
                                       'a option array;
                                       invariant_array_coverage : Big_int_Z.big_int
                                                                  option list
                                                                  option array }

val invariant_array_lookup :
  'a1 option array -> Big_int_Z.big_int -> 'a1 option

val invariant_array_evidence :
  'a1 immutable_invariant_arrays -> 'a1 invariant_evidence

val invariant_array_shape_ok : 'a1 immutable_invariant_arrays -> bool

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

val local_work_zero : invariant_local_work

val local_work_add :
  invariant_local_work -> invariant_local_work -> invariant_local_work

val local_work_units : invariant_local_work -> Big_int_Z.big_int

val coverage_detailed :
  ('a1 -> 'a1 -> bool) -> 'a1 invariant_evidence -> 'a1 option list ->
  Big_int_Z.big_int option list -> bool * invariant_local_work

val annotation_detailed :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
  Big_int_Z.big_int -> invariant_result * invariant_local_work

val rows_detailed :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
  Big_int_Z.big_int -> Big_int_Z.big_int ->
  invariant_result * invariant_local_work

val invariant_detailed :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 invariant_evidence ->
  invariant_result * invariant_local_work

val invariant_array_detailed :
  ('a1, 'a2) invariant_interface -> 'a1 -> 'a2 immutable_invariant_arrays ->
  invariant_result * invariant_local_work

type timing_operation_work = { timing_successors : Big_int_Z.big_int;
                               timing_terminals : Big_int_Z.big_int;
                               timing_charges : Big_int_Z.big_int }

val timing_operation_zero : timing_operation_work

val timing_operation_add :
  timing_operation_work -> timing_operation_work -> timing_operation_work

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

val validationWork :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  validation_work

val validation_record_invariants :
  invariant_local_work -> invariant_local_work -> validation_work ->
  validation_work

val validation_record_timing :
  timing_operation_work -> validation_work -> validation_work

val validation_zero : validation_work

val validation_add : validation_work -> validation_work -> validation_work

val validation_charge :
  validation_work -> ('a1 * validation_work) -> 'a1 * validation_work

type consumer_work = { consumer_documents : Big_int_Z.big_int;
                       consumer_decoding : Big_int_Z.big_int;
                       consumer_budget : Big_int_Z.big_int;
                       consumer_binding : Big_int_Z.big_int;
                       consumer_validation : validation_work }

val consumer_zero : consumer_work

val consumer_add : consumer_work -> consumer_work -> consumer_work

val consumer_charge :
  consumer_work -> ('a1 * consumer_work) -> 'a1 * consumer_work

val zero : char

val one : char

val shift : bool -> char -> char

val ascii_of_pos : Big_int_Z.big_int -> char

val ascii_of_N : Big_int_Z.big_int -> char

val ascii_of_nat : Big_int_Z.big_int -> char

val n_of_digits : bool list -> Big_int_Z.big_int

val n_of_ascii : char -> Big_int_Z.big_int

val nat_of_ascii : char -> Big_int_Z.big_int

val eqb2 : char list -> char list -> bool

val length1 : char list -> Big_int_Z.big_int

val string_of_list_ascii : char list -> char list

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

val register_tag : register_name -> Big_int_Z.big_int

val canonical_register : register_name -> register_name

val register_key : register_name -> Big_int_Z.big_int

val register_eqb : register_name -> register_name -> bool

type 'a register_file = Big_int_Z.big_int -> 'a

val register_read : 'a1 register_file -> register_name -> 'a1

val register_write :
  'a1 register_file -> register_name -> 'a1 -> 'a1 register_file

type pc_operand_error =
| MissingOccurrence
| UnsupportedOccurrenceAddress

type pc_operand_result =
| PcOperand of Big_int_Z.big_int
| PcUnknown of pc_operand_error

type instruction_occurrence = { occurrence_number : Big_int_Z.big_int;
                                occurrence_address : Big_int_Z.big_int }

val occurrence_pc : instruction_occurrence option -> pc_operand_result

type q = { qnum : Big_int_Z.big_int; qden : Big_int_Z.big_int }

val inject_Z : Big_int_Z.big_int -> q

val qcompare : q -> q -> comparison

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

val qplus : q -> q -> q

val qmult : q -> q -> q

val qopp : q -> q

val qminus : q -> q -> q

val qinv : q -> q

val qdiv : q -> q -> q

val qmax : q -> q -> q

val word_modulus : Big_int_Z.big_int

val word_minimum : Big_int_Z.big_int

val word_maximum : Big_int_Z.big_int

val word_unsigned : Big_int_Z.big_int -> Big_int_Z.big_int

val word_to_signed : Big_int_Z.big_int -> Big_int_Z.big_int

val word_wrap : Big_int_Z.big_int -> Big_int_Z.big_int

val word_bucket : Big_int_Z.big_int -> Big_int_Z.big_int

type signed_interval = { interval_lower : Big_int_Z.big_int;
                         interval_upper : Big_int_Z.big_int }

val interval_join : signed_interval -> signed_interval -> signed_interval

val machine_range :
  Big_int_Z.big_int -> Big_int_Z.big_int -> signed_interval option

val interval_add :
  signed_interval -> signed_interval -> signed_interval option

val interval_sub :
  signed_interval -> signed_interval -> signed_interval option

val interval_product_lower :
  signed_interval -> signed_interval -> Big_int_Z.big_int

val interval_product_upper :
  signed_interval -> signed_interval -> Big_int_Z.big_int

val interval_mul :
  signed_interval -> signed_interval -> signed_interval option

val interval_complement : signed_interval -> signed_interval

type bit_masks = { must_bits : Big_int_Z.big_int; may_bits : Big_int_Z.big_int }

val masks_join : bit_masks -> bit_masks -> bit_masks

val masks_and : bit_masks -> bit_masks -> bit_masks

val masks_or : bit_masks -> bit_masks -> bit_masks

val masks_xor : bit_masks -> bit_masks -> bit_masks

val differing_width :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val piece_masks : Big_int_Z.big_int -> Big_int_Z.big_int -> bit_masks

val interval_known_bits : signed_interval -> bit_masks

type bit_operation =
| BitsAnd
| BitsOr
| BitsXor

val apply_bit_masks : bit_operation -> bit_masks -> bit_masks -> bit_masks

val interval_bit_masks :
  bit_operation -> signed_interval -> signed_interval -> bit_masks

val masks_signed_hull : bit_masks -> signed_interval

val interval_bitwise :
  bit_operation -> signed_interval -> signed_interval -> signed_interval

val interval_bic : signed_interval -> signed_interval -> signed_interval

val shift_admitted : Big_int_Z.big_int -> bool

val interval_lsl :
  signed_interval -> Big_int_Z.big_int -> signed_interval option

val interval_asr :
  signed_interval -> Big_int_Z.big_int -> signed_interval option

val lsr_piece :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  signed_interval

val interval_lsr :
  signed_interval -> Big_int_Z.big_int -> signed_interval option

type shift_operation =
| ShiftLSL
| ShiftLSR
| ShiftASR

val interval_shift :
  shift_operation -> signed_interval -> Big_int_Z.big_int -> signed_interval
  option

val register_amounts : signed_interval -> Big_int_Z.big_int list

val shift_collect :
  shift_operation -> signed_interval -> Big_int_Z.big_int list ->
  signed_interval option

val interval_register_shift :
  shift_operation -> signed_interval -> signed_interval -> signed_interval
  option

val immediate_shift_admitted : shift_operation -> Big_int_Z.big_int -> bool

val interval_immediate_shift :
  shift_operation -> signed_interval -> Big_int_Z.big_int -> signed_interval
  option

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

val machine_numeric_register : register_name -> bool

val machine_operand_admitted : machine_word_operand -> bool

val machine_numeric_admitted : machine_numeric_instruction -> bool

val machine_operand_names : machine_word_operand -> register_name list

val machine_source_names : machine_numeric_instruction -> register_name list

val machine_write_names : machine_numeric_instruction -> register_name list

val machine_register_keys : register_name list -> Big_int_Z.big_int list

val machine_dependency_keys :
  machine_numeric_instruction -> Big_int_Z.big_int list

val machine_interval_valid : signed_interval -> bool

val machine_singleton : Big_int_Z.big_int -> signed_interval

val machine_read_abstract :
  instruction_occurrence option -> signed_interval register_file ->
  register_name -> signed_interval option

val machine_operand_abstract :
  instruction_occurrence option -> signed_interval register_file ->
  machine_word_operand -> signed_interval option

val machine_binary_abstract :
  machine_binary -> signed_interval -> signed_interval -> signed_interval
  option

val machine_high_product :
  signed_interval -> signed_interval -> signed_interval

type 'a machine_results = (register_name * 'a) list

val machine_eval_abstract :
  instruction_occurrence option -> signed_interval register_file ->
  machine_numeric_instruction -> signed_interval machine_results option

val machine_commit :
  'a1 register_file -> 'a1 machine_results -> 'a1 register_file

val uint_of_char : char -> uint option -> uint option

module NilEmpty :
 sig
  val uint_of_string : char list -> uint option
 end

module NilZero :
 sig
  val uint_of_string : char list -> uint option

  val int_of_string : char list -> signed_int option
 end

val wire_has_tokens_with_work :
  Big_int_Z.big_int -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int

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

val flow_supply : flow_graph -> Big_int_Z.big_int -> q

type array_construction_work = { construction_list_nodes : Big_int_Z.big_int;
                                 construction_writes : Big_int_Z.big_int;
                                 construction_requested_slots : Big_int_Z.big_int }

val construction_length : 'a1 list -> Big_int_Z.big_int * Big_int_Z.big_int

val construction_fill :
  'a1 list -> Big_int_Z.big_int -> 'a1 array -> 'a1
  array * (Big_int_Z.big_int * Big_int_Z.big_int)

val count_array_of_list_work :
  'a1 -> 'a1 list -> 'a1 array option * array_construction_work

val construction_zero : array_construction_work

val construction_add :
  array_construction_work -> array_construction_work ->
  array_construction_work

val construction_map :
  ('a1 -> 'a2) -> 'a1 list -> 'a2 list * Big_int_Z.big_int

val flow_columns_shape_work :
  Big_int_Z.big_int -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int

val flow_input_shape_work :
  flow_graph -> flow_witness -> bool * Big_int_Z.big_int

val flow_array_index : Big_int_Z.big_int -> Uint63.t

val flow_array_length : 'a1 array -> Big_int_Z.big_int

val flow_array_get : 'a1 array -> Big_int_Z.big_int -> 'a1

type flow_array_witness = { flow_array_columns : Uint63.t array;
                            flow_array_primal : q array;
                            flow_array_potential : q array;
                            flow_array_lower : q array;
                            flow_array_upper : q array; flow_array_claimed : 
                            q }

val flow_array_x : flow_array_witness -> Big_int_Z.big_int -> q

val flow_array_p : flow_array_witness -> Big_int_Z.big_int -> q

val flow_array_l : flow_array_witness -> Big_int_Z.big_int -> q

val flow_array_u : flow_array_witness -> Big_int_Z.big_int -> q

val flow_array_add : q array -> Big_int_Z.big_int -> q -> q array

val flow_array_edge_balance : q array -> flow_edge -> q -> q array

type flow_array_scan_result = { flow_array_scan_ok : bool;
                                flow_array_balances : q array;
                                flow_array_seen : bool array;
                                flow_array_primal_sum : q;
                                flow_array_dual_sum : q;
                                flow_array_edge_visits : Big_int_Z.big_int }

val flow_array_edge_ok :
  Big_int_Z.big_int -> flow_array_witness -> Big_int_Z.big_int -> flow_edge
  -> bool array -> bool

val flow_array_step :
  Big_int_Z.big_int -> flow_array_witness -> Big_int_Z.big_int -> flow_edge
  -> flow_array_scan_result -> flow_array_scan_result

val flow_array_scan :
  Big_int_Z.big_int -> flow_array_witness -> flow_edge list ->
  Big_int_Z.big_int -> flow_array_scan_result -> flow_array_scan_result

val flow_array_initial :
  Big_int_Z.big_int -> Big_int_Z.big_int -> flow_array_scan_result

type flow_conversion_work = { flow_shape_nodes : Big_int_Z.big_int;
                              flow_column_map_nodes : Big_int_Z.big_int;
                              flow_array_construction : array_construction_work }

val flow_array_witness_of_list_work :
  flow_graph -> flow_witness -> flow_array_witness
  option * flow_conversion_work

val wire_space : char -> bool

val wire_words : char list -> char list -> char list list

val wire_integer : char list -> Big_int_Z.big_int option

val wire_integers : char list list -> Big_int_Z.big_int list option

type 'a parser0 =
  Big_int_Z.big_int list -> ('a * Big_int_Z.big_int list) option

val pbind : 'a1 parser0 -> ('a1 -> 'a2 parser0) -> 'a2 parser0

val preturn : 'a1 -> 'a1 parser0

val read_z : Big_int_Z.big_int parser0

val read_nat : Big_int_Z.big_int parser0

val read_size_with_work :
  Big_int_Z.big_int list -> (Big_int_Z.big_int * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_size : Big_int_Z.big_int parser0

val read_q : q parser0

val read_many : Big_int_Z.big_int -> 'a1 parser0 -> 'a1 list parser0

val rename_occurrence :
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> instruction_occurrence ->
  instruction_occurrence

val occurrence_rank :
  Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int

type retirement_instruction =
| RetirementNumeric of machine_numeric_instruction
| RetirementBranch of Big_int_Z.big_int
| RetirementBranchLink of Big_int_Z.big_int

val retirement_instruction_admitted : retirement_instruction -> bool

val retirement_write_names : retirement_instruction -> register_name list

val retirement_writes_pc : retirement_instruction -> bool

type retirement_image = Big_int_Z.big_int -> retirement_instruction option

val retirement_lookup :
  retirement_image -> instruction_occurrence -> retirement_instruction option

type 'a retirement_result = { retirement_registers : 'a register_file;
                              retirement_next_pc : Big_int_Z.big_int }

val retirement_finish_abstract :
  signed_interval register_file -> Big_int_Z.big_int -> signed_interval
  retirement_result

type ('address, 'value) age_cache =
  'address -> (Big_int_Z.big_int * 'value) option

val cache_keep :
  Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 -> (Big_int_Z.big_int * 'a1)
  option

val cache_hit : ('a1, 'a2) age_cache -> 'a1 -> bool

val cache_must_access :
  ('a1 -> 'a1 -> bool) -> Big_int_Z.big_int -> ('a1 -> 'a2) -> ('a1, 'a2)
  age_cache -> 'a1 -> ('a1, 'a2) age_cache

type lr_busy_block = { lr_busy_base : q; lr_busy_work : q }

type lr_service_state = { lr_service_clock : q;
                          lr_service_block : lr_busy_block }

val lr_service_initial : q -> lr_service_state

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

val machine_round_slot_list : machine_round_slots -> machine_round_slot list

val machine_round_phase_eqb :
  machine_round_phase -> machine_round_phase -> bool

val machine_round_instruction :
  machine_round_model -> instruction_occurrence ->
  machine_numeric_instruction option

val machine_round_register_eq_dec : register_name -> register_name -> bool

val machine_round_is_old_done : machine_round_slot -> bool

val machine_round_find_slot :
  (machine_round_slot -> bool) -> machine_round_slot list ->
  Big_int_Z.big_int -> Big_int_Z.big_int option

val machine_round_reuse_index :
  machine_round_slots -> Big_int_Z.big_int option

val machine_round_oldest_di :
  machine_round_slot list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) option

val machine_round_decode_index :
  machine_round_slots -> Big_int_Z.big_int option

val machine_round_slot_reservations :
  machine_round_model -> machine_round_slot -> Big_int_Z.big_int list

val machine_round_chosen :
  Big_int_Z.big_int option -> Big_int_Z.big_int -> bool

type 'a numeric_input_result =
| NumericInputDecoded of 'a
| NumericInputInvalid
| NumericInputUnsupported

val numeric_register_table : register_name list

val numeric_read_register : register_name parser0

val numeric_register_token : register_name -> Big_int_Z.big_int

val numeric_decode_document :
  Big_int_Z.big_int -> 'a1 parser0 -> char list -> 'a1 numeric_input_result

type asm_operand =
| AsmName of char list
| AsmInteger of Big_int_Z.big_int
| AsmImmediate of Big_int_Z.big_int
| AsmShift of char list * asm_operand
| AsmAddress of char list * Big_int_Z.big_int

type asm_statement =
| AsmLabel of char list
| AsmCommand of char list * asm_operand list

val assembly_register_names : (char list * register_name) list

val assembly_lookup : char list -> (char list * 'a1) list -> 'a1 option

val assembly_register : asm_operand -> register_name option

val assembly_word_literalb : Big_int_Z.big_int -> bool

type assembly_lexeme =
| AsmLexName of char list
| AsmLexInteger of Big_int_Z.big_int
| AsmLexHash
| AsmLexComma
| AsmLexColon
| AsmLexEol
| AsmLexLeftBracket
| AsmLexRightBracket

val assembly_ascii_between :
  Big_int_Z.big_int -> Big_int_Z.big_int -> char -> bool

val assembly_digit : char -> bool

val assembly_name_start : char -> bool

val assembly_name_continue : char -> bool

val assembly_space : char -> bool

val assembly_comment_char : char -> bool

val assembly_punctuation : char -> assembly_lexeme option

val assembly_numeric_boundary : char list -> bool

val assembly_span : (char -> bool) -> char list -> char list * char list

val assembly_digit_value : char -> Big_int_Z.big_int

val assembly_decimal_fold :
  char list -> Big_int_Z.big_int -> Big_int_Z.big_int

val assembly_read_unsigned :
  char list -> char list -> (assembly_lexeme option * char list) option

val assembly_next :
  char -> char list -> (assembly_lexeme option * char list) option

val assembly_lex_fuel :
  Big_int_Z.big_int -> char list -> assembly_lexeme list numeric_input_result

val assembly_lex : char list -> assembly_lexeme list numeric_input_result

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

val numberedAlphabet : 'a1 numbered -> 'a1 alphabet

type 'x arrows_right = __

module Coq__2 : sig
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
include module type of struct include Coq__2 end

module Gram :
 sig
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

  val terminalNum : terminal numbered

  val coq_TerminalAlph : terminal alphabet

  type nonterminal' =
  | Coq_argument'nt
  | Coq_arguments'nt
  | Coq_document'nt
  | Coq_lines'nt
  | Coq_operands'nt
  | Coq_statement'nt

  type nonterminal = nonterminal'

  val nonterminalNum : nonterminal numbered

  val coq_NonTerminalAlph : nonterminal alphabet

  type symbol =
  | T of terminal
  | NT of nonterminal

  val symbol_rect : (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1

  val symbol_rec : (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1

  val coq_SymbolAlph : symbol alphabet

  type terminal_semantic_type = __

  type nonterminal_semantic_type = __

  type symbol_semantic_type = __

  type token = Coq__2.token

  val token_term : token -> terminal

  val token_sem : token -> symbol_semantic_type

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

  val productionNum : production numbered

  val coq_ProductionAlph : production alphabet

  val prod_contents :
    production -> (nonterminal * symbol list, symbol_semantic_type
    arrows_right) sigT

  val prod_lhs : production -> nonterminal

  val prod_rhs_rev : production -> symbol list

  val prod_action : production -> symbol_semantic_type arrows_right

  type parse_tree =
  | Terminal_pt of token
  | Non_terminal_pt of production * token list * parse_tree_list
  and parse_tree_list =
  | Nil_ptl
  | Cons_ptl of symbol list * token list * parse_tree_list * symbol
     * token list * parse_tree

  val parse_tree_rect :
    (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1) ->
    symbol -> token list -> parse_tree -> 'a1

  val parse_tree_rec :
    (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1) ->
    symbol -> token list -> parse_tree -> 'a1

  val parse_tree_list_rect :
    'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol ->
    token list -> parse_tree -> 'a1) -> symbol list -> token list ->
    parse_tree_list -> 'a1

  val parse_tree_list_rec :
    'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol ->
    token list -> parse_tree -> 'a1) -> symbol list -> token list ->
    parse_tree_list -> 'a1

  val pt_sem : symbol -> token list -> parse_tree -> symbol_semantic_type

  val ptl_sem :
    symbol list -> token list -> parse_tree_list -> 'a1 arrows_right -> 'a1

  val pt_size : symbol -> token list -> parse_tree -> Big_int_Z.big_int

  val ptl_size :
    symbol list -> token list -> parse_tree_list -> Big_int_Z.big_int
 end
module Coq__3 : module type of struct include Gram end

module Aut :
 sig
  module Gram :
   sig
    type terminal' = Gram.terminal' =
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

    val terminalNum : terminal numbered

    val coq_TerminalAlph : terminal alphabet

    type nonterminal' = Gram.nonterminal' =
    | Coq_argument'nt
    | Coq_arguments'nt
    | Coq_document'nt
    | Coq_lines'nt
    | Coq_operands'nt
    | Coq_statement'nt

    type nonterminal = nonterminal'

    val nonterminalNum : nonterminal numbered

    val coq_NonTerminalAlph : nonterminal alphabet

    type symbol = Gram.symbol =
    | T of terminal
    | NT of nonterminal

    val symbol_rect :
      (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1

    val symbol_rec :
      (terminal -> 'a1) -> (nonterminal -> 'a1) -> symbol -> 'a1

    val coq_SymbolAlph : symbol alphabet

    type terminal_semantic_type = __

    type nonterminal_semantic_type = __

    type symbol_semantic_type = __

    type token = Coq__2.token

    val token_term : token -> terminal

    val token_sem : token -> symbol_semantic_type

    type production' = Gram.production' =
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

    val productionNum : production numbered

    val coq_ProductionAlph : production alphabet

    val prod_contents :
      production -> (nonterminal * symbol list, symbol_semantic_type
      arrows_right) sigT

    val prod_lhs : production -> nonterminal

    val prod_rhs_rev : production -> symbol list

    val prod_action : production -> symbol_semantic_type arrows_right

    type parse_tree = Gram.parse_tree =
    | Terminal_pt of token
    | Non_terminal_pt of production * token list * parse_tree_list
    and parse_tree_list = Gram.parse_tree_list =
    | Nil_ptl
    | Cons_ptl of symbol list * token list * parse_tree_list * symbol
       * token list * parse_tree

    val parse_tree_rect :
      (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1)
      -> symbol -> token list -> parse_tree -> 'a1

    val parse_tree_rec :
      (token -> 'a1) -> (production -> token list -> parse_tree_list -> 'a1)
      -> symbol -> token list -> parse_tree -> 'a1

    val parse_tree_list_rect :
      'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol
      -> token list -> parse_tree -> 'a1) -> symbol list -> token list ->
      parse_tree_list -> 'a1

    val parse_tree_list_rec :
      'a1 -> (symbol list -> token list -> parse_tree_list -> 'a1 -> symbol
      -> token list -> parse_tree -> 'a1) -> symbol list -> token list ->
      parse_tree_list -> 'a1

    val pt_sem : symbol -> token list -> parse_tree -> symbol_semantic_type

    val ptl_sem :
      symbol list -> token list -> parse_tree_list -> 'a1 arrows_right -> 'a1

    val pt_size : symbol -> token list -> parse_tree -> Big_int_Z.big_int

    val ptl_size :
      symbol list -> token list -> parse_tree_list -> Big_int_Z.big_int
   end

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

  val last_symb_of_non_init_state : noninitstate -> Coq__3.symbol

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

  val start_nt : initstate -> Coq__3.nonterminal

  val action_table : state -> action

  val goto_table : state -> Coq__3.nonterminal -> noninitstate option
 end

module MenhirLibParser :
 sig
  module Inter :
   sig
    type coq_Decidable = bool

    val comparable_decidable_eq :
      'a1 comparable -> 'a1 -> 'a1 -> coq_Decidable

    val cast : 'a1 -> 'a1 -> (unit -> coq_Decidable) -> 'a2 -> 'a2

    type buffer = __buffer Lazy.t
    and __buffer =
    | Buf_cons of Aut.Gram.token * buffer

    val buf_head : buffer -> Aut.Gram.token

    val buf_tail : buffer -> buffer

    val app_buf : Aut.Gram.token list -> buffer -> buffer

    type noninitstate_type = Aut.Gram.symbol_semantic_type

    type stack = (Aut.noninitstate, noninitstate_type) sigT list

    val state_of_stack : Aut.initstate -> stack -> Aut.state

    val pop : Aut.Gram.symbol list -> stack -> 'a1 arrows_right -> stack * 'a1

    type step_result =
    | Fail_sr_full of Aut.state * Aut.Gram.token
    | Accept_sr of Aut.Gram.symbol_semantic_type * buffer
    | Progress_sr of stack * buffer

    val reduce_step :
      Aut.initstate -> stack -> Aut.Gram.production -> buffer -> step_result

    val step : Aut.initstate -> stack -> buffer -> step_result

    val parse_fix :
      Aut.initstate -> stack -> buffer -> Big_int_Z.big_int -> step_result

    type 'a parse_result =
    | Fail_pr_full of Aut.state * Aut.Gram.token
    | Timeout_pr
    | Parsed_pr of 'a * buffer

    val parse :
      Aut.initstate -> buffer -> Big_int_Z.big_int ->
      Aut.Gram.symbol_semantic_type parse_result
   end

  val parse :
    Aut.initstate -> Big_int_Z.big_int -> Inter.buffer ->
    Aut.Gram.symbol_semantic_type Inter.parse_result
 end

val document :
  Big_int_Z.big_int -> MenhirLibParser.Inter.buffer -> asm_statement list
  MenhirLibParser.Inter.parse_result

val assembly_token : assembly_lexeme -> token

val assembly_source_tokens : assembly_lexeme list -> token list

val assembly_end_buffer : MenhirLibParser.Inter.buffer

val assembly_buffer_at_end : MenhirLibParser.Inter.buffer -> bool

val assembly_parse_lexemes :
  Big_int_Z.big_int -> assembly_lexeme list -> asm_statement list
  numeric_input_result

val assembly_default_parser_fuel : char list -> Big_int_Z.big_int

val assembly_parse_source_with_fuel :
  Big_int_Z.big_int -> char list -> asm_statement list numeric_input_result

val assembly_parse_source :
  char list -> asm_statement list numeric_input_result

type loop_instruction =
| LoopAdd of register_name * register_name * Big_int_Z.big_int
| LoopSub of register_name * register_name * Big_int_Z.big_int
| LoopCompareZero of register_name
| LoopBranchNE of Big_int_Z.big_int
| LoopCompareImmediate of register_name * Big_int_Z.big_int
| LoopBranchEQ of Big_int_Z.big_int

val loop_compare_instruction :
  register_name -> Big_int_Z.big_int -> loop_instruction

type loop_state = { loop_pc : Big_int_Z.big_int;
                    loop_registers : Big_int_Z.big_int register_file;
                    loop_zero : bool }

val loop_regular : register_name -> bool

val loop_source_symbols :
  Big_int_Z.big_int -> asm_statement list -> (char list * Big_int_Z.big_int)
  list option

val loop_source_arithmetic :
  (register_name -> register_name -> Big_int_Z.big_int -> loop_instruction)
  -> asm_operand list -> loop_instruction option

val loop_source_compare : asm_operand list -> loop_instruction option

val loop_source_branch :
  (Big_int_Z.big_int -> loop_instruction) -> (char list * Big_int_Z.big_int)
  list -> asm_operand list -> loop_instruction option

val loop_source_instruction :
  (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
  loop_instruction option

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

val order_condition_test : order_condition -> bool -> bool -> bool -> bool

type order_instruction =
| OrderBase of loop_instruction
| OrderBranch of order_condition * Big_int_Z.big_int

type order_state = { order_core : loop_state; order_signed_less : bool;
                     order_unsigned_less : bool }

type order_program = Big_int_Z.big_int -> order_instruction option

val order_pc : order_state -> Big_int_Z.big_int

val order_comparison :
  loop_instruction -> (register_name * Big_int_Z.big_int) option

module PositiveMap :
 sig
  type 'a tree =
  | Leaf
  | Node of 'a tree * 'a option * 'a tree

  type 'a t = 'a tree

  val empty : 'a1 t
 end

val integer_key : Big_int_Z.big_int -> Big_int_Z.big_int

val positive_lookup_work :
  Big_int_Z.big_int -> 'a1 PositiveMap.t -> 'a1 option * Big_int_Z.big_int

val integer_lookup_work :
  'a1 PositiveMap.t -> Big_int_Z.big_int -> 'a1 option * Big_int_Z.big_int

val integer_lookup : 'a1 PositiveMap.t -> Big_int_Z.big_int -> 'a1 option

val positive_add_work :
  Big_int_Z.big_int -> 'a1 -> 'a1 PositiveMap.t -> 'a1
  PositiveMap.t * Big_int_Z.big_int

val integer_table_with_work :
  (Big_int_Z.big_int * 'a1) list -> 'a1 PositiveMap.t * Big_int_Z.big_int

val integer_table : (Big_int_Z.big_int * 'a1) list -> 'a1 PositiveMap.t

val order_code_image :
  (Big_int_Z.big_int * order_instruction) list -> order_program

val order_condition_name : order_condition -> char list

val order_source_condition : char list -> order_condition option

val order_source_instruction :
  (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
  order_instruction option

val order_source_code :
  (char list * Big_int_Z.big_int) list -> Big_int_Z.big_int -> asm_statement
  list -> (Big_int_Z.big_int * order_instruction) list option

type word_cell =
| UninitializedWord
| InitializedWord of signed_interval

val full_word_cell : word_cell

val cell_join : word_cell -> word_cell -> word_cell

type abstract_word_memory = Big_int_Z.big_int -> word_cell

val checked_word_index :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  Big_int_Z.big_int option

val cell_interval : word_cell -> signed_interval

val cell_numeric_includedb : word_cell -> word_cell -> bool

val load_word_candidates :
  abstract_word_memory -> Big_int_Z.big_int list -> word_cell option

type finite_word_memory = word_cell list

val finite_memory_meaning : finite_word_memory -> abstract_word_memory

val finite_memory_includedb : finite_word_memory -> finite_word_memory -> bool

val finite_memory_write :
  finite_word_memory -> Big_int_Z.big_int -> word_cell -> finite_word_memory
  option

val finite_memory_weak_write :
  finite_word_memory -> Big_int_Z.big_int -> word_cell -> finite_word_memory
  option

val finite_memory_weak_writes :
  finite_word_memory -> Big_int_Z.big_int list -> word_cell ->
  finite_word_memory option

val finite_memory_store :
  finite_word_memory -> Big_int_Z.big_int list -> word_cell ->
  finite_word_memory option

val finite_memory_load :
  word_cell list -> Big_int_Z.big_int list -> word_cell option

val word_effective_address :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val memory_interval_values : signed_interval -> Big_int_Z.big_int list

val memory_check_indices :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  Big_int_Z.big_int list -> Big_int_Z.big_int list option

val word_memory_addresses :
  finite_word_memory -> Big_int_Z.big_int -> signed_interval ->
  Big_int_Z.big_int -> Big_int_Z.big_int list option

type value_state = { value_pc : Big_int_Z.big_int;
                     value_registers : signed_interval register_file;
                     value_zero : bool }

val value_top : signed_interval

val value_shift : signed_interval -> Big_int_Z.big_int -> signed_interval

val value_clip :
  signed_interval -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  signed_interval option

val value_compare_case :
  value_state -> register_name -> bool -> Big_int_Z.big_int ->
  Big_int_Z.big_int -> value_state list

val value_successors :
  (Big_int_Z.big_int -> loop_instruction option) -> value_state ->
  value_state list option

val backward_register :
  value_state -> register_name -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  value_state option

val backward_sign_partition : value_state -> register_name -> value_state list

type backward_condition =
| BackwardLT
| BackwardEQ
| BackwardGT

val backward_condition_segment :
  value_state -> register_name -> backward_condition -> Big_int_Z.big_int ->
  value_state option

val backward_comparison_case :
  value_state -> register_name -> backward_condition -> Big_int_Z.big_int ->
  bool -> value_state list

val backward_compare_immediate :
  value_state -> register_name -> Big_int_Z.big_int -> value_state list option

val backward_instruction_successors :
  loop_instruction -> value_state -> value_state list option

val order_flag_choices : bool option -> bool list

val order_classify :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int -> bool option

val order_unsigned_bounds :
  signed_interval -> Big_int_Z.big_int * Big_int_Z.big_int

type order_value = { order_value_core : value_state;
                     order_value_signed : bool option;
                     order_value_unsigned : bool option }

val order_value_after :
  loop_instruction -> order_value -> value_state -> order_value

val order_relocate : value_state -> Big_int_Z.big_int -> value_state

val order_branch_value :
  order_value -> order_condition -> Big_int_Z.big_int -> bool -> bool ->
  order_value

val order_compare_segments :
  loop_instruction -> value_state -> value_state list

val order_base_outputs :
  loop_instruction -> order_value -> value_state list -> order_value list

val order_successors :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  order_value list option

type word_memory_effect =
| WordLoad of register_name
| WordStore of register_name

type word_memory_instruction = { word_memory_base : register_name;
                                 word_memory_offset : Big_int_Z.big_int;
                                 word_memory_effect_of : word_memory_effect }

val word_memory_operand : word_memory_instruction -> register_name

val word_memory_instruction_admitted : word_memory_instruction -> bool

val memory_value_advance : order_value -> order_value

val memory_value_load :
  order_value -> register_name -> signed_interval -> order_value

val word_memory_value_next :
  Big_int_Z.big_int -> word_memory_instruction -> order_value ->
  finite_word_memory -> (order_value * finite_word_memory) option

val value_same : value_state -> value_state -> bool

val value_included : value_state -> value_state -> bool

val order_flag_included : bool option -> bool option -> bool

val order_included : order_value -> order_value -> bool

val order_covered : order_value list -> order_value -> bool

val order_check_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value list -> order_value -> bool

val order_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value -> order_value list -> bool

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

val memory_cfg_included :
  memory_cfg_annotation -> memory_cfg_annotation -> bool

val memory_cfg_admitted : memory_cfg_problem -> memory_cfg_annotation -> bool

val memory_cfg_outputs :
  memory_cfg_problem -> memory_cfg_annotation -> memory_cfg_annotation list
  option

val memory_cfg_ops :
  memory_cfg_problem -> (unit, memory_cfg_annotation) invariant_interface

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

val collecting_slot_list : collecting_slots -> collecting_slot list

val collecting_slot_shape : collecting_slot -> machine_round_slot

val collecting_slots_shape : collecting_slots -> machine_round_slots

val collecting_reuse_index : collecting_slots -> Big_int_Z.big_int option

val collecting_decode_index : collecting_slots -> Big_int_Z.big_int option

val collecting_reservations :
  machine_round_model -> collecting_core -> Big_int_Z.big_int list

val collecting_dependencies_clear :
  machine_round_model -> collecting_core -> machine_numeric_instruction ->
  bool

val collecting_capture :
  collecting_core -> instruction_occurrence -> signed_interval register_file

val collecting_task_phase_set :
  collecting_task -> machine_round_phase -> collecting_task

val collecting_task_decoded :
  collecting_core -> collecting_task -> collecting_task

val collecting_task_executed :
  collecting_task -> signed_interval machine_results -> collecting_task

type collecting_retirement = { collecting_retired_registers : signed_interval
                                                              register_file;
                               collecting_retired_event : machine_round_observation }

type collecting_slot_output = { collecting_output_slot : collecting_slot;
                                collecting_output_retirement : collecting_retirement
                                                               option }

val collecting_advance_slot :
  machine_round_model -> collecting_core -> Big_int_Z.big_int option ->
  Big_int_Z.big_int -> collecting_slot -> collecting_slot_output
  machine_round_result

val collecting_cache_outcomes : ('a1, 'a2) age_cache -> 'a1 -> bool list

type collecting_finite_cache = (Big_int_Z.big_int * Big_int_Z.big_int) list

val collecting_finite_cache_lookup :
  collecting_finite_cache -> Big_int_Z.big_int -> Big_int_Z.big_int option

val collecting_finite_cache_gamma :
  collecting_finite_cache -> (Big_int_Z.big_int, Big_int_Z.big_int) age_cache

val collecting_finite_cache_nodupb : Big_int_Z.big_int list -> bool

val collecting_finite_cache_admitb :
  Big_int_Z.big_int -> collecting_finite_cache -> bool

val collecting_finite_cache_leb :
  collecting_finite_cache -> collecting_finite_cache -> bool

val collecting_finite_default : signed_interval

type collecting_finite_registers = signed_interval list

val collecting_finite_registers_meaning :
  collecting_finite_registers -> signed_interval register_file

val collecting_interval_leb : signed_interval -> signed_interval -> bool

val collecting_list_leb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool

val collecting_finite_registers_leb :
  signed_interval list -> signed_interval list -> bool

val collecting_finite_results_leb :
  (register_name * signed_interval) list -> (register_name * signed_interval)
  list -> bool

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

val collecting_finite_task_meaning : collecting_finite_task -> collecting_task

val collecting_finite_slot_meaning : collecting_finite_slot -> collecting_slot

val collecting_finite_slots_meaning :
  collecting_finite_slots -> collecting_slots

val collecting_finite_core_meaning : collecting_finite_core -> collecting_core

val collecting_occurrence_eq_dec :
  instruction_occurrence -> instruction_occurrence -> bool

val collecting_phase_eq_dec :
  machine_round_phase -> machine_round_phase -> bool

val collecting_reuse_eq_dec :
  machine_round_reuse -> machine_round_reuse -> bool

val collecting_finite_task_leb :
  collecting_finite_task -> collecting_finite_task -> bool

val collecting_finite_slot_leb :
  collecting_finite_slot -> collecting_finite_slot -> bool

val collecting_finite_slots_leb :
  collecting_finite_slots -> collecting_finite_slots -> bool

val collecting_finite_core_leb :
  collecting_finite_core -> collecting_finite_core -> bool

val collecting_finite_registers_admitb : signed_interval list -> bool

val collecting_finite_task_admitb :
  Big_int_Z.big_int -> collecting_finite_task -> bool

val collecting_finite_slot_admitb :
  Big_int_Z.big_int -> collecting_finite_slot -> bool

val collecting_finite_slots_admitb :
  Big_int_Z.big_int -> collecting_finite_slots -> bool

val collecting_finite_core_admitb :
  Big_int_Z.big_int -> collecting_finite_core -> bool

val collecting_rename_task :
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_task ->
  collecting_task

val collecting_rename_slot :
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_slot ->
  collecting_slot

val collecting_rename_slots :
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_slots ->
  collecting_slots

val collecting_rename_core :
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> collecting_core ->
  collecting_core

val collecting_reify_registers :
  signed_interval register_file -> collecting_finite_registers

val collecting_reify_cache :
  Big_int_Z.big_int list -> machine_round_cache -> collecting_finite_cache

val collecting_reify_task :
  Big_int_Z.big_int list -> collecting_task -> collecting_finite_task

val collecting_reify_slot :
  Big_int_Z.big_int list -> collecting_slot -> collecting_finite_slot

val collecting_reify_slots :
  Big_int_Z.big_int list -> collecting_slots -> collecting_finite_slots

val collecting_reify :
  Big_int_Z.big_int list -> collecting_core -> collecting_finite_core

val collecting_slot_names : collecting_slot -> Big_int_Z.big_int list

val collecting_naming_support : collecting_core -> Big_int_Z.big_int list

val collecting_normalize_names : collecting_core -> collecting_core

type collecting_issue = { collecting_issue_slot : collecting_slot;
                          collecting_issue_occurrence : instruction_occurrence
                                                        option;
                          collecting_issue_hit : bool;
                          collecting_issue_cache : machine_round_cache;
                          collecting_issue_next_pc : Big_int_Z.big_int }

val collecting_idle_issue : collecting_core -> collecting_issue

type collecting_prepared = { collecting_prepared_after : collecting_core;
                             collecting_prepared_miss : bool;
                             collecting_prepared_events : machine_round_observation
                                                          list }

val collecting_publish_preparation :
  collecting_core -> Big_int_Z.big_int option -> collecting_issue ->
  collecting_slot_output -> collecting_slot_output -> collecting_slot_output
  -> collecting_retirement option -> collecting_prepared

type local_round_label =
| LocalNoAccess
| LocalCacheHit
| LocalCacheMiss

val local_round_charge : q -> local_round_label -> q

val collecting_observes_fetch : machine_round_observation list -> bool

val collecting_timing_label :
  bool -> machine_round_observation list -> local_round_label

val collecting_prepared_label : collecting_prepared -> local_round_label

val branch_value_pc : order_value -> Big_int_Z.big_int

val branch_supported : order_program -> Big_int_Z.big_int -> bool

val order_writes_flags : order_instruction -> bool

val branch_flag_clear_one :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  instruction_occurrence -> bool

val branch_flags_clear :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  instruction_occurrence list -> bool

val branch_pending_occurrences :
  machine_round_slots -> instruction_occurrence list

val branch_machine_flags_clear :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  machine_round_slots -> bool

val comparison_retirement_oldest :
  machine_round_task -> machine_round_slots -> bool

val comparison_round_numeric :
  order_instruction -> machine_numeric_instruction option

val comparison_round_model :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  machine_round_model

val comparison_round_keys : order_instruction -> Big_int_Z.big_int list option

val comparison_round_reservations :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_slot ->
  Big_int_Z.big_int list option

val comparison_round_fetch_supported : order_instruction -> bool

val collecting_comparison_clear :
  (Big_int_Z.big_int -> order_instruction option) -> collecting_core ->
  Big_int_Z.big_int list -> bool

val collecting_comparison_stage :
  (Big_int_Z.big_int -> order_instruction option) -> collecting_core ->
  Big_int_Z.big_int option -> Big_int_Z.big_int -> collecting_task ->
  Big_int_Z.big_int list -> collecting_slot_output machine_round_result

val branch_value_capture :
  instruction_occurrence -> order_value -> order_value

val branch_value_targets :
  (Big_int_Z.big_int -> order_instruction option) -> instruction_occurrence
  -> order_value -> order_value list option

val cfg_is_branch : order_program -> machine_round_task -> bool

val cfg_mem : machine_round_slot -> bool

val cfg_selected_control :
  order_program -> order_state -> machine_round_core -> Big_int_Z.big_int
  option

val acfg_shape : collecting_core -> machine_round_core

val acfg_location : order_value -> order_state

val acfg_issue :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  collecting_core -> collecting_issue list machine_round_result

val acfg_pc_supported : Big_int_Z.big_int -> bool

val acfg_branch_stage :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  collecting_core -> Big_int_Z.big_int option -> Big_int_Z.big_int ->
  collecting_task -> collecting_slot_output list machine_round_result

val acfg_single : 'a1 machine_round_result -> 'a1 list machine_round_result

val acfg_other_slot :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  order_value -> collecting_core -> Big_int_Z.big_int -> collecting_slot ->
  collecting_slot_output list machine_round_result

val acfg_slot :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  order_value -> collecting_core -> Big_int_Z.big_int option ->
  collecting_retirement option -> Big_int_Z.big_int -> collecting_slot ->
  collecting_slot_output list machine_round_result

val acfg_flush :
  Big_int_Z.big_int option -> collecting_slots -> collecting_slots

val acfg_control_finish :
  Big_int_Z.big_int option -> Big_int_Z.big_int option -> order_value ->
  collecting_prepared -> collecting_prepared

val acfg_assemble :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  order_value -> collecting_core -> order_value -> Big_int_Z.big_int option
  -> collecting_retirement option -> Big_int_Z.big_int option ->
  (order_value * collecting_prepared) list machine_round_result

val acfg_retirement_base :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  collecting_core -> collecting_task -> signed_interval register_file

val acfg_commit_registers :
  (Big_int_Z.big_int -> signed_interval) -> order_value -> signed_interval
  register_file

val acfg_retirements :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  collecting_core -> Big_int_Z.big_int ->
  (order_value * collecting_retirement) list machine_round_result

val acfg_concat :
  ('a1 -> 'a2 list machine_round_result) -> 'a1 list -> 'a2 list
  machine_round_result

val acfg_prepare :
  (Big_int_Z.big_int -> order_instruction option) -> machine_round_model ->
  order_value -> collecting_core -> (order_value * collecting_prepared) list
  machine_round_result

type cfg_annotation = order_value * collecting_finite_core

type cfg_local_problem = { cfg_local_program : order_program;
                           cfg_local_model : machine_round_model;
                           cfg_local_addresses : Big_int_Z.big_int list;
                           cfg_local_exit : Big_int_Z.big_int;
                           cfg_local_entry : cfg_annotation }

val cfg_annotation_included : cfg_annotation -> cfg_annotation -> bool

val cfg_local_exit_missing : cfg_local_problem -> bool

val cfg_local_terminal : cfg_local_problem -> cfg_annotation -> bool

val cfg_local_successors :
  cfg_local_problem -> cfg_annotation ->
  (order_value * collecting_finite_core) option list option

val cfg_local_interface :
  cfg_local_problem -> (unit, cfg_annotation) invariant_interface

val cfg_input_value :
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> order_value

val cfg_input_annotation :
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> cfg_annotation

val cfg_input_problem :
  (Big_int_Z.big_int * order_instruction) list -> machine_round_model ->
  Big_int_Z.big_int -> collecting_finite_registers -> Big_int_Z.big_int ->
  bool -> bool option -> bool option -> cfg_local_problem

val cfg_input_count_initial_ok :
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> order_value -> bool

val cfg_code_supported : (Big_int_Z.big_int * order_instruction) list -> bool

val memory_read_names : word_memory_instruction -> register_name list

val memory_write_names : word_memory_instruction -> register_name list

val memory_reservation_names : word_memory_instruction -> register_name list

val memory_pipeline_order_image :
  memory_cfg_problem -> Big_int_Z.big_int -> order_instruction option

val memory_pipeline_keys :
  memory_cfg_instruction -> Big_int_Z.big_int list option

val memory_pipeline_supported : memory_cfg_instruction -> bool

val memory_pipeline_reservations :
  memory_cfg_problem -> machine_round_slot -> Big_int_Z.big_int list option

val memory_pipeline_clear :
  memory_cfg_problem -> machine_round_core -> Big_int_Z.big_int list -> bool

val memory_pipeline_flags_clear :
  memory_cfg_problem -> Big_int_Z.big_int -> machine_round_core -> bool

val amemory_issue :
  memory_cfg_problem -> machine_round_model -> collecting_core ->
  collecting_issue list machine_round_result

val amemory_branch :
  memory_cfg_problem -> order_value -> collecting_core -> Big_int_Z.big_int
  option -> Big_int_Z.big_int -> collecting_task -> collecting_slot_output
  list machine_round_result

val amemory_other_slot :
  memory_cfg_problem -> machine_round_model -> order_value -> collecting_core
  -> Big_int_Z.big_int -> collecting_slot -> collecting_slot_output list
  machine_round_result

val amemory_slot :
  memory_cfg_problem -> machine_round_model -> order_value -> collecting_core
  -> Big_int_Z.big_int option -> collecting_retirement option ->
  Big_int_Z.big_int -> collecting_slot -> collecting_slot_output list
  machine_round_result

val amemory_assemble :
  memory_cfg_problem -> machine_round_model -> memory_cfg_annotation ->
  collecting_core -> memory_cfg_annotation -> Big_int_Z.big_int option ->
  collecting_retirement option -> Big_int_Z.big_int option ->
  (memory_cfg_annotation * collecting_prepared) list machine_round_result

val amemory_retirements :
  memory_cfg_problem -> memory_cfg_annotation -> collecting_core ->
  Big_int_Z.big_int ->
  ((order_value * finite_word_memory) * collecting_retirement) list
  machine_round_result

val amemory_prepare :
  memory_cfg_problem -> machine_round_model -> memory_cfg_annotation ->
  collecting_core -> (memory_cfg_annotation * collecting_prepared) list
  machine_round_result

type memory_annotation = memory_cfg_annotation * collecting_finite_core

type memory_local_problem = { memory_local_program : memory_cfg_problem;
                              memory_local_model : machine_round_model;
                              memory_local_addresses : Big_int_Z.big_int list;
                              memory_local_exit : Big_int_Z.big_int;
                              memory_local_entry : memory_annotation }

val memory_annotation_included :
  memory_annotation -> memory_annotation -> bool

val memory_local_exit_missing : memory_local_problem -> bool

val memory_local_terminal : memory_local_problem -> memory_annotation -> bool

val memory_local_successors :
  memory_local_problem -> memory_annotation ->
  (memory_cfg_annotation * collecting_finite_core) option list option

val memory_local_interface :
  memory_local_problem -> (unit, memory_annotation) invariant_interface

val flow_conversion_units : flow_conversion_work -> Big_int_Z.big_int

val flow_vertex_indices :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int
  list * Big_int_Z.big_int

val flow_shape_known :
  Big_int_Z.big_int -> Big_int_Z.big_int -> flow_array_witness ->
  flow_array_scan_result -> bool

type flow_scan_work = { scan_edge_length_nodes : Big_int_Z.big_int;
                        scan_allocation_calls : Big_int_Z.big_int;
                        scan_initialization_slots : Big_int_Z.big_int;
                        scan_vertex_list_nodes : Big_int_Z.big_int;
                        scan_edge_steps : Big_int_Z.big_int;
                        scan_vertex_steps : Big_int_Z.big_int }

val flow_scan_units : flow_scan_work -> Big_int_Z.big_int

val flow_scan_zero : flow_scan_work

val flow_scan_checked :
  flow_graph -> flow_array_witness -> (bool * bool) * flow_scan_work

type flow_checked_result =
| FlowCheckedValid
| FlowCheckedInvalid
| FlowCheckedAllocation

type flow_check_work = { check_pre_shape_nodes : Big_int_Z.big_int;
                         check_conversion : flow_conversion_work;
                         check_scan : flow_scan_work }

val flow_conversion_zero : flow_conversion_work

val flow_check_units : flow_check_work -> Big_int_Z.big_int

val flow_complete_check_work :
  flow_graph -> flow_witness -> flow_checked_result * flow_check_work

val potential_charge :
  Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int

val potential_offset :
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  Big_int_Z.big_int

val indexed_offset :
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  Big_int_Z.big_int

val indexed_site : Big_int_Z.big_int list -> Big_int_Z.big_int -> bool

val indexed_charge :
  (Big_int_Z.big_int -> bool) -> Big_int_Z.big_int -> Big_int_Z.big_int

type affine_terms = (register_name * Big_int_Z.big_int) list

val affine_valid : affine_terms -> bool

val affine_insert :
  register_name -> Big_int_Z.big_int -> affine_terms -> affine_terms

val affine_normalize :
  (register_name * Big_int_Z.big_int) list ->
  (register_name * Big_int_Z.big_int) list

val affine_scale_lower :
  Big_int_Z.big_int -> signed_interval -> Big_int_Z.big_int

val affine_scale_upper :
  Big_int_Z.big_int -> signed_interval -> Big_int_Z.big_int

val affine_lower :
  (register_name * Big_int_Z.big_int) list -> signed_interval register_file
  -> Big_int_Z.big_int

val affine_upper :
  (register_name * Big_int_Z.big_int) list -> signed_interval register_file
  -> Big_int_Z.big_int

val affine_coefficient :
  (register_name * Big_int_Z.big_int) list -> register_name ->
  Big_int_Z.big_int

val affine_difference :
  (register_name * Big_int_Z.big_int) list -> register_name -> register_name
  -> (register_name * Big_int_Z.big_int) list

val affine_nonwrap : value_state -> register_name -> Big_int_Z.big_int -> bool

val affine_update_bound :
  (register_name * Big_int_Z.big_int) list -> value_state -> register_name ->
  register_name -> Big_int_Z.big_int -> Big_int_Z.big_int

val affine_effect :
  (register_name * Big_int_Z.big_int) list -> value_state -> loop_instruction
  -> (Big_int_Z.big_int * Big_int_Z.big_int) option

type affine_witness = { affine_witness_terms : affine_terms;
                        affine_witness_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                 list;
                        affine_witness_upper : Big_int_Z.big_int }

val order_effects :
  (register_name * Big_int_Z.big_int) list -> order_value ->
  order_instruction -> (Big_int_Z.big_int * Big_int_Z.big_int) list option

val order_potential_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
  -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value -> bool

val order_potential_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value -> order_value list -> Big_int_Z.big_int list -> affine_terms
  -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool

val order_witness_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value -> order_value list -> Big_int_Z.big_int list -> affine_witness
  -> bool

val memory_access_delta :
  (register_name * Big_int_Z.big_int) list -> word_memory_instruction ->
  memory_cfg_annotation -> memory_cfg_annotation -> Big_int_Z.big_int

val memory_affine_effects :
  memory_cfg_problem -> (register_name * Big_int_Z.big_int) list ->
  (order_value * finite_word_memory) ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list option

val memory_potential_row :
  memory_cfg_problem -> Big_int_Z.big_int list ->
  (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list ->
  (order_value * finite_word_memory) -> bool

val memory_potential_check :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> affine_terms ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool

val memory_progress_row :
  memory_cfg_problem -> Big_int_Z.big_int list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (order_value * finite_word_memory) -> bool

val memory_progress_check :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
  Big_int_Z.big_int -> bool

val order_progress_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
  -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  order_value -> bool

val order_progress_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value list -> Big_int_Z.big_int list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool

val cfg_timing_annotation :
  cfg_local_problem -> (order_value * collecting_prepared) -> cfg_annotation

val cfg_local_timing_successors :
  cfg_local_problem -> cfg_annotation -> (cfg_annotation * local_round_label)
  list option

val cfg_total_round_capacity :
  Big_int_Z.big_int -> Big_int_Z.big_int -> Big_int_Z.big_int

val cfg_capacity_scan :
  Big_int_Z.big_int -> flow_edge list -> bool * Big_int_Z.big_int

val cfg_flow_capacities_work :
  flow_graph -> Big_int_Z.big_int -> Big_int_Z.big_int ->
  bool * Big_int_Z.big_int

val cfg_flow_capacities_ok :
  flow_graph -> Big_int_Z.big_int -> Big_int_Z.big_int -> bool

val memory_timing_annotation :
  memory_local_problem -> (memory_cfg_annotation * collecting_prepared) ->
  memory_annotation

val memory_local_timing_successors :
  memory_local_problem -> memory_annotation ->
  (memory_annotation * local_round_label) list option

val memory_code_image :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int ->
  memory_cfg_instruction option

val memory_input_value :
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> finite_word_memory -> memory_cfg_annotation

val memory_input_annotation :
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> finite_word_memory -> memory_annotation

val memory_input_program :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int ->
  collecting_finite_registers -> Big_int_Z.big_int -> bool -> bool option ->
  bool option -> word_cell list -> Big_int_Z.big_int -> memory_cfg_problem

val memory_input_problem :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> machine_round_model ->
  Big_int_Z.big_int -> collecting_finite_registers -> Big_int_Z.big_int ->
  bool -> bool option -> bool option -> word_cell list -> Big_int_Z.big_int
  -> memory_local_problem

val memory_code_supported :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> bool

val memory_source_access :
  (register_name -> word_memory_effect) -> asm_operand list ->
  memory_cfg_instruction option

val memory_source_instruction :
  (char list * Big_int_Z.big_int) list -> char list -> asm_operand list ->
  memory_cfg_instruction option

val memory_source_code :
  (char list * Big_int_Z.big_int) list -> Big_int_Z.big_int -> asm_statement
  list -> (Big_int_Z.big_int * memory_cfg_instruction) list option

type local_machine_parameters = { local_machine_capacity : Big_int_Z.big_int;
                                  local_machine_delay : q }

val local_machine_parameters_admitted : local_machine_parameters -> bool

val local_machine_bridge_parameters :
  local_machine_parameters -> machine_round_model

val collecting_read_list : 'a1 parser0 -> 'a1 list parser0

val collecting_read_interval : signed_interval parser0

val collecting_nat_tokens : Big_int_Z.big_int -> Big_int_Z.big_int list

val collecting_z_tokens : Big_int_Z.big_int -> Big_int_Z.big_int list

val collecting_q_tokens : q -> Big_int_Z.big_int list

val collecting_option_nat_tokens :
  Big_int_Z.big_int option -> Big_int_Z.big_int list

val collecting_many_tokens :
  ('a1 -> Big_int_Z.big_int list) -> 'a1 list -> Big_int_Z.big_int list

val collecting_list_tokens :
  ('a1 -> Big_int_Z.big_int list) -> 'a1 list -> Big_int_Z.big_int list

val collecting_interval_tokens : signed_interval -> Big_int_Z.big_int list

val collecting_cache_entry_tokens :
  (Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int list

val collecting_result_tokens :
  (register_name * signed_interval) -> Big_int_Z.big_int list

val collecting_phase_tokens : machine_round_phase -> Big_int_Z.big_int list

val collecting_task_tokens : collecting_finite_task -> Big_int_Z.big_int list

val collecting_slot_tokens : collecting_finite_slot -> Big_int_Z.big_int list

val collecting_core_tokens : collecting_finite_core -> Big_int_Z.big_int list

val collecting_flow_edge_tokens : flow_edge -> Big_int_Z.big_int list

val collecting_flow_graph_tokens : flow_graph -> Big_int_Z.big_int list

val collecting_flow_witness_tokens : flow_witness -> Big_int_Z.big_int list

val finite_table_lookup : 'a1 option array -> Big_int_Z.big_int -> 'a1 option

val finite_table_value : 'a1 -> 'a1 option array -> Big_int_Z.big_int -> 'a1

val labelled_flow_edges : flow_graph -> flow_edge option array option

val order_indexed_ops :
  order_program -> Big_int_Z.big_int -> order_value -> (unit, order_value)
  invariant_interface

type cfg_finite_value = { cfg_value_pc : Big_int_Z.big_int;
                          cfg_value_registers : signed_interval list;
                          cfg_value_zero : bool;
                          cfg_value_signed : bool option;
                          cfg_value_unsigned : bool option }

val cfg_finite_value_meaning : cfg_finite_value -> order_value

val cfg_finite_value_admitted : cfg_finite_value -> bool

type cfg_finite_input = { cfg_input_code : (Big_int_Z.big_int * order_instruction)
                                           list;
                          cfg_input_parameters : local_machine_parameters;
                          cfg_input_exit : Big_int_Z.big_int;
                          cfg_input_region : cfg_finite_value }

val cfg_finite_model : cfg_finite_input -> machine_round_model

val cfg_finite_problem : cfg_finite_input -> cfg_local_problem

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

val cfg_read_bool : bool parser0

val cfg_bool_tokens : bool -> Big_int_Z.big_int list

val cfg_read_flag : bool option parser0

val cfg_flag_tokens : bool option -> Big_int_Z.big_int list

val cfg_zpair_tokens :
  (Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int list

val cfg_term_tokens :
  (register_name * Big_int_Z.big_int) -> Big_int_Z.big_int list

val cfg_read_value : cfg_finite_value parser0

val cfg_value_tokens : cfg_finite_value -> Big_int_Z.big_int list

val cfg_annotation_tokens :
  (cfg_finite_value * collecting_finite_core) -> Big_int_Z.big_int list

val cfg_certificate_body_tokens :
  cfg_finite_certificate -> Big_int_Z.big_int list

val cfg_condition_tokens : order_condition -> Big_int_Z.big_int list

val cfg_read_condition : order_condition parser0

val cfg_instruction_tokens : order_instruction -> Big_int_Z.big_int list

val cfg_read_instruction : order_instruction parser0

val cfg_decode_instruction :
  Big_int_Z.big_int list -> order_instruction numeric_input_result

val cfg_read_code_frame : (Big_int_Z.big_int * Big_int_Z.big_int list) parser0

type cfg_raw_program = { cfg_raw_exit : Big_int_Z.big_int;
                         cfg_raw_frames : (Big_int_Z.big_int * Big_int_Z.big_int
                                          list) list }

val cfg_read_program : cfg_raw_program parser0

val cfg_read_model : (local_machine_parameters * cfg_finite_value) parser0

val cfg_decode_program : char list -> cfg_raw_program numeric_input_result

val cfg_decode_model :
  char list -> (local_machine_parameters * cfg_finite_value)
  numeric_input_result

val cfg_decode_code :
  (Big_int_Z.big_int * Big_int_Z.big_int list) list ->
  (Big_int_Z.big_int * order_instruction) list numeric_input_result

val cfg_admit_input :
  cfg_raw_program -> (local_machine_parameters * cfg_finite_value) ->
  cfg_finite_input numeric_input_result

val cfg_decode_inputs :
  char list -> char list -> cfg_finite_input numeric_input_result

val cfg_code_frame_tokens :
  (Big_int_Z.big_int * Big_int_Z.big_int list) -> Big_int_Z.big_int list

val cfg_program_tokens :
  Big_int_Z.big_int -> (Big_int_Z.big_int * order_instruction) list ->
  Big_int_Z.big_int list

val cfg_model_tokens :
  local_machine_parameters -> cfg_finite_value -> Big_int_Z.big_int list

type memory_finite_value = cfg_finite_value * finite_word_memory

val memory_finite_value_meaning : memory_finite_value -> memory_cfg_annotation

val memory_finite_value_admitted : memory_finite_value -> bool

type memory_finite_input = { memory_input_code : (Big_int_Z.big_int * memory_cfg_instruction)
                                                 list;
                             memory_input_parameters : local_machine_parameters;
                             memory_input_exit : Big_int_Z.big_int;
                             memory_input_region : memory_finite_value;
                             memory_input_address_budget : Big_int_Z.big_int }

val memory_finite_model : memory_finite_input -> machine_round_model

val memory_finite_program : memory_finite_input -> memory_cfg_problem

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

val memory_read_cell : word_cell parser0

val memory_cell_tokens : word_cell -> Big_int_Z.big_int list

val memory_read_value : memory_finite_value parser0

val memory_value_tokens : memory_finite_value -> Big_int_Z.big_int list

val memory_annotation_tokens :
  (memory_finite_value * collecting_finite_core) -> Big_int_Z.big_int list

val memory_certificate_body_tokens :
  memory_finite_certificate -> Big_int_Z.big_int list

val memory_instruction_tokens :
  memory_cfg_instruction -> Big_int_Z.big_int list

val memory_read_instruction : memory_cfg_instruction parser0

val memory_decode_instruction :
  Big_int_Z.big_int list -> memory_cfg_instruction numeric_input_result

val memory_decode_code :
  (Big_int_Z.big_int * Big_int_Z.big_int list) list ->
  (Big_int_Z.big_int * memory_cfg_instruction) list numeric_input_result

val memory_read_model :
  ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int)
  parser0

val memory_decode_program : char list -> cfg_raw_program numeric_input_result

val memory_decode_model :
  char list ->
  ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int)
  numeric_input_result

val memory_admit_input :
  cfg_raw_program ->
  ((local_machine_parameters * memory_finite_value) * Big_int_Z.big_int) ->
  memory_finite_input numeric_input_result

val memory_decode_inputs :
  char list -> char list -> memory_finite_input numeric_input_result

val memory_program_tokens :
  Big_int_Z.big_int -> (Big_int_Z.big_int * memory_cfg_instruction) list ->
  Big_int_Z.big_int list

val memory_model_tokens :
  local_machine_parameters -> memory_finite_value -> Big_int_Z.big_int ->
  Big_int_Z.big_int list

val lr_label_delay : q -> q -> q -> q

val lr_parameters_validb : q -> q -> q -> bool

val count_list_check_work :
  ('a1 -> bool * Big_int_Z.big_int) -> 'a1 list -> bool * Big_int_Z.big_int

val admission_list_work :
  ('a1 -> bool) -> 'a1 list -> bool * Big_int_Z.big_int

val cfg_finite_shape_work :
  cfg_finite_input -> cfg_finite_certificate -> bool * Big_int_Z.big_int

val memory_finite_shape_work :
  memory_finite_input -> memory_finite_certificate -> bool * Big_int_Z.big_int

val table_construction_units : array_construction_work -> Big_int_Z.big_int

val finite_table_build_work :
  'a1 list -> 'a1 option array option * Big_int_Z.big_int

val invariant_array_of_lists_work :
  Big_int_Z.big_int -> 'a1 list -> Big_int_Z.big_int option list list -> 'a1
  immutable_invariant_arrays option * Big_int_Z.big_int

val translated_invariant_array_work :
  ('a1 -> 'a2) -> Big_int_Z.big_int -> 'a1 list -> Big_int_Z.big_int option
  list list -> 'a2 immutable_invariant_arrays option * Big_int_Z.big_int

val cfg_finite_arrays_work :
  cfg_finite_certificate -> (order_value * collecting_finite_core)
  immutable_invariant_arrays option * Big_int_Z.big_int

val memory_finite_arrays_work :
  memory_finite_certificate ->
  (memory_cfg_annotation * collecting_finite_core) immutable_invariant_arrays
  option * Big_int_Z.big_int

val memory_finite_value_arrays_work :
  memory_finite_certificate -> memory_cfg_annotation
  immutable_invariant_arrays option * Big_int_Z.big_int

val cfg_lr_shape_input : cfg_finite_input -> cfg_finite_input

val memory_lr_shape_input : memory_finite_input -> memory_finite_input

type cfg_lr_wire_model = { cfg_lr_capacity : Big_int_Z.big_int;
                           cfg_lr_theta : q; cfg_lr_rho : q;
                           cfg_lr_region : cfg_finite_value }

type memory_lr_wire_model = { memory_lr_capacity : Big_int_Z.big_int;
                              memory_lr_theta : q; memory_lr_rho : q;
                              memory_lr_region : memory_finite_value;
                              memory_lr_budget : Big_int_Z.big_int }

val cfg_lr_read_model : cfg_lr_wire_model parser0

val memory_lr_read_model : memory_lr_wire_model parser0

val cfg_lr_decode_model : char list -> cfg_lr_wire_model numeric_input_result

val memory_lr_decode_model :
  char list -> memory_lr_wire_model numeric_input_result

val cfg_lr_model_body : cfg_lr_wire_model -> Big_int_Z.big_int list

val memory_lr_model_body : memory_lr_wire_model -> Big_int_Z.big_int list

val cfg_lr_model_tokens : cfg_lr_wire_model -> Big_int_Z.big_int list

val memory_lr_model_tokens : memory_lr_wire_model -> Big_int_Z.big_int list

val cfg_lr_admit_input :
  cfg_raw_program -> cfg_lr_wire_model -> (cfg_finite_input * (q * q))
  numeric_input_result

val memory_lr_admit_input :
  cfg_raw_program -> memory_lr_wire_model -> (memory_finite_input * (q * q))
  numeric_input_result

val cfg_lr_decode_inputs :
  char list -> char list -> (cfg_finite_input * (q * q)) numeric_input_result

val memory_lr_decode_inputs :
  char list -> char list -> (memory_finite_input * (q * q))
  numeric_input_result

val memory_source_decode_code :
  char list -> (Big_int_Z.big_int * memory_cfg_instruction) list
  numeric_input_result

val memory_source_exit :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> Big_int_Z.big_int

val memory_source_raw :
  (Big_int_Z.big_int * memory_cfg_instruction) list -> cfg_raw_program

val memory_source_decode_inputs :
  char list -> char list -> memory_finite_input numeric_input_result

val memory_source_lr_decode_inputs :
  char list -> char list -> (memory_finite_input * (q * q))
  numeric_input_result

type 'a work_parser =
  Big_int_Z.big_int list -> ('a * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_many_work :
  Big_int_Z.big_int -> 'a1 work_parser -> Big_int_Z.big_int list -> ('a1
  list * Big_int_Z.big_int list) option * Big_int_Z.big_int

val read_z_work : Big_int_Z.big_int work_parser

val read_list_work :
  'a1 work_parser -> Big_int_Z.big_int list -> ('a1 list * Big_int_Z.big_int
  list) option * Big_int_Z.big_int

val pbind_work :
  'a1 work_parser -> ('a1 -> 'a2 work_parser) -> Big_int_Z.big_int list ->
  ('a2 * Big_int_Z.big_int list) option * Big_int_Z.big_int

val preturn_work : 'a1 -> 'a1 work_parser

val read_tag_work : (Big_int_Z.big_int -> 'a1 option) -> 'a1 work_parser

val cfg_bool_classify : Big_int_Z.big_int -> bool option

val cfg_flag_classify : Big_int_Z.big_int -> bool option option

val cfg_reference_classify :
  Big_int_Z.big_int -> Big_int_Z.big_int option option

val cfg_read_bool_work : bool work_parser

val cfg_read_flag_work : bool option work_parser

val cfg_read_reference_work : Big_int_Z.big_int option work_parser

val cfg_read_coverage_work :
  Big_int_Z.big_int list -> (Big_int_Z.big_int option list
  list * Big_int_Z.big_int list) option * Big_int_Z.big_int

val read_interval_work :
  Big_int_Z.big_int list -> (signed_interval * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_value_tail_work :
  Big_int_Z.big_int -> Big_int_Z.big_int list ->
  (cfg_finite_value * Big_int_Z.big_int list) option * Big_int_Z.big_int

val cfg_read_value_work :
  Big_int_Z.big_int list -> (cfg_finite_value * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val register_find_work :
  Big_int_Z.big_int -> register_name list -> register_name
  option * Big_int_Z.big_int

val read_register_work : register_name work_parser

val cfg_read_zpair_work :
  Big_int_Z.big_int list ->
  ((Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_read_term_work :
  Big_int_Z.big_int list ->
  ((register_name * Big_int_Z.big_int) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_nat_work : Big_int_Z.big_int work_parser

val read_q_work : q work_parser

val read_cache_entry_work :
  Big_int_Z.big_int list ->
  ((Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_result_work :
  Big_int_Z.big_int list ->
  ((register_name * signed_interval) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val phase_classify : Big_int_Z.big_int -> machine_round_phase option

val read_phase_work : machine_round_phase work_parser

val read_task_tail_work :
  Big_int_Z.big_int -> Big_int_Z.big_int list ->
  (collecting_finite_task * Big_int_Z.big_int list) option * Big_int_Z.big_int

val read_task_work :
  Big_int_Z.big_int list -> (collecting_finite_task * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_slot_work : collecting_finite_slot work_parser

val read_core_tail_work :
  collecting_finite_registers -> Big_int_Z.big_int list ->
  (collecting_finite_core * Big_int_Z.big_int list) option * Big_int_Z.big_int

val read_core_work :
  Big_int_Z.big_int list -> (collecting_finite_core * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_flow_witness_work :
  Big_int_Z.big_int list -> (flow_witness * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_flow_edge_work :
  Big_int_Z.big_int list -> (flow_edge * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val read_flow_graph_work :
  Big_int_Z.big_int list -> (flow_graph * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val wire_words_work :
  char list -> char list -> char list list * Big_int_Z.big_int

val wire_integers_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list
  list -> Big_int_Z.big_int list option * Big_int_Z.big_int

val wire_decode_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  Big_int_Z.big_int list option * Big_int_Z.big_int

val cfg_annotation_tail_work :
  cfg_finite_value -> Big_int_Z.big_int list ->
  ((cfg_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_read_annotation_work :
  Big_int_Z.big_int list ->
  ((cfg_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_read_certificate_work :
  Big_int_Z.big_int list -> (cfg_finite_certificate * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_read_cell_work : word_cell work_parser

val memory_read_value_tail_work :
  cfg_finite_value -> Big_int_Z.big_int list ->
  ((cfg_finite_value * word_cell list) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_read_value_work :
  Big_int_Z.big_int list -> ((cfg_finite_value * word_cell
  list) * Big_int_Z.big_int list) option * Big_int_Z.big_int

val memory_read_annotation_tail_work :
  memory_finite_value -> Big_int_Z.big_int list ->
  ((memory_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_read_annotation_work :
  Big_int_Z.big_int list ->
  ((memory_finite_value * collecting_finite_core) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_read_certificate_work :
  Big_int_Z.big_int list -> (memory_finite_certificate * Big_int_Z.big_int
  list) option * Big_int_Z.big_int

val document_tokens_work :
  Big_int_Z.big_int -> 'a1 work_parser -> Big_int_Z.big_int list -> 'a1
  numeric_input_result * Big_int_Z.big_int

val document_decode_work :
  Big_int_Z.big_int -> 'a1 work_parser -> (char list -> Big_int_Z.big_int
  option * Big_int_Z.big_int) -> char list -> 'a1
  numeric_input_result * Big_int_Z.big_int

val cfg_read_code_frame_work :
  Big_int_Z.big_int list -> ((Big_int_Z.big_int * Big_int_Z.big_int
  list) * Big_int_Z.big_int list) option * Big_int_Z.big_int

val cfg_read_program_work :
  Big_int_Z.big_int list -> (cfg_raw_program * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_read_model_work :
  Big_int_Z.big_int list ->
  ((local_machine_parameters * cfg_finite_value) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_read_model_work :
  Big_int_Z.big_int list ->
  (((local_machine_parameters * (cfg_finite_value * word_cell
  list)) * Big_int_Z.big_int) * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_lr_read_model_work :
  Big_int_Z.big_int list -> (cfg_lr_wire_model * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_lr_read_model_work :
  Big_int_Z.big_int list -> (memory_lr_wire_model * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_decode_program_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  cfg_raw_program numeric_input_result * Big_int_Z.big_int

val memory_decode_program_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  cfg_raw_program numeric_input_result * Big_int_Z.big_int

val cfg_decode_model_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  (local_machine_parameters * cfg_finite_value)
  numeric_input_result * Big_int_Z.big_int

val memory_decode_model_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  ((local_machine_parameters * (cfg_finite_value * word_cell
  list)) * Big_int_Z.big_int) numeric_input_result * Big_int_Z.big_int

val cfg_lr_decode_model_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  cfg_lr_wire_model numeric_input_result * Big_int_Z.big_int

val memory_lr_decode_model_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  memory_lr_wire_model numeric_input_result * Big_int_Z.big_int

val memory_decode_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> memory_finite_input numeric_input_result * Big_int_Z.big_int

val cfg_lr_decode_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> (cfg_finite_input * (q * q))
  numeric_input_result * Big_int_Z.big_int

val memory_lr_decode_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> (memory_finite_input * (q * q))
  numeric_input_result * Big_int_Z.big_int

val input_conversion_invocation :
  char list -> Big_int_Z.big_int option * Big_int_Z.big_int

val cfg_source_code :
  char list -> (Big_int_Z.big_int * order_instruction) list
  numeric_input_result

val cfg_source_exit :
  (Big_int_Z.big_int * order_instruction) list -> Big_int_Z.big_int

val cfg_source_raw :
  (Big_int_Z.big_int * order_instruction) list -> cfg_raw_program

val cfg_source_decode_inputs :
  char list -> char list -> cfg_finite_input numeric_input_result

val cfg_source_lr_decode_inputs :
  char list -> char list -> (cfg_finite_input * (q * q)) numeric_input_result

val cfg_source_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> cfg_finite_input numeric_input_result * Big_int_Z.big_int

val cfg_source_lr_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> (cfg_finite_input * (q * q))
  numeric_input_result * Big_int_Z.big_int

val memory_source_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> memory_finite_input numeric_input_result * Big_int_Z.big_int

val memory_source_lr_inputs_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> (memory_finite_input * (q * q))
  numeric_input_result * Big_int_Z.big_int

val wire_integer_list_equal_work :
  Big_int_Z.big_int list -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int

val wire_bind_tokens_work :
  Big_int_Z.big_int list -> Big_int_Z.big_int list -> Big_int_Z.big_int list
  -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int

type cfg_bound_packet = { cfg_packet_program : Big_int_Z.big_int list;
                          cfg_packet_model : Big_int_Z.big_int list;
                          cfg_packet_certificate : cfg_finite_certificate }

val cfg_packet_body_tokens : cfg_bound_packet -> Big_int_Z.big_int list

val cfg_packet_tokens : cfg_bound_packet -> Big_int_Z.big_int list

type memory_bound_packet = { memory_packet_program : Big_int_Z.big_int list;
                             memory_packet_model : Big_int_Z.big_int list;
                             memory_packet_certificate : memory_finite_certificate }

val memory_packet_body_tokens : memory_bound_packet -> Big_int_Z.big_int list

val memory_packet_tokens : memory_bound_packet -> Big_int_Z.big_int list

val bind_bytes_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  char list -> Big_int_Z.big_int list -> Big_int_Z.big_int list ->
  bool * Big_int_Z.big_int

val cfg_packet_bound_work :
  char list -> char list -> cfg_bound_packet -> bool * Big_int_Z.big_int

val memory_packet_bound_work :
  char list -> char list -> memory_bound_packet -> bool * Big_int_Z.big_int

val source_binding_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) ->
  Big_int_Z.big_int list -> char list -> Big_int_Z.big_int list ->
  Big_int_Z.big_int list -> bool * Big_int_Z.big_int

val cfg_source_binding_work :
  cfg_finite_input -> char list -> cfg_bound_packet ->
  bool * Big_int_Z.big_int

val memory_source_binding_work :
  memory_finite_input -> char list -> memory_bound_packet ->
  bool * Big_int_Z.big_int

val labelled_flow_edge_work :
  ('a1 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 ->
  Big_int_Z.big_int -> bool * Big_int_Z.big_int

val labelled_flow_outputs_work :
  ('a2 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> ('a1 * 'a2) list ->
  Big_int_Z.big_int option list -> Big_int_Z.big_int list ->
  bool * Big_int_Z.big_int

val timing_row_work :
  ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
  invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> Big_int_Z.big_int ->
  bool * Big_int_Z.big_int

val timing_rows_work :
  ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
  invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> Big_int_Z.big_int list ->
  bool * Big_int_Z.big_int

val timing_edge_detailed :
  ('a1 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> Big_int_Z.big_int -> 'a1 ->
  Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val timing_outputs_detailed :
  ('a2 -> q) -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> ('a1 * 'a2) list ->
  Big_int_Z.big_int option list -> Big_int_Z.big_int list ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val timing_row_detailed :
  ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
  invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> Big_int_Z.big_int ->
  (bool * Big_int_Z.big_int) * timing_operation_work

val timing_rows_detailed :
  ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
  invariant_evidence -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> Big_int_Z.big_int list ->
  (bool * Big_int_Z.big_int) * timing_operation_work

val order_potential_row_work :
  (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
  bool) -> (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> order_value -> bool * Big_int_Z.big_int

val order_potential_rows_work :
  (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
  bool) -> (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> order_value list -> bool * Big_int_Z.big_int

val order_progress_row_work :
  (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
  bool) -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> Big_int_Z.big_int ->
  order_value -> bool * Big_int_Z.big_int

val order_progress_work :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value list -> (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> bool * Big_int_Z.big_int

val order_potential_work :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  order_value list -> (Big_int_Z.big_int -> bool) ->
  (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int -> bool * Big_int_Z.big_int

val cfg_timing_rows_work :
  cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
  -> flow_edge option array -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) -> Big_int_Z.big_int
  list -> bool * Big_int_Z.big_int

val memory_timing_rows_work :
  memory_local_problem -> memory_annotation invariant_evidence -> q ->
  flow_graph -> flow_edge option array -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> (Big_int_Z.big_int -> Big_int_Z.big_int list option)
  -> Big_int_Z.big_int list -> bool * Big_int_Z.big_int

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

val cfg_component_bool : cfg_component_result -> bool

val cfg_invariant_result :
  cfg_component -> invariant_result -> cfg_component_result

val cfg_count_result_detailed :
  order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
  Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (cfg_component_result * Big_int_Z.big_int) * invariant_local_work

val cfg_count_result_work :
  order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
  Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  cfg_component_result * Big_int_Z.big_int

val cfg_count_result :
  order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
  Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  cfg_component_result

val cfg_timing_result_work :
  cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
  -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> cfg_component_result * Big_int_Z.big_int

val cfg_timing_result :
  cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
  -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> cfg_component_result

val cfg_lp_result_work :
  flow_graph -> flow_witness -> cfg_component_result * flow_check_work

val cfg_lp_result : flow_graph -> flow_witness -> cfg_component_result

val memory_potential_row_work :
  memory_cfg_problem -> (Big_int_Z.big_int -> bool) ->
  (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> (order_value * finite_word_memory) ->
  bool * Big_int_Z.big_int

val memory_progress_row_work :
  memory_cfg_problem -> (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> Big_int_Z.big_int ->
  (order_value * finite_word_memory) -> bool * Big_int_Z.big_int

val memory_count_index_work :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (memory_cfg_annotation -> bool * Big_int_Z.big_int) -> Big_int_Z.big_int ->
  bool * Big_int_Z.big_int

val memory_count_rows_work :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (memory_cfg_annotation -> bool * Big_int_Z.big_int) ->
  bool * Big_int_Z.big_int

val memory_potential_work :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> bool) -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> Big_int_Z.big_int ->
  bool * Big_int_Z.big_int

val memory_progress_work :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> bool) -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  Big_int_Z.big_int -> bool * Big_int_Z.big_int

val memory_count_result_detailed :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (cfg_component_result * Big_int_Z.big_int) * invariant_local_work

val memory_count_result_work :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  cfg_component_result * Big_int_Z.big_int

val memory_count_result :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  cfg_component_result

val memory_timing_result_work :
  memory_local_problem -> memory_annotation invariant_evidence -> q ->
  flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * Big_int_Z.big_int

val memory_timing_result :
  memory_local_problem -> memory_annotation invariant_evidence -> q ->
  flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) -> cfg_component_result

val memory_diagnostic_problem : memory_finite_input -> memory_local_problem

val memory_diagnostic_prepared_detailed :
  memory_finite_input -> memory_finite_certificate -> memory_annotation
  invariant_evidence -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) ->
  cfg_component_result * invariant_local_work

val memory_diagnostic_prepared :
  memory_finite_input -> memory_finite_certificate -> memory_annotation
  invariant_evidence -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> cfg_component_result

type memory_result =
| MemoryAccepted of q
| MemoryInvalidEvidence of cfg_component
| MemoryUnknown of cfg_component

val memory_diagnostic_finite :
  memory_finite_input -> memory_finite_certificate -> memory_result

val timing_result_detailed :
  ('a1 -> ('a1 * 'a2) list option) -> ('a1 -> bool) -> ('a2 -> q) -> 'a1
  invariant_evidence -> flow_graph -> (Big_int_Z.big_int ->
  Big_int_Z.big_int) -> (Big_int_Z.big_int -> Big_int_Z.big_int list option)
  ->
  ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work

val cfg_timing_detailed :
  cfg_local_problem -> cfg_annotation invariant_evidence -> q -> flow_graph
  -> (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) ->
  ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work

val memory_timing_detailed :
  memory_local_problem -> memory_annotation invariant_evidence -> q ->
  flow_graph -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  ((cfg_component_result * Big_int_Z.big_int) * Big_int_Z.big_int) * timing_operation_work

val indexed_offset_queries :
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) * Big_int_Z.big_int

val indexed_site_queries :
  Big_int_Z.big_int list -> (Big_int_Z.big_int ->
  bool * Big_int_Z.big_int) * Big_int_Z.big_int

val count_query_list :
  ('a1 -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int) -> 'a1 list ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val potential_query_effect :
  (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> bool * Big_int_Z.big_int) -> Big_int_Z.big_int ->
  Big_int_Z.big_int -> (Big_int_Z.big_int * Big_int_Z.big_int) ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val order_potential_row_queries :
  (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
  bool * Big_int_Z.big_int) -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) -> order_value
  -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val progress_query_output :
  (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
  Big_int_Z.big_int -> order_value ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val order_progress_row_queries :
  (Big_int_Z.big_int -> order_instruction option) -> (Big_int_Z.big_int ->
  bool * Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int -> order_value
  -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val order_potential_queries :
  (Big_int_Z.big_int -> order_instruction option) -> order_value ->
  order_value list -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
  (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val order_progress_queries :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value list -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
  Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val memory_potential_row_queries :
  memory_cfg_problem -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
  (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) ->
  (order_value * finite_word_memory) ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val memory_progress_row_queries :
  memory_cfg_problem -> (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int * Big_int_Z.big_int) ->
  Big_int_Z.big_int -> (order_value * finite_word_memory) ->
  (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val memory_count_index_queries :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (memory_cfg_annotation -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int)
  -> Big_int_Z.big_int -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int

val memory_count_rows_queries :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (memory_cfg_annotation -> (bool * Big_int_Z.big_int) * Big_int_Z.big_int)
  -> (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int)

val memory_potential_queries :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> bool * Big_int_Z.big_int) ->
  (register_name * Big_int_Z.big_int) list -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
  (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int)

val memory_progress_queries :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> bool * Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int * Big_int_Z.big_int) -> Big_int_Z.big_int ->
  (bool * Big_int_Z.big_int) * (Big_int_Z.big_int * Big_int_Z.big_int)

val cfg_count_queries_prepared :
  order_program -> Big_int_Z.big_int -> order_value -> order_value list ->
  Big_int_Z.big_int -> Big_int_Z.big_int option list list ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  ((cfg_component_result * Big_int_Z.big_int) * invariant_local_work) * (Big_int_Z.big_int * Big_int_Z.big_int)

val memory_count_queries_prepared :
  memory_cfg_problem -> memory_cfg_annotation invariant_evidence ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  ((cfg_component_result * Big_int_Z.big_int) * invariant_local_work) * (Big_int_Z.big_int * Big_int_Z.big_int)

val cfg_problem_work :
  cfg_finite_input -> cfg_local_problem * Big_int_Z.big_int

val memory_problem_work :
  memory_finite_input -> memory_local_problem * Big_int_Z.big_int

val cfg_code_supported_work :
  (Big_int_Z.big_int * order_instruction) list -> bool * Big_int_Z.big_int

val memory_code_supported_work :
  (Big_int_Z.big_int * memory_cfg_instruction) list ->
  bool * Big_int_Z.big_int

val cfg_diagnostic_prepared_detailed :
  cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * invariant_local_work

val cfg_diagnostic_prepared_work :
  cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * Big_int_Z.big_int

val cfg_diagnostic_prepared :
  cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) -> cfg_component_result

type cfg_result =
| CfgAccepted of q
| CfgInvalidEvidence of cfg_component
| CfgUnknown of cfg_component

val cfg_diagnostic_finite :
  cfg_finite_input -> cfg_finite_certificate -> cfg_result

val cfg_validation_next :
  (cfg_component_result * validation_work) -> (unit ->
  cfg_component_result * validation_work) ->
  cfg_component_result * validation_work

val cfg_validation_count :
  cfg_finite_input -> cfg_finite_certificate ->
  cfg_component_result * validation_work

val cfg_validation_timing :
  cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * validation_work

val cfg_validation_capacity :
  cfg_finite_certificate -> cfg_component_result * validation_work

val cfg_validation_lp :
  cfg_finite_certificate -> cfg_component_result * validation_work

val cfg_validation_prepared :
  cfg_finite_input -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * validation_work

val cfg_validation_finite :
  cfg_finite_input -> cfg_finite_certificate -> cfg_result * validation_work

val memory_validation_count :
  memory_finite_input -> memory_finite_certificate -> memory_cfg_annotation
  invariant_evidence -> cfg_component_result * validation_work

val memory_validation_timing :
  memory_finite_input -> memory_finite_certificate -> memory_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  cfg_component_result * validation_work

val memory_validation_capacity :
  memory_finite_certificate -> cfg_component_result * validation_work

val memory_validation_lp :
  memory_finite_certificate -> cfg_component_result * validation_work

val memory_validation_prepared :
  memory_finite_input -> memory_finite_certificate -> memory_annotation
  invariant_evidence -> memory_cfg_annotation invariant_evidence ->
  (Big_int_Z.big_int -> Big_int_Z.big_int) -> (Big_int_Z.big_int ->
  Big_int_Z.big_int list option) -> cfg_component_result * validation_work

val memory_validation_finite :
  memory_finite_input -> memory_finite_certificate ->
  memory_result * validation_work

type collecting_limits = { collecting_document_limit : Big_int_Z.big_int;
                           collecting_obligation_limit : Big_int_Z.big_int }

val collecting_default_limits : collecting_limits

val budget_string_acc :
  Big_int_Z.big_int -> char list -> Big_int_Z.big_int ->
  bool * Big_int_Z.big_int

val budget_string_work :
  Big_int_Z.big_int -> char list -> bool * Big_int_Z.big_int

val budget_documents_work :
  collecting_limits -> char list -> char list -> char list ->
  bool * Big_int_Z.big_int

val budget_nested_work :
  ('a1 -> 'a2 list) -> 'a1 list -> Big_int_Z.big_int * Big_int_Z.big_int

val cfg_structural_size_work :
  cfg_finite_certificate -> Big_int_Z.big_int * Big_int_Z.big_int

val cfg_work_within_work :
  collecting_limits -> cfg_finite_certificate -> bool * Big_int_Z.big_int

val memory_structural_size_work :
  memory_finite_certificate -> Big_int_Z.big_int * Big_int_Z.big_int

val memory_work_within_work :
  collecting_limits -> memory_finite_certificate -> bool * Big_int_Z.big_int

val cfg_lr_packet_tokens : cfg_bound_packet -> Big_int_Z.big_int list

val memory_lr_packet_tokens : memory_bound_packet -> Big_int_Z.big_int list

val cfg_lr_validation_input : cfg_finite_input -> q -> q -> cfg_finite_input

val memory_lr_validation_input :
  memory_finite_input -> q -> q -> memory_finite_input

val cfg_lr_validation_prepared :
  cfg_finite_input -> q -> q -> cfg_finite_certificate -> cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  bool * validation_work

val memory_lr_validation_prepared :
  memory_finite_input -> q -> q -> memory_finite_certificate ->
  memory_annotation invariant_evidence -> memory_cfg_annotation
  invariant_evidence -> (Big_int_Z.big_int -> Big_int_Z.big_int) ->
  (Big_int_Z.big_int -> Big_int_Z.big_int list option) ->
  bool * validation_work

val cfg_lr_validation_finite :
  cfg_finite_input -> q -> q -> cfg_finite_certificate -> q
  option * validation_work

val memory_lr_validation_finite :
  memory_finite_input -> q -> q -> memory_finite_certificate -> q
  option * validation_work

val wire_words_tail_acc :
  char list -> char list -> char list list -> Big_int_Z.big_int -> char list
  list * Big_int_Z.big_int

val wire_words_tail_work : char list -> char list list * Big_int_Z.big_int

val packet_transport_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  Big_int_Z.big_int list option * Big_int_Z.big_int

val packet_decode_work :
  (Big_int_Z.big_int list -> 'a1 numeric_input_result * Big_int_Z.big_int) ->
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  'a1 numeric_input_result * Big_int_Z.big_int

val cfg_read_packet_work :
  Big_int_Z.big_int list -> (cfg_bound_packet * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val cfg_decode_packet_tokens_work :
  Big_int_Z.big_int list -> cfg_bound_packet
  numeric_input_result * Big_int_Z.big_int

val cfg_lr_decode_packet_tokens_work :
  Big_int_Z.big_int list -> cfg_bound_packet
  numeric_input_result * Big_int_Z.big_int

val memory_read_packet_work :
  Big_int_Z.big_int list -> (memory_bound_packet * Big_int_Z.big_int list)
  option * Big_int_Z.big_int

val memory_decode_packet_tokens_work :
  Big_int_Z.big_int list -> memory_bound_packet
  numeric_input_result * Big_int_Z.big_int

val memory_lr_decode_packet_tokens_work :
  Big_int_Z.big_int list -> memory_bound_packet
  numeric_input_result * Big_int_Z.big_int

val cfg_decode_packet_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  cfg_bound_packet numeric_input_result * Big_int_Z.big_int

val memory_decode_packet_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  memory_bound_packet numeric_input_result * Big_int_Z.big_int

val cfg_lr_decode_packet_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  cfg_bound_packet numeric_input_result * Big_int_Z.big_int

val memory_lr_decode_packet_work :
  (char list -> Big_int_Z.big_int option * Big_int_Z.big_int) -> char list ->
  memory_bound_packet numeric_input_result * Big_int_Z.big_int

type lr_result =
| LRAccepted of q
| LRInvalidEvidence of cfg_component
| LRUnknown of cfg_component

val cfg_lr_diagnostic_input : cfg_finite_input -> q -> q -> cfg_finite_input

val memory_lr_diagnostic_input :
  memory_finite_input -> q -> q -> memory_finite_input

val cfg_lr_diagnostic_finite_work :
  cfg_finite_input -> q -> q -> cfg_finite_certificate ->
  lr_result * validation_work

val memory_lr_diagnostic_finite_work :
  memory_finite_input -> q -> q -> memory_finite_certificate ->
  lr_result * validation_work

val cfg_lr_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  lr_result * consumer_work

val cfg_lr_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> lr_result

val memory_lr_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  lr_result * consumer_work

val memory_lr_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> lr_result

val memory_source_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  memory_result * consumer_work

val memory_source_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> memory_result

val memory_source_lr_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  lr_result * consumer_work

val memory_source_lr_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> lr_result

val cfg_source_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  cfg_result * consumer_work

val cfg_source_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> cfg_result

val cfg_source_lr_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  lr_result * consumer_work

val cfg_source_lr_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> lr_result

val memory_diagnostic_bytes_work :
  collecting_limits -> char list -> char list -> char list ->
  memory_result * consumer_work

val memory_diagnostic_bytes :
  collecting_limits -> char list -> char list -> char list -> memory_result

val value_threshold_lower :
  Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int

val value_threshold_upper :
  Big_int_Z.big_int list -> Big_int_Z.big_int -> Big_int_Z.big_int

val value_widen_thresholds :
  Big_int_Z.big_int list -> signed_interval -> signed_interval ->
  signed_interval

val value_merge_thresholds :
  Big_int_Z.big_int list -> value_state -> value_state -> value_state

val value_instruction_thresholds : loop_instruction -> Big_int_Z.big_int list

val order_flags_same : bool option -> bool option -> bool

val order_value_same : order_value -> order_value -> bool

val order_value_merge :
  Big_int_Z.big_int list -> order_value -> order_value -> order_value

val order_value_insert :
  Big_int_Z.big_int list -> order_value -> order_value list -> order_value
  list

val order_value_expand :
  Big_int_Z.big_int list -> (Big_int_Z.big_int -> order_instruction option)
  -> order_value list -> order_value list

val order_value_iterate :
  Big_int_Z.big_int -> Big_int_Z.big_int list -> (Big_int_Z.big_int ->
  order_instruction option) -> Big_int_Z.big_int -> order_value ->
  order_value list -> order_value list option

val order_value_analyze :
  Big_int_Z.big_int -> Big_int_Z.big_int list -> (Big_int_Z.big_int ->
  order_instruction option) -> Big_int_Z.big_int -> order_value ->
  order_value list option

val order_program_thresholds :
  (Big_int_Z.big_int * order_instruction) list -> Big_int_Z.big_int list

val potential_raise :
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int ->
  Big_int_Z.big_int -> (Big_int_Z.big_int * Big_int_Z.big_int) list

val potential_registers : register_name list

val affine_seed :
  (register_name * Big_int_Z.big_int) list -> value_state list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list

val affine_coefficients : Big_int_Z.big_int list

val affine_pairs : register_name list -> affine_terms list

val affine_candidates : (register_name * Big_int_Z.big_int) list list

val order_relax_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
  -> (register_name * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list

val order_relax :
  Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  order_value list -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list

val order_candidate :
  Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
  Big_int_Z.big_int list -> (register_name * Big_int_Z.big_int) list ->
  order_value -> order_value list -> affine_witness

val order_try :
  Big_int_Z.big_int -> (register_name * Big_int_Z.big_int) list list ->
  Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
  Big_int_Z.big_int -> order_value -> order_value list -> Big_int_Z.big_int
  list -> affine_witness option

val order_infer :
  Big_int_Z.big_int -> Big_int_Z.big_int -> (Big_int_Z.big_int ->
  order_instruction option) -> Big_int_Z.big_int -> order_value ->
  order_value list -> Big_int_Z.big_int list -> affine_witness option

val order_progress_relax_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
  -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> order_value ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list

val order_progress_relax :
  Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
  Big_int_Z.big_int list -> order_value list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list

val order_progress_infer :
  Big_int_Z.big_int -> (Big_int_Z.big_int -> order_instruction option) ->
  Big_int_Z.big_int -> order_value list -> Big_int_Z.big_int list ->
  ((Big_int_Z.big_int * Big_int_Z.big_int) list * Big_int_Z.big_int) option

type location_forms = (Big_int_Z.big_int * affine_terms) list

val location_terms :
  location_forms -> Big_int_Z.big_int -> (register_name * Big_int_Z.big_int)
  list

val affine_delta :
  (register_name * Big_int_Z.big_int) list ->
  (register_name * Big_int_Z.big_int) list ->
  (register_name * Big_int_Z.big_int) list

val location_effects :
  location_forms -> order_value -> order_instruction ->
  (Big_int_Z.big_int * Big_int_Z.big_int) list option

val location_valid : location_forms -> bool

val location_potential_row :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int list
  -> location_forms -> (Big_int_Z.big_int * Big_int_Z.big_int) list ->
  order_value -> bool

val location_potential_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value -> order_value list -> Big_int_Z.big_int list -> location_forms
  -> (Big_int_Z.big_int * Big_int_Z.big_int) list -> Big_int_Z.big_int -> bool

type location_witness = { location_witness_forms : location_forms;
                          location_witness_offsets : (Big_int_Z.big_int * Big_int_Z.big_int)
                                                     list;
                          location_witness_upper : Big_int_Z.big_int }

val location_witness_check :
  (Big_int_Z.big_int -> order_instruction option) -> Big_int_Z.big_int ->
  order_value -> order_value list -> Big_int_Z.big_int list ->
  location_witness -> bool
