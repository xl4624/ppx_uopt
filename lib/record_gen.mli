(** AST generation helpers for unboxed-record payloads. *)

open Ppxlib

(** Generated local binding name for the default payload extracted from a delegated
    contract field's [Option.none]. *)
val contract_payload_name : string -> string

(** Never-observed placeholder for a field no sentinel constrains. *)
val default_payload_for_field : loc:location -> label_declaration -> expression

(** The record used for [Option.none]; omitted fields get {!default_payload_for_field}. *)
val gen_unboxed_record_none
  :  loc:location
  -> label_declaration list
  -> none_override:expression option
  -> expression

(** Local bindings needed by record code generation: contract fields get a payload
    extracted from [M.Option.none], plus [M.Option.is_none] when [need_is_none]. *)
val contract_helper_items
  :  loc:location
  -> label_declaration list
  -> need_is_none:bool
  -> structure_item list

(** Whether sentinel-mode [is_none] for [labels] under [none_override] uses polymorphic
    equality on an opaque field. Such bodies can't be statically proven [@@zero_alloc];
    callers gate the [assume] annotation on this. *)
val unboxed_record_is_none_uses_poly_eq
  :  loc:location
  -> label_declaration list
  -> none_override:expression option
  -> bool

(** Build the [is_none] predicate for a sentinel-backed unboxed record: the conjunction of
    per-field equality checks for only the fields listed in [none = #{ ... }]. Omitted
    fields are payload-only and may freely take any value. *)
val gen_unboxed_record_is_none_sentinel
  :  loc:location
  -> label_declaration list
  -> none_override:expression option
  -> expression
  -> expression
