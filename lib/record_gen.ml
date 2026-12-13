open Ppxlib
open Ast_builder.Default
open Uopt_types
open Ast_helpers
open Classification

let contract_payload_name field_name = "_uopt_contract_" ^ field_name ^ "_payload"
let contract_is_none_name field_name = "_uopt_contract_" ^ field_name ^ "_is_none"

let immediate_equal_fn ~loc = function
  | Imm_int -> evar ~loc "Stdlib.Int.equal"
  | Imm_bool -> evar ~loc "Stdlib.Bool.equal"
  | Imm_char -> evar ~loc "Stdlib.Char.equal"
  | Imm_float -> evar ~loc "Stdlib.Float.equal"
;;

let immediate_default_expr ~loc = function
  | Imm_int -> [%expr 0]
  | Imm_bool -> [%expr false]
  | Imm_char -> [%expr '\000']
  | Imm_float -> [%expr 0.]
;;

let unboxed_record_none_overrides ~loc labels = function
  | None -> []
  | Some expr ->
    (match Ppxlib_jane.Shim.Expression_desc.of_parsetree expr.pexp_desc ~loc with
     | Pexp_record_unboxed_product (override_fields, None) ->
       let _ : string list =
         List.fold_left
           (fun seen ((lid : longident loc), _) ->
             let name =
               match lid.txt with
               | Lident s -> s
               | _ ->
                 Location.raise_errorf
                   ~loc:lid.loc
                   "ppx_uopt: expected an unqualified field name"
             in
             if List.mem name seen
             then
               Location.raise_errorf
                 ~loc:lid.loc
                 "ppx_uopt: duplicate none override for unboxed-record field '%s'"
                 name;
             if not (List.exists (fun ld -> ld.pld_name.txt = name) labels)
             then
               Location.raise_errorf
                 ~loc:lid.loc
                 "ppx_uopt: field '%s' from none override not found in type"
                 name;
             name :: seen)
           []
           override_fields
       in
       List.map
         (fun ((lid : longident loc), e) -> Longident.last_exn lid.txt, e)
         override_fields
     | Pexp_record_unboxed_product (_, Some _) ->
       Location.raise_errorf
         ~loc:expr.pexp_loc
         "ppx_uopt: unboxed-record none sentinel does not support `with`"
     | _ ->
       Location.raise_errorf
         ~loc:expr.pexp_loc
         "ppx_uopt: unboxed-record none sentinel must be an unboxed record literal, e.g. \
          #{ x = #0s }")
;;

let default_payload_for_field ~loc (ld : label_declaration) =
  match classify_record_field ld with
  | Record_field_scalar kind -> Scalar_gen.default_payload_expr ~loc kind
  | Record_field_contract _ -> evar ~loc (contract_payload_name ld.pld_name.txt)
  | Record_field_immediate imm -> immediate_default_expr ~loc imm
  | Record_field_opaque field_type -> opaque_default_payload_expr ~loc field_type
;;

(* [M.Option.is_none] is the only check available, so any other value would never match. *)
let check_contract_override ~loc ~field_name ~base expr =
  let expected = String.concat "." (Longident.flatten_exn base @ [ "Option"; "none" ]) in
  if not (expr_is_qualified_ident ~loc expr [ expected ])
  then
    Location.raise_errorf
      ~loc:expr.pexp_loc
      "ppx_uopt: contract field '%s' can only be overridden as '%s' (it is matched with \
       %s.Option.is_none); omit it to make it payload-only."
      field_name
      expected
      (String.concat "." (Longident.flatten_exn base))
;;

let override_for_field ~loc ld expr =
  match classify_record_field ld with
  | Record_field_scalar kind -> Scalar_gen.none_expr ~loc ~kind expr
  | Record_field_contract base ->
    let field_name = ld.pld_name.txt in
    check_contract_override ~loc ~field_name ~base expr;
    evar ~loc (contract_payload_name field_name)
  | Record_field_immediate _ | Record_field_opaque _ -> expr
;;

let gen_unboxed_record_none ~loc labels ~none_override =
  let override_exprs = unboxed_record_none_overrides ~loc labels none_override in
  let fields =
    List.map
      (fun (ld : label_declaration) ->
        let field_name = ld.pld_name.txt in
        let field_none =
          match List.assoc_opt field_name override_exprs with
          | Some expr -> override_for_field ~loc ld expr
          | None -> default_payload_for_field ~loc ld
        in
        Located.lident ~loc field_name, field_none)
      labels
  in
  pexp_record_unboxed_product ~loc fields None
;;

let contract_helper_items ~loc labels ~need_is_none =
  labels
  |> List.concat_map (fun (ld : label_declaration) ->
    match classify_record_field ld with
    | Record_field_contract base ->
      let field_name = ld.pld_name.txt in
      let m_option name = qual_evar ~loc base [ "Option"; name ] in
      let payload =
        let_def_pat
          ~loc
          (ppat_constraint
             ~loc
             (pvar ~loc (contract_payload_name field_name))
             ld.pld_type)
          [%expr [%e m_option "unsafe_value"] [%e m_option "none"]]
      in
      let is_none_helper =
        let_inline
          ~loc
          (contract_is_none_name field_name)
          [%expr fun v -> [%e m_option "is_none"] v]
      in
      payload :: (if need_is_none then [ is_none_helper ] else [])
    | Record_field_scalar _ | Record_field_immediate _ | Record_field_opaque _ -> [])
;;

let unboxed_record_is_none_uses_poly_eq ~loc labels ~none_override =
  let override_exprs = unboxed_record_none_overrides ~loc labels none_override in
  List.exists
    (fun (ld : label_declaration) ->
      match classify_record_field ld with
      | Record_field_opaque _ -> List.mem_assoc ld.pld_name.txt override_exprs
      | Record_field_scalar _ | Record_field_contract _ | Record_field_immediate _ ->
        false)
    labels
;;

let is_none_check_for_field ~loc t_expr ld sentinel =
  let field = Located.lident ~loc ld.pld_name.txt in
  let access = pexp_unboxed_field ~loc t_expr field in
  let sentinel_ref = pexp_unboxed_field ~loc (evar ~loc "none") field in
  match classify_record_field ld with
  | Record_field_scalar kind ->
    Scalar_gen.is_none_body ~loc ~kind ~sentinel ~sentinel_ref access
  | Record_field_contract _ ->
    eapply ~loc (evar ~loc (contract_is_none_name ld.pld_name.txt)) [ access ]
  | Record_field_immediate Imm_float ->
    float_is_none
      ~loc
      ~is_nan:(evar ~loc "Stdlib.Float.is_nan")
      ~equal:(evar ~loc "Stdlib.Float.equal")
      ~nan_paths:[ "Float.nan"; "Stdlib.Float.nan"; "Stdlib.nan"; "nan" ]
      ~sentinel
      ~sentinel_ref
      access
  | Record_field_immediate imm ->
    eapply
      ~loc
      (immediate_equal_fn ~loc imm)
      [ access; sentinel_operand ~loc ~sentinel ~sentinel_ref ]
  | Record_field_opaque _ ->
    [%expr Stdlib.( = ) [%e access] [%e sentinel_operand ~loc ~sentinel ~sentinel_ref]]
;;

let gen_unboxed_record_is_none_sentinel ~loc labels ~none_override t_expr =
  let override_exprs = unboxed_record_none_overrides ~loc labels none_override in
  let checks =
    labels
    |> List.filter_map (fun ld ->
      List.assoc_opt ld.pld_name.txt override_exprs
      |> Option.map (is_none_check_for_field ~loc t_expr ld))
  in
  match checks with
  | [] ->
    Location.raise_errorf
      ~loc
      "ppx_uopt: [@@@@deriving unboxed_option { none = #{ ... } }] needs at least one \
       field in the override to discriminate [is_none]; got an empty record."
  | first :: rest ->
    List.fold_left (fun acc check -> [%expr Stdlib.( && ) [%e acc] [%e check]]) first rest
;;
