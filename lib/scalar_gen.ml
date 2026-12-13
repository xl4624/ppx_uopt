open Ppxlib
open Ast_builder.Default
open Uopt_types
open Ast_helpers

let none_override_expr ~loc ~kind expr =
  let expr = to_unboxed_constant_expr ~loc expr in
  match kind with
  | Int_u_scalar ->
    (* [int#] has no literal syntax; wrap a tagged-int constant via [%int#_of_int]. *)
    (match Ppxlib_jane.Shim.Expression_desc.of_parsetree expr.pexp_desc ~loc with
     | Pexp_constant c ->
       (match Ppxlib_jane.Shim.Constant.of_parsetree c with
        | Pconst_integer (_, None) -> eapply ~loc (evar ~loc "_uopt_of_int") [ expr ]
        | _ -> expr)
     | _ -> expr)
  | _ -> expr
;;

let none_expr = none_override_expr

let default_payload_expr ~loc = function
  | Float_u_scalar -> [%expr Stdlib_upstream_compatible.Float_u.of_float Stdlib.nan]
  | Float32_u_scalar ->
    [%expr
      Stdlib_stable.Float32_u.of_float
        (Stdlib_upstream_compatible.Float_u.of_float Stdlib.nan)]
  | Int32_u_scalar -> to_unboxed_constant_expr ~loc [%expr 0l]
  | Int64_u_scalar -> to_unboxed_constant_expr ~loc [%expr 0L]
  | Nativeint_u_scalar -> to_unboxed_constant_expr ~loc [%expr 0n]
  | Int8_u_scalar -> to_unboxed_constant_expr ~loc [%expr 0s]
  | Int16_u_scalar -> to_unboxed_constant_expr ~loc [%expr 0S]
  | Int_u_scalar -> eapply ~loc (evar ~loc "_uopt_of_int") [ [%expr 0] ]
  | Char_u_scalar -> to_unboxed_constant_expr ~loc [%expr '\000']
;;

let equal_fn ~loc = function
  | Float_u_scalar -> [%expr Stdlib_upstream_compatible.Float_u.equal]
  | Float32_u_scalar -> [%expr Stdlib_stable.Float32_u.equal]
  | Int32_u_scalar -> [%expr Stdlib_upstream_compatible.Int32_u.equal]
  | Int64_u_scalar -> [%expr Stdlib_upstream_compatible.Int64_u.equal]
  | Nativeint_u_scalar -> [%expr Stdlib_upstream_compatible.Nativeint_u.equal]
  | Int8_u_scalar -> evar ~loc "_uopt_equal_int8"
  | Int16_u_scalar -> evar ~loc "_uopt_equal_int16"
  | Int_u_scalar -> evar ~loc "_uopt_equal_int"
  | Char_u_scalar -> evar ~loc "_uopt_equal_char"
;;

let nan_paths = function
  | Float_u_scalar -> Some [ "Float_u.nan"; "Stdlib.Float_u.nan" ]
  | Float32_u_scalar -> Some [ "Float32_u.nan"; "Stdlib.Float32_u.nan" ]
  | _ -> None
;;

let is_nan_fn ~loc = function
  | Float32_u_scalar -> [%expr Stdlib_stable.Float32_u.is_nan]
  | _ -> [%expr Stdlib_upstream_compatible.Float_u.is_nan]
;;

let is_none_body ~loc ~kind ~sentinel ~sentinel_ref t_expr =
  let sentinel = none_override_expr ~loc ~kind sentinel in
  match nan_paths kind with
  | Some nan_paths ->
    float_is_none
      ~loc
      ~is_nan:(is_nan_fn ~loc kind)
      ~equal:(equal_fn ~loc kind)
      ~nan_paths
      ~sentinel
      ~sentinel_ref
      t_expr
  | None ->
    eapply
      ~loc
      (equal_fn ~loc kind)
      [ t_expr; sentinel_operand ~loc ~sentinel ~sentinel_ref ]
;;

let sexp_of_value_expr ~loc kind value_expr =
  let atom s = [%expr Sexplib0.Sexp.Atom [%e s]] in
  let sexp_of_t_via mod_name =
    eapply ~loc (with_alloc_var ~loc (evar ~loc (mod_name ^ ".sexp_of_t"))) [ value_expr ]
  in
  (* Small-int kinds don't have a typed [sexp_of_t]; convert to [int] then to a string. *)
  let int_atom_of to_int_path =
    atom [%expr Stdlib.string_of_int ([%e evar ~loc to_int_path] [%e value_expr])]
  in
  match kind with
  | Float_u_scalar -> sexp_of_t_via "Float_u"
  | Float32_u_scalar -> sexp_of_t_via "Float32_u"
  | Int32_u_scalar -> sexp_of_t_via "Int32_u"
  | Int64_u_scalar -> sexp_of_t_via "Int64_u"
  | Nativeint_u_scalar -> sexp_of_t_via "Nativeint_u"
  | Int8_u_scalar -> int_atom_of "Stdlib_stable.Int8_u.to_int"
  | Int16_u_scalar -> int_atom_of "Stdlib_stable.Int16_u.to_int"
  | Int_u_scalar -> int_atom_of "Stdlib_stable.Int_u.to_int"
  | Char_u_scalar ->
    atom
      [%expr
        Stdlib.String.make
          1
          ([%e evar ~loc "Stdlib_stable.Char_u.to_char"] [%e value_expr])]
;;

type primitive =
  | Equal_int8
  | Equal_int16
  | Of_int
  | Equal_int
  | Char_to_int8

let compare_primitive a b = Stdlib.compare a b

let primitive_item ~loc = function
  | Equal_int8 ->
    [%stri external _uopt_equal_int8 : int8# -> int8# -> bool = "%int8#_equal"]
  | Equal_int16 ->
    [%stri external _uopt_equal_int16 : int16# -> int16# -> bool = "%int16#_equal"]
  | Of_int -> [%stri external _uopt_of_int : int -> int# = "%int#_of_int"]
  | Equal_int -> [%stri external _uopt_equal_int : int# -> int# -> bool = "%int#_equal"]
  | Char_to_int8 -> [%stri external _uopt_char_to_int8 : char# -> int8# = "%identity"]
;;

let primitives_for_kind = function
  | Float_u_scalar
  | Float32_u_scalar
  | Int32_u_scalar
  | Int64_u_scalar
  | Nativeint_u_scalar -> []
  | Int8_u_scalar -> [ Equal_int8 ]
  | Int16_u_scalar -> [ Equal_int16 ]
  | Int_u_scalar -> [ Of_int; Equal_int ]
  (* [char#] doesn't expose a primitive equality, so go via [int8#]: convert each operand
     with the [%identity] cast, then compare with [%int8#_equal]. *)
  | Char_u_scalar -> [ Equal_int8; Char_to_int8 ]
;;

let extra_bindings ~loc = function
  | Float_u_scalar
  | Float32_u_scalar
  | Int32_u_scalar
  | Int64_u_scalar
  | Nativeint_u_scalar
  | Int8_u_scalar
  | Int16_u_scalar
  | Int_u_scalar -> []
  | Char_u_scalar ->
    [ let_inline
        ~loc
        "_uopt_equal_char"
        [%expr fun x y -> _uopt_equal_int8 (_uopt_char_to_int8 x) (_uopt_char_to_int8 y)]
    ]
;;
