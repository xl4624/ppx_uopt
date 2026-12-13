open Test_helpers
open! Float_u

module Computed_nan = struct
  type t = float# [@@deriving unboxed_option { none = Float_u.of_float Float.nan }]
end

module Computed_nan32 = struct
  type t = float32# [@@deriving unboxed_option { none = Float32_u.of_float Float.nan }]
end

module Computed_float = struct
  type t = float# [@@deriving unboxed_option { none = Float_u.of_float 1.5 }]
end

module Boxed_float_field = struct
  type t =
    #{ x : float
     ; y : int
     }
  [@@deriving unboxed_option { none = #{ x = Float.of_string "nan"; y = -1 } }]
end

module Tuple_nan = struct
  type t = #(int8# * float#)
  [@@deriving unboxed_option { none = #(#0s, Float_u.of_float Float.nan) }]
end

module Record_nan = struct
  type t =
    #{ a : int8#
     ; b : float#
     }
  [@@deriving unboxed_option { none = #{ a = #3s; b = Float_u.of_float Float.nan } }]
end

let () =
  assert (Computed_nan.Option.is_none Computed_nan.Option.none);
  assert (Computed_nan.Option.is_none (Computed_nan.Option.some Float_u.nan));
  assert (Computed_nan.Option.is_some (Computed_nan.Option.some #1.0));
  assert (Computed_nan32.Option.is_none Computed_nan32.Option.none);
  assert (Computed_nan32.Option.is_some (Computed_nan32.Option.some #1.0s));
  assert (Computed_float.Option.is_none Computed_float.Option.none);
  assert (Computed_float.Option.is_none (Computed_float.Option.some #1.5));
  assert (Computed_float.Option.is_some (Computed_float.Option.some Float_u.nan));
  assert (Boxed_float_field.Option.is_none Boxed_float_field.Option.none);
  assert (Boxed_float_field.Option.is_some #{ Boxed_float_field.x = Float.nan; y = 0 });
  assert (Boxed_float_field.Option.is_some #{ Boxed_float_field.x = 1.0; y = -1 });
  assert (Tuple_nan.Option.is_none Tuple_nan.Option.none);
  assert (Tuple_nan.Option.is_some #(#0s, #2.0));
  assert (Tuple_nan.Option.is_some #(#1s, Float_u.nan));
  assert (Record_nan.Option.is_none Record_nan.Option.none);
  assert (eq_int8_u Record_nan.Option.none.#a #3s);
  assert (Record_nan.Option.is_some #{ Record_nan.a = #3s; b = #0.0 })
;;
