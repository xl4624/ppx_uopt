open Test_helpers

module Inner = struct
  type t = int8# [@@deriving unboxed_option { none = #0s }]
end

module Outer = struct
  type t =
    #{ inner : Inner.t
     ; n : int
     }
  [@@deriving unboxed_option { none = #{ inner = Inner.Option.none; n = -1 } }]
end

let () =
  assert (Outer.Option.is_none Outer.Option.none);
  assert (eq_int8_u Outer.Option.none.#inner #0s);
  assert (Outer.Option.is_none #{ Outer.inner = #0s; n = -1 });
  assert (Outer.Option.is_some #{ Outer.inner = #5s; n = -1 });
  assert (Outer.Option.is_some #{ Outer.inner = #0s; n = 0 })
;;
