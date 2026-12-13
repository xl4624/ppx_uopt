open Test_helpers

module Tagged : sig
  type t = #{ x : int8# } [@@deriving unboxed_option]
end = struct
  type t = #{ x : int8# } [@@deriving unboxed_option]
end

module Sentinel : sig
  type t =
    #{ x : int8#
     ; y : int
     }
  [@@deriving unboxed_option { none = #{ x = #0s } }]
end = struct
  type t =
    #{ x : int8#
     ; y : int
     }
  [@@deriving unboxed_option { none = #{ x = #0s } }]
end

let () =
  assert (Tagged.Option.is_none Tagged.Option.none);
  assert (
    eq_int8_u (Tagged.Option.value_exn (Tagged.Option.some #{ Tagged.x = #4s })).#x #4s);
  assert (Sentinel.Option.is_none Sentinel.Option.none);
  assert (Sentinel.Option.is_some #{ Sentinel.x = #1s; y = 0 })
;;
