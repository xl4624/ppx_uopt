module Tagged = struct
  type t =
    #{ name : String.t [@uopt.opaque]
     ; n : int
     }
  [@@deriving unboxed_option]
end

module Sentinel = struct
  type t =
    #{ name : String.t [@uopt.opaque]
     ; n : int
     }
  [@@deriving unboxed_option { none = #{ name = "" } }]
end

let () =
  assert (Tagged.Option.is_none Tagged.Option.none);
  let v = Tagged.Option.some #{ Tagged.name = "a"; n = 1 } in
  assert (String.equal (Tagged.Option.value_exn v).#name "a");
  assert (Sentinel.Option.is_none Sentinel.Option.none);
  assert (Sentinel.Option.is_none #{ Sentinel.name = ""; n = 5 });
  assert (Sentinel.Option.is_some #{ Sentinel.name = "x"; n = 5 })
;;
