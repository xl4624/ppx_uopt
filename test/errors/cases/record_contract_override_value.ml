type t =
  #{ inner : Inner.t
   ; n : int
   }
[@@deriving unboxed_option { none = #{ inner = #5s; n = -1 } }]
