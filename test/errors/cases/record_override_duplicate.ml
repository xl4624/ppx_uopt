type t =
  #{ x : int8#
   ; y : int
   }
[@@deriving unboxed_option { none = #{ x = #0s; x = #1s } }]
