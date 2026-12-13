let s = #(#0s, #0l)

type t = #(int8# * int32#) [@@deriving unboxed_option { none = s }]
