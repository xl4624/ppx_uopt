type t = #(int8# * int32#) [@@deriving unboxed_option { none = #(#0s, #0l, #0L) }]
