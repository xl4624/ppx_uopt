let base = #{ x = #0s }

type t = #{ x : int8# } [@@deriving unboxed_option { none = #{ base with x = #1s } }]
