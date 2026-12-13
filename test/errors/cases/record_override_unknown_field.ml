type t = #{ x : int8# } [@@deriving unboxed_option { none = #{ x = #0s; z = 1 } }]
