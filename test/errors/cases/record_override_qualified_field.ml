type t = #{ x : int8# } [@@deriving unboxed_option { none = #{ M.x = #0s } }]
