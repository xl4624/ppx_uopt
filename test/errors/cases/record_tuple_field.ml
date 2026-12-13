type t =
  #{ x : int8#
   ; p : #(int# * float#)
   }
[@@deriving unboxed_option]
