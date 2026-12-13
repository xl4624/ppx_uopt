open Test_helpers

module R = struct
  type t =
    #{ x : int8#
     ; c : char#
     }
  [@@deriving unboxed_option { none = #{ x = #0s } }]
end

let () =
  assert (R.Option.is_none R.Option.none);
  assert (R.Option.is_none #{ R.x = #0s; c = Stdlib_stable.Char_u.of_char 'z' });
  let v = R.Option.some #{ R.x = #1s; c = Stdlib_stable.Char_u.of_char 'a' } in
  assert (R.Option.is_some v);
  assert (eq_int8_u (R.Option.value_exn v).#x #1s)
;;
