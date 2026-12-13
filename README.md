# ppx_uopt

`[@@deriving unboxed_option]` generates an allocation-free `Option` module for
unboxed scalar types and unboxed records in OxCaml.

`'a option` allocates a heap block on every `Some x`, and `'a or_null`
requires `'a : value` so it can't wrap unboxed types like `float#` or
`#{ ... }`. `ppx_uopt` does neither: `some x` is `#(true, x)` in tagged mode,
or `x` itself with one reserved sentinel value in sentinel mode.

## Installation

Requires an OxCaml switch.

```
opam pin add ppx_uopt git+https://github.com/xl4624/ppx_uopt.git
```

```dune
(library
 (name mylib)
 (libraries unboxed)
 (preprocess (pps ppx_uopt ppx_jane)))
```

## Generated interface

```ocaml
module Option : sig
  type value = t
  type t  (* = value or #(bool * value), depending on representation *)

  val none            : t
  val some            : value -> t
  val is_none         : t -> bool
  val is_some         : t -> bool
  val value           : t -> default:value -> value
  val value_exn       : t -> value          (* raises Invalid_argument on none *)
  val unsafe_value    : t -> value          (* skip the is_none check *)

  module Optional_syntax : sig
    module Optional_syntax : sig
      val is_none      : t -> bool
      val unsafe_value : t -> value
    end
  end
end
```

Every function has `[@inline]` and `[@@zero_alloc]`, so calls are inlined and
the compiler checks that none of them allocate.

The nested `Optional_syntax.Optional_syntax` module wires this type up to Jane
Street's [`[%optional]`](https://github.com/janestreet/ppx_optional) syntax
extension, if you use it.

## Supported types

Scalars: `float#`, `float32#`, `int32#`, `int64#`, `nativeint#`, `int8#`,
`int16#`, `int#`, `char#`.

Unboxed tuples of scalars, e.g. `#(int8# * float#)` (see [Unboxed-tuple
payloads](#unboxed-tuple-payloads)).

Unboxed records, with any mix of scalars, immediates (`int`, `bool`, `char`,
`float`), contract types `M.t` (see [Contract fields](#contract-fields)), or any
other value-layout field. A field whose type is syntactically an unboxed tuple
is rejected with a clear error instead: it isn't value-layout, so it can't
stand in for the placeholder tagged mode needs. Give it a name via its own
`[@@deriving unboxed_option]` type and use it as a contract field instead.

## Representations

### Tagged (default)

When no `none = ...` is given, the deriver uses an unboxed bool-tagged pair,
`Option.t = #(bool * value)`:

```ocaml
type token = float# [@@deriving unboxed_option]
(* Option.none   = #(false, nan) *)
(* Option.some v = #(true, v)   *)
```

`is_none` only inspects the bool tag, so the payload of `none` doesn't have to
be a special value. Tagged mode works on any record, including ones with
`string`, `array`, or other heap-allocated fields.

### Sentinel via `none = ...`

When you supply a `none = ...` override, `Option.t = value` directly - no extra
tag, no padding. You're reserving one specific value to mean "none":

```ocaml
type token = int8# [@@deriving unboxed_option { none = #0s }]
(* Option.none = #0s; Option.some is the identity *)
```

The sentinel can be any expression, not just a literal. It's evaluated once, when
`none` is defined. Keep in mind that `some` doesn't check its argument:
`some #0s` above is `none`.

## Record examples

For records, write `none = #{ ... }`. Listed fields are `is_none`
discriminators; omitted fields are payload-only and `is_none` doesn't inspect
them. A single discriminator gives the simplest, fastest predicate.

```ocaml
type packed_pair = #{ x : int8#; y : int32# }
[@@deriving unboxed_option { none = #{ x = #12s; y = #0l } }]
(* is_none v = (v.#x = #12s) && (v.#y = #0l) - both must match *)
```

```ocaml
type packed_pair = #{ x : int8#; y : float# }
[@@deriving unboxed_option { none = #{ x = #15s } }]
(* is_none v = (v.#x = #15s); y can be anything - including nan *)
```

Opaque fields (anything that isn't a recognised scalar, immediate, or contract
type) are allowed too. Omit them to make them payload-only, or list them to have
them compared with `Stdlib.( = )`:

```ocaml
type record = #{ id : int; tag : string }
[@@deriving unboxed_option { none = #{ id = -1 } }]
(* is_none v = (Stdlib.Int.equal v.#id (-1)); tag is payload-only *)
```

## Unboxed-tuple payloads

`type t = #(ty1 * ty2 * ...)` works like a scalar payload, generalized to
several components. There are no field names, so - unlike unboxed records -
there's no partial override: a `none = #( ... )` sentinel must supply every
component, and every component is always an `is_none` discriminator.

```ocaml
type packed_pair = #(int8# * int32#)
[@@deriving unboxed_option { none = #(#12s, #0l) }]
(* is_none v = match v with #(x, y) -> x = #12s && y = #0l - both must match *)
```

Tagged mode (no override) works the same way as for scalars and records:

```ocaml
type packed_pair = #(int8# * char#)
[@@deriving unboxed_option]
(* Option.t = #(bool * #(int8# * char#)) *)
```

Components must all be recognised unboxed scalars; a mix of scalar, immediate,
or contract components isn't supported - use an unboxed record instead, which
also gives you field names and partial overrides.

## Contract fields

A field typed `M.t` is supported when `M.Option` provides the right interface.
This lets you nest types that already have their own `Option` module without
re-deriving.

```ocaml
val M.Option.none         : M.Option.t
val M.Option.unsafe_value : M.Option.t -> M.t
val M.Option.is_none      : M.t -> bool   (* required only in sentinel mode *)
```

When `M` is itself `[@@deriving unboxed_option]`, this is automatic:

```ocaml
module Inner = struct
  type t = float# [@@deriving unboxed_option]
end

module Outer = struct
  type t = #{ inner : Inner.t; count : int# }
  [@@deriving unboxed_option]
end
```

For types that don't derive `unboxed_option`, hand-roll a compatible module (see
[test/test_contract_field.ml](./test/test_contract_field.ml) for a worked
example with a custom float wrapper).

In a sentinel override, a contract field can only be written as
`M.Option.none`, which means "this field is `M`'s none". It is checked with
`M.Option.is_none`, so `M` has to use sentinel mode itself:

```ocaml
type t = #{ inner : Inner.t; n : int }
[@@deriving unboxed_option { none = #{ inner = Inner.Option.none; n = -1 } }]
```

Whether a field is a contract field is decided from its syntax alone: any `M.t`
counts. For a type like `String.t` that has no `Option` module, mark the field
`[@uopt.opaque]`:

```ocaml
type t = #{ name : String.t [@uopt.opaque]; n : int }
[@@deriving unboxed_option]
```

## Aliases

`type t = M.t [@@deriving unboxed_option]` generates an `Option` module that
delegates to `M.Option`. Aliases don't take a `none = ...`.

```ocaml
type t = Some_module.t [@@deriving unboxed_option]
(* Option.t = Some_module.Option.t, all functions delegate. *)
```

## Naming

The generated module is always called `Option`, whatever the type is called. If
you derive two types in the same module, the second `Option` shadows the first.
Give each type its own module (`module Token = struct type t = ... end`).

## Signatures

Use the same attribute in the `.mli`. A signature only needs to know which
representation is in use, but it still has to repeat the `none = ...`, because
that's what selects sentinel mode:

```ocaml
type t = #{ x : int8#; y : int }
[@@deriving unboxed_option { none = #{ x = #0s } }]
```

See [test/](./test/) for more examples.
