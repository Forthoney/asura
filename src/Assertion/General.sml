type 'a assertion = 'a -> unit

structure General :>
sig
  exception Assert of string
  val assert': string -> bool assertion
  val assert: bool assertion
  val raises: (exn -> bool) -> (unit -> 'a) assertion
  val eq: (''a * ''a) assertion
  val eq': ('a * 'a -> bool) -> ('a * 'a) assertion
  val eqPretty: ('a -> string) -> ('a * 'a -> bool) -> ('a * 'a) assertion
end =
struct
  exception Assert of string
  fun assert' _ true = ()
    | assert' msg false = raise Assert msg

  val assert = assert' "assertion fail"

  fun raises pred f =
    (f (); raise Assert "no exception raised")
    handle e => if pred e then () else raise Assert "raised incorrect exception"

  fun eq (a, b) =
    assert' "not equal" (a = b)

  fun eq' cmp args =
    assert' "not equal" (cmp args)

  fun eqPretty toString cmp (a, b) =
    assert' (toString a ^ " and " ^ toString b ^ " are not equal") (cmp (a, b))
end
