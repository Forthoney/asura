structure General :> GENERAL =
struct
  type 'a t = 'a -> unit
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
