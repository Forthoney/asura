(* Namespacing + export filter *)
structure Assertion : ASSERTION =
struct
  type 'a t = 'a assertion
  open General Typed
end
