(* A collection of functors to reduce the tedium of writing asserters *)
signature TO_STRING =
sig
  type t
  val toString: t -> string
end

signature COMPARABLE =
sig
  type t
  val compare: t * t -> order
end

functor EqFn(
  structure T: sig
    include TO_STRING
    eqtype t
  end
) =
struct
  val eq = eqPretty T.toString op=
end

functor RangeFn(
  structure C: COMPARABLE
  structure T: TO_STRING
  sharing C.t = T.t
) =
struct
  fun inRange {hi, lo} v =
    case C.compare (v, lo) of
      LESS => raise Assert (T.toString v ^ " is less than " ^ T.toString lo)
    | _ =>
      (case Int.compare (v, hi) of
        | LESS => ()
        | _ => raise Assert (T.toString v ^ " is greater than or equal to " ^ T.toString hi))
end
