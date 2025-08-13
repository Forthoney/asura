signature RUNNER =
sig
  type outcome = {completed: int, failed: (string * string) list, remaining: int}

  (* More details on this strange "done" pattern available in the structure declaration (Runner.sml) *)
  type done
  type test = unit -> done
  val done: unit -> done

  val run: test -> (string * string) option
  val all: test list -> outcome
  val failFast: test list -> outcome

  val prettyPrint: outcome -> unit
end
