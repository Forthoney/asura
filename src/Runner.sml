structure Runner :> RUNNER =
struct
  type outcome = {completed: int, failed: (string * string) list, remaining: int}

  (* This seemingly meaningless pattern is a hack to preserve call stack information in the presence of TCO
     When a test ends on an assertion (which happens very frequently), a series of program transformations occur
     ultimately leading to the loss of the test function in the call stack (see https://github.com/MLton/mlton/issues/609 for more info).
     To prevent this, an assertion cannot be the last function called by the test function.
     This justifies the existence of the `done` type with a single "constructor" (the `done` function),
     as it enforces that a test always calls a non-assertion function at the end. *)
  type done = unit
  type test = unit -> done

  (* Ideally, the done would be some trivial value like a unit or a literal.
     Unfortunately, MLton's optimizations work against us in this case, as such values are optimized out and TCO still happens.
     Therefore, the trivially side-effectful `print ""` is used instead, 
     avoiding being optimized out thanks to its side-effectfulness while not actually having any meaningful side-effect. *)
  fun done () = print ""

  fun extractTestName traces =
    let
      val rec loop =
        fn [] =>
          raise Fail
            ("failed to locate cause for the following traces:\n"
             ^ String.concatWith "\n" traces)
         | ([fnName, file, loc] :: ["Runner.run", _, _] :: rest) => fnName
         | (_ :: rest) => loop rest
    in
      (loop o map (String.tokens (fn c => c = #" "))) traces
    end

  fun run assertion =
    (assertion (); NONE)
    handle e =>
      SOME
        ( extractTestName (MLton.Exn.history e)
        , case e of
            Assertion.Assert msg => msg
          | _ => "unexpected exception: " ^ exnMessage e
        )

  fun all tests =
    {completed = length tests, failed = List.mapPartial run tests, remaining = 0}

  val failFast =
    let
      fun loop cnt [] = {completed = cnt, failed = [], remaining = 0}
        | loop cnt (t :: tests) =
          case run t of
            SOME v => {completed = cnt + 1, failed = [v], remaining = length tests}
          | NONE => loop (cnt + 1) tests
    in
      loop 0
    end

  fun prettyPrint {completed, remaining, failed} =
    let
      val total = "Total: " ^ Int.toString (completed + remaining)
      val comp = "Completed: " ^ Int.toString completed
      val remain = "Remaining: " ^ Int.toString remaining
      val fail = "Failed:\n" ^ String.concatWith "\n" (map (fn (test, reason) => "\t" ^ test ^ ": " ^ reason) failed)
    in
      print (String.concatWith "\n" [total, comp, remain, fail])
    end
end
