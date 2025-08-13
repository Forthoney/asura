signature ASSERT =
sig
  val assert: bool -> unit
  val raises: (exn -> bool) -> (unit -> 'a) -> unit
  
  val eq: ''a -> ''a -> unit
  val eq': ('a * 'a -> bool) -> 'a -> 'a -> 't
  val eqPretty: ('a -> string) -> ('a * 'a -> bool) -> 'a -> 'a -> unit
  val eqInt: int -> int -> unit
  val eqStr: string -> string -> unit
  val eqSubstrContent: substring -> substring -> unit
  val eqSubstrSource: substring -> substring -> unit
  val isEmptyStr: string -> unit  
  val isEmptySubstr: substring -> unit

  (* run a single test and report failure *)
  val run : unit -> unit -> string option
end
