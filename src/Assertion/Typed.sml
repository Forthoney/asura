local
  open General
in
  structure Typed =
  struct
    structure Int =
    struct
      val eq = eqPretty Int.toString op=
      fun inRange {hi, lo} v =
        case Int.compare (v, lo) of
          LESS =>
            raise Assert (Int.toString v ^ " is less than " ^ Int.toString lo)
        | _ =>
            (case Int.compare (v, hi) of
               LESS => ()
             | _ =>
                 raise Assert
                   (Int.toString v ^ " is greater than or equal to "
                    ^ Int.toString hi))
    end

    structure String =
    struct
      val eq = eqPretty String.toString op=
      fun isEmpty "" = ()
        | isEmpty s =
            raise Assert ("\"" ^ s ^ "\"" ^ " is not empty")
      fun contains s c =
        assert' ("\"" ^ s ^ "\"" ^ " does not contain " ^ Char.toString c)
          (Char.contains s c)
      fun notContains s c =
        assert' ("\"" ^ s ^ "\"" ^ " contains " ^ Char.toString c)
          (Char.contains s c)
    end

    structure Substring =
    struct
      fun eq a b = String.eq (Substring.string a, Substring.string b)
      fun isEmpty s =
        assert' ("'" ^ Substring.string s ^ "'" ^ "is empty")
      val contains = String.contains o Substring.string
      val notContains = String.notContains o Substring.string
      fun sharesParent a b =
        #1 (Substring.base a) = #1 (Substring.base b)
    end
  end
end
