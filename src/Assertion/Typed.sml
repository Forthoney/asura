local open General
in
  structure Typed =
  struct
    structure Int =
    struct
      val eq = eqPretty Int.toString op=
      fun inRange {hi, lo} v =
        case (Int.compare (v, lo), Int.compare (v, hi)) of
          (LESS, _) =>
            raise Assert (Int.toString v ^ " is less than " ^ Int.toString lo) 
        | (_, LESS) => ()
        | _ =>
            raise Assert
              (Int.toString v ^ " is greater than or equal to "
               ^ Int.toString hi) 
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
      fun eq (a, b) =
        String.eq (Substring.string a, Substring.string b)
      fun isEmpty s =
        assert' ("'" ^ Substring.string s ^ "'" ^ "is empty") (Substring.isEmpty s)
      val contains = String.contains o Substring.string
      val notContains = String.notContains o Substring.string
      fun sharesParent (a, b) =
        let
          val p1 = #1 (Substring.base a)
          val p2 = #1 (Substring.base b)
        in
          assert' ("'" ^ Substring.string a ^ "' and '" ^ Substring.string b ^ "' have \"" ^ p1 ^ "\" and \"" ^ p2 ^ "\" as respective parent strings") (p1 = p2)
        end
    end
  end
end
