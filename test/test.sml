structure Tests =
struct

  open Readline

  (* Fold a sequence of keys through `step`, returning the final state and the
     action produced by the *last* key. *)
  fun feed st ks =
    foldl (fn (k, (s, _)) => Readline.step s k) (st, Noop) ks

  (* Convenience: a list of self-inserting Char keys for a literal string. *)
  fun chars s = List.map Char (String.explode s)

  fun act st ks = #2 (feed st ks)

  fun actStr a =
    case a of
        Redraw    => "redraw"
      | Submit s  => "submit:" ^ s
      | Cancel    => "cancel"
      | Eof       => "eof"
      | Bell      => "bell"
      | Noop      => "noop"

  fun keyStr k =
    case k of
        Char c    => "'" ^ String.str c ^ "'"
      | Enter     => "Enter"
      | Backspace => "BS"
      | Delete    => "Del"
      | Left      => "Left"
      | Right     => "Right"
      | Up        => "Up"
      | Down      => "Down"
      | Home      => "Home"
      | End       => "End"
      | Tab       => "Tab"
      | CtrlA     => "C-a"
      | CtrlE     => "C-e"
      | CtrlK     => "C-k"
      | CtrlU     => "C-u"
      | CtrlW     => "C-w"
      | CtrlY     => "C-y"
      | CtrlL     => "C-l"
      | CtrlC     => "C-c"
      | CtrlD     => "C-d"
      | CtrlR     => "C-r"
      | Alt c     => "M-" ^ String.str c

  fun keysStr ks = "[" ^ String.concatWith "," (List.map keyStr ks) ^ "]"

  fun checkDecode name (input, expKeys, expRest) =
    let val (ks, rest) = Readline.decode input
    in
      Harness.checkString (name ^ " keys") (keysStr expKeys, keysStr ks);
      Harness.checkString (name ^ " rest")
        (String.toString expRest, String.toString rest)
    end

  val ESC = String.str (Char.chr 27)

  fun base () = init {prompt = "> ", history = []}

  fun runAll () =
    let
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Insertion & cursor"

      val (s, _) = feed (base ()) (chars "hello")
      val () = Harness.checkString "type hello -> buffer" ("hello", buffer s)
      val () = Harness.checkInt    "type hello -> cursor" (5, cursor s)

      (* Ctrl-A then insert X -> "Xhello", cursor 1. *)
      val (s2, _) = feed s [CtrlA, Char #"X"]
      val () = Harness.checkString "C-a then X -> buffer" ("Xhello", buffer s2)
      val () = Harness.checkInt    "C-a then X -> cursor" (1, cursor s2)

      (* Insert in the middle. *)
      val (sm, _) = feed (base ()) [Char #"a", Char #"c", Left, Char #"b"]
      val () = Harness.checkString "mid-insert -> buffer" ("abc", buffer sm)
      val () = Harness.checkInt    "mid-insert -> cursor" (2, cursor sm)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Cursor movement"

      val (sc, _) = feed (base ()) (chars "hello")
      val () = Harness.checkInt "start cursor" (5, cursor sc)
      val () = Harness.checkInt "Left"      (4, cursor (#1 (feed sc [Left])))
      val () = Harness.checkInt "Left Left" (3, cursor (#1 (feed sc [Left, Left])))
      val () = Harness.checkInt "Left Right"(5, cursor (#1 (feed sc [Left, Right])))
      val () = Harness.checkInt "Home"      (0, cursor (#1 (feed sc [Home])))
      val () = Harness.checkInt "End"       (5, cursor (#1 (feed sc [Home, End])))
      val () = Harness.checkInt "C-a"       (0, cursor (#1 (feed sc [CtrlA])))
      val () = Harness.checkInt "C-e"       (5, cursor (#1 (feed sc [Home, CtrlE])))
      val () = Harness.checkString "Left at start rings bell" ("bell", actStr (act sc [Home, Left]))
      val () = Harness.checkString "Right at end rings bell"  ("bell", actStr (act sc [Right]))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Backspace & Delete"

      val (sb, _) = feed (base ()) (chars "hello")
      val (sb, _) = feed sb [Backspace]
      val () = Harness.checkString "Backspace -> buffer" ("hell", buffer sb)
      val () = Harness.checkInt    "Backspace -> cursor" (4, cursor sb)

      val (sd, _) = feed (base ()) (chars "hello")
      val (sd, _) = feed sd [Home, Delete]
      val () = Harness.checkString "Delete -> buffer" ("ello", buffer sd)
      val () = Harness.checkInt    "Delete -> cursor" (0, cursor sd)

      val () = Harness.checkString "Backspace at start rings bell"
                 ("bell", actStr (act (base ()) [Backspace]))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Kill & yank"

      (* C-w kills the previous word; C-y yanks it back (round-trip). *)
      val (sw, _) = feed (base ()) (chars "foo bar")
      val (sw, _) = feed sw [CtrlW]
      val () = Harness.checkString "C-w -> buffer"   ("foo ", buffer sw)
      val () = Harness.checkInt    "C-w -> cursor"   (4, cursor sw)
      val () = Harness.checkString "C-w -> kill ring" ("bar", killRing sw)
      val (sy, _) = feed sw [CtrlY]
      val () = Harness.checkString "C-w then C-y round-trip" ("foo bar", buffer sy)
      val () = Harness.checkInt    "C-y -> cursor" (7, cursor sy)

      (* C-k kills to end of line. *)
      val (sk, _) = feed (base ()) (chars "hello")
      val (sk, _) = feed sk [Home, Right, Right, CtrlK]
      val () = Harness.checkString "C-k -> buffer"    ("he", buffer sk)
      val () = Harness.checkString "C-k -> kill ring" ("llo", killRing sk)

      (* C-u kills to start of line. *)
      val (su, _) = feed (base ()) (chars "hello")
      val (su, _) = feed su [Home, Right, Right, CtrlU]
      val () = Harness.checkString "C-u -> buffer"    ("llo", buffer su)
      val () = Harness.checkInt    "C-u -> cursor"    (0, cursor su)
      val () = Harness.checkString "C-u -> kill ring" ("he", killRing su)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Submit / Cancel / EOF"

      val () = Harness.checkString "Enter -> Submit"
                 ("submit:hello", actStr (act (base ()) (chars "hello" @ [Enter])))
      val () = Harness.checkString "C-c -> Cancel"
                 ("cancel", actStr (act (base ()) (chars "abc" @ [CtrlC])))
      val () = Harness.checkString "C-d on empty -> Eof"
                 ("eof", actStr (act (base ()) [CtrlD]))
      (* C-d on a non-empty line deletes the char under the cursor. *)
      val (sdd, _) = feed (base ()) (chars "abc")
      val (sdd, _) = feed sdd [Home, CtrlD]
      val () = Harness.checkString "C-d non-empty deletes" ("bc", buffer sdd)
      val () = Harness.checkString "C-l -> Redraw"
                 ("redraw", actStr (act (base ()) [CtrlL]))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "History recall"

      (* Submit two lines, then walk Up/Down through history. *)
      val (h0, _) = feed (base ()) (chars "first" @ [Enter])
      val (h1, _) = feed h0 (chars "second" @ [Enter])
      val () = Harness.checkStringList "history accumulates"
                 (["first", "second"], history h1)

      val () = Harness.checkString "Up recalls most recent"
                 ("second", buffer (#1 (feed h1 [Up])))
      val () = Harness.checkString "Up Up recalls older"
                 ("first", buffer (#1 (feed h1 [Up, Up])))
      val () = Harness.checkString "Up Up Down back to recent"
                 ("second", buffer (#1 (feed h1 [Up, Up, Down])))
      val () = Harness.checkString "Up Down restores empty line"
                 ("", buffer (#1 (feed h1 [Up, Down])))
      val () = Harness.checkString "Up past oldest rings bell"
                 ("bell", actStr (act h1 [Up, Up, Up]))
      val () = Harness.checkString "Down with no history nav rings bell"
                 ("bell", actStr (act h1 [Down]))

      (* History recall preserves a typed prefix as the saved line. *)
      val (h2, _) = feed h1 (chars "draft")
      val () = Harness.checkString "typed line preserved across Up/Down"
                 ("draft", buffer (#1 (feed h2 [Up, Down])))

      (* Editing a recalled line then submitting records the edit. *)
      val (h3, _) = feed h1 [Up, Char #"!", Enter]
      val () = Harness.checkStringList "edited recall submitted"
                 (["first", "second", "second!"], history h3)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Completion hook"

      val comp : completer =
        fn (buf, _) =>
          if buf = "he" then {replacement = "hello", candidates = ["hello"]}
          else {replacement = "", candidates = []}
      val cs = initWith {prompt = "> ", history = [], completer = comp}
      val (cs, _) = feed cs (chars "he")
      val (cs, ca) = step cs Tab
      val () = Harness.checkString "Tab completes word" ("hello", buffer cs)
      val () = Harness.checkInt    "Tab moves cursor"   (5, cursor cs)
      val () = Harness.checkString "Tab action"         ("redraw", actStr ca)
      (* No candidates -> bell. *)
      val () = Harness.checkString "Tab with no completer rings bell"
                 ("bell", actStr (act (base ()) [Char #"z", Tab]))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Reverse incremental search"

      val rs = init {prompt = "> ", history = ["hello world", "foo bar"]}
      val (rs, _) = feed rs [CtrlR]
      val () = Harness.checkBool "C-r enters search mode" (true, searching rs)
      val (rs, _) = feed rs [Char #"h"]
      val () = Harness.checkString "search matches history" ("hello world", buffer rs)
      val (rs, ra) = step rs Enter
      val () = Harness.checkString "Enter submits match" ("submit:hello world", actStr ra)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Word motion (Alt)"

      val (sa, _) = feed (base ()) (chars "foo bar baz")
      val () = Harness.checkInt "Alt-b back one word" (8, cursor (#1 (feed sa [Alt #"b"])))
      val () = Harness.checkInt "Alt-b Alt-b back two" (4, cursor (#1 (feed sa [Alt #"b", Alt #"b"])))
      val () = Harness.checkInt "Home Alt-f forward word" (3, cursor (#1 (feed sa [Home, Alt #"f"])))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Render view model"

      val (rv, _) = feed (base ()) (chars "hi")
      val {text, cursor = col} = render rv
      val () = Harness.checkString "render text" ("> hi", text)
      val () = Harness.checkInt    "render cursor column" (4, col)
      val {text = _, cursor = col2} = render (#1 (feed rv [Home]))
      val () = Harness.checkInt "render cursor at Home" (2, col2)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "ANSI decoder vectors"

      val () = checkDecode "ESC[D -> Left"   (ESC ^ "[D", [Left], "")
      val () = checkDecode "ESC[C -> Right"  (ESC ^ "[C", [Right], "")
      val () = checkDecode "ESC[A -> Up"     (ESC ^ "[A", [Up], "")
      val () = checkDecode "ESC[B -> Down"   (ESC ^ "[B", [Down], "")
      val () = checkDecode "ESC[H -> Home"   (ESC ^ "[H", [Home], "")
      val () = checkDecode "ESC[F -> End"    (ESC ^ "[F", [End], "")
      val () = checkDecode "ESC[3~ -> Delete"(ESC ^ "[3~", [Delete], "")
      val () = checkDecode "ESC[1~ -> Home"  (ESC ^ "[1~", [Home], "")
      val () = checkDecode "ESC[4~ -> End"   (ESC ^ "[4~", [End], "")
      val () = checkDecode "ESCOD -> Left (SS3)" (ESC ^ "OD", [Left], "")
      val () = checkDecode "ESCOA -> Up (SS3)"   (ESC ^ "OA", [Up], "")
      val () = checkDecode "ESC f -> Alt f"  (ESC ^ "f", [Alt #"f"], "")

      val () = checkDecode "0x7f -> Backspace" (String.str (Char.chr 127), [Backspace], "")
      val () = checkDecode "0x08 -> Backspace" (String.str (Char.chr 8), [Backspace], "")
      val () = checkDecode "0x01 -> CtrlA" (String.str (Char.chr 1), [CtrlA], "")
      val () = checkDecode "0x05 -> CtrlE" (String.str (Char.chr 5), [CtrlE], "")
      val () = checkDecode "0x17 -> CtrlW" (String.str (Char.chr 23), [CtrlW], "")
      val () = checkDecode "CR -> Enter" ("\r", [Enter], "")
      val () = checkDecode "LF -> Enter" ("\n", [Enter], "")
      val () = checkDecode "Tab byte -> Tab" ("\t", [Tab], "")
      val () = checkDecode "plain bytes -> Chars"
                 ("abc", [Char #"a", Char #"b", Char #"c"], "")
      val () = checkDecode "mixed plain + escape"
                 ("a" ^ ESC ^ "[D" ^ "b", [Char #"a", Left, Char #"b"], "")

      (* Partial / incomplete sequences are returned as leftover bytes. *)
      val () = checkDecode "lone ESC is partial" (ESC, [], ESC)
      val () = checkDecode "ESC[ is partial" (ESC ^ "[", [], ESC ^ "[")
      val () = checkDecode "ESC[3 is partial" (ESC ^ "[3", [], ESC ^ "[3")
      val () = checkDecode "keys then partial tail"
                 ("a" ^ ESC ^ "[", [Char #"a"], ESC ^ "[")

      (* Streaming decoder reassembles a split sequence. *)
      val (d1, k1) = Readline.feed (Readline.decoder) (Char.chr 27)
      val (d2, k2) = Readline.feed d1 #"["
      val (d3, k3) = Readline.feed d2 #"D"
      val () = Harness.checkString "stream feed yields no keys until complete"
                 ("[]", keysStr (k1 @ k2))
      val () = Harness.checkString "stream feed completes to Left" ("[Left]", keysStr k3)
      val () = Harness.checkString "stream decoder drained" ("", pending d3)

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "ANSI decoder: whole sequences are consumed"

      val () = checkDecode "ESC[1;5C Ctrl-Right" (ESC ^ "[1;5C", [Right], "")
      val () = checkDecode "ESC[1;2A Shift-Up then x" (ESC ^ "[1;2Ax", [Up, Char #"x"], "")
      val () = checkDecode "ESC[3;5~ Ctrl-Delete" (ESC ^ "[3;5~", [Delete], "")
      val () = checkDecode "ESC[[A Linux F1" (ESC ^ "[[Ax", [Char #"x"], "")
      val () = checkDecode "ESC[?1;2c device attributes" (ESC ^ "[?1;2cx", [Char #"x"], "")
      val () = checkDecode "ESC[<0;10;5M SGR mouse" (ESC ^ "[<0;10;5Mx", [Char #"x"], "")
      val () = checkDecode "ESC[2 q intermediate byte" (ESC ^ "[2 qx", [Char #"x"], "")
      val () = checkDecode "ESC[5~ PageUp" (ESC ^ "[5~x", [Char #"x"], "")
      val () = checkDecode "ESC[7$ rxvt Shift-Home" (ESC ^ "[7$x", [Char #"x"], "")
      val () = checkDecode "ESCOP F1 (SS3)" (ESC ^ "OPx", [Char #"x"], "")
      val () = checkDecode "ESC[1;5 is partial" (ESC ^ "[1;5", [], ESC ^ "[1;5")
      val () = checkDecode "ESC[[ is partial" (ESC ^ "[[", [], ESC ^ "[[")
      val () = checkDecode "ESC restarts a cut-off sequence"
                 (ESC ^ "[1" ^ ESC ^ "[D", [Left], "")
      val () = checkDecode "control byte cuts a sequence short" (ESC ^ "[1;\r", [Enter], "")

      val () = checkDecode "ESC ESC[D Alt-Left" (ESC ^ ESC ^ "[D", [Left], "")
      val () = checkDecode "ESC ESC OD Alt-Left (SS3)" (ESC ^ ESC ^ "OD", [Left], "")
      val () = checkDecode "ESC ESC is partial" (ESC ^ ESC, [], ESC ^ ESC)
      val () = checkDecode "Esc twice, then f"
                 (ESC ^ ESC ^ "f", [Alt #"\027", Char #"f"], "")
      val () = checkDecode "Esc twice, then Enter"
                 (ESC ^ ESC ^ "\r", [Alt #"\027", Enter], "")
      val () = checkDecode "Esc twice, then Left"
                 (ESC ^ ESC ^ ESC ^ "[D", [Alt #"\027", Left], "")
      val () = checkDecode "Esc twice, then UTF-8"
                 (ESC ^ ESC ^ "\195\169", [Alt #"\027", Char #"\195", Char #"\169"], "")

      val () = checkDecode "UTF-8 e-acute" ("\195\169", [Char #"\195", Char #"\169"], "")
      val () = checkDecode "bytes 128 and 255" ("\128\255", [Char #"\128", Char #"\255"], "")
      val () = checkDecode "ESC then UTF-8"
                 (ESC ^ "\195\169", [Char #"\195", Char #"\169"], "")
      val () = Harness.checkString "UTF-8 text reaches the buffer" ("caf\195\169",
                 buffer (#1 (feed (base ()) (#1 (Readline.decode "caf\195\169")))))

      (* Byte-wise feeding agrees with decoding the whole string. *)
      fun bytewise str =
        List.foldl (fn (c, (d, ks)) =>
                      let val (d', k) = Readline.feed d c in (d', ks @ k) end)
                   (Readline.decoder, []) (String.explode str)
      val stream = "a" ^ ESC ^ "[1;5C" ^ ESC ^ ESC ^ "[D" ^ ESC ^ "[[Ab" ^ ESC ^ "[7$c" ^ ESC ^ ESC ^ "d"
                   ^ ESC ^ "[1" ^ ESC ^ "OA" ^ ESC ^ "[?1;2c\195\169" ^ ESC ^ "[3"
      val (ds, bk) = bytewise stream
      val (wk, wr) = Readline.decode stream
      val () = Harness.checkString "feed = decode, keys" (keysStr wk, keysStr bk)
      val () = Harness.checkString "feed = decode, rest"
                 (String.toString wr, String.toString (pending ds))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Completion of an empty word"

      val always = initWith {prompt = "> ", history = [],
                             completer = fn _ => {replacement = "console",
                                                  candidates = ["console"]}}
      fun tab keys = buffer (#1 (feed always keys))
      val () = Harness.checkString "after a space" ("echo console", tab (chars "echo " @ [Tab]))
      val () = Harness.checkString "partial word" ("echo console", tab (chars "echo co" @ [Tab]))
      val () = Harness.checkString "at the start of the line"
                 ("consoleab", tab (chars "ab" @ [Home, Tab]))

      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Reverse search: stepping back and leaving"

      fun hist h = init {prompt = "> ", history = h}
      fun checkKeys name (h, keys, expBuf, expAct) =
        let val (st, a) = feed (hist h) keys
        in Harness.checkString (name ^ " buffer") (expBuf, buffer st);
           Harness.checkString (name ^ " action") (expAct, actStr a)
        end
      val a = Char #"a" and b = Char #"b"
      val () = checkKeys "Backspace on an empty query"
                 (["x"], [CtrlR, Backspace], "", "bell")
      val () = checkKeys "Backspace restores the original line"
                 (["xa"], chars "zz" @ [CtrlR, a, Backspace], "zz", "redraw")
      val () = checkKeys "Backspace undoes a C-r step"
                 (["ab1", "ab2"], [CtrlR, a, CtrlR, Backspace], "ab2", "redraw")
      val () = checkKeys "Backspace after a failed character"
                 (["ab1", "ab2"], [CtrlR, a, CtrlR, Char #"z", Backspace], "ab1", "redraw")
      val () = checkKeys "longer query keeps the current match"
                 (["ab1", "ab2"], [CtrlR, a, CtrlR, b], "ab1", "redraw")
      val () = checkKeys "longer query moves to an older match"
                 (["ab", "ac"], [CtrlR, a, b], "ab", "redraw")
      val () = checkKeys "C-c still restores the line"
                 (["ab1", "ab2"], chars "zz" @ [CtrlR, a, CtrlR, CtrlC], "zz", "redraw")
      val () = checkKeys "Up goes on from the match"
                 (["a1", "b", "c"], [CtrlR, a, Left, Up], "a1", "bell")
      val () = checkKeys "Up from a later match"
                 (["b", "a1", "c"], [CtrlR, a, Up], "b", "redraw")
      val () = checkKeys "Down goes on from the match"
                 (["a1", "b", "c"], [CtrlR, a, Left, Down], "b", "redraw")
      val () = checkKeys "Down past the newest restores the draft"
                 (["b", "a1"], chars "zz" @ [CtrlR, a, Left, Down], "zz", "redraw")
      val () = checkKeys "draft survives Up, search, Down"
                 (["b", "a1"], chars "zz" @ [Up, CtrlR, a, Left, Down], "zz", "redraw")
      val () = checkKeys "leaving without a match keeps the line"
                 (["b"], chars "zz" @ [CtrlR, Char #"q", Left, Up, Down], "zz", "redraw")
    in
      Harness.run ()
    end

  val run = runAll
end
