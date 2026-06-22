(* demo.sml - drive a scripted key sequence through the pure line editor and
   print the resulting line + actions. No real terminal is involved: this is
   exactly how an impure shell would use the library, but fully deterministic. *)

open Readline

fun actStr a =
  case a of
      Redraw   => "Redraw"
    | Submit s => "Submit \"" ^ s ^ "\""
    | Cancel   => "Cancel"
    | Eof      => "Eof"
    | Bell     => "Bell"
    | Noop     => "Noop"

fun keyStr k =
  case k of
      Char c => "Char #\"" ^ String.str c ^ "\""
    | Enter => "Enter"     | Backspace => "Backspace" | Delete => "Delete"
    | Left => "Left"       | Right => "Right"         | Up => "Up"
    | Down => "Down"       | Home => "Home"           | End => "End"
    | Tab => "Tab"         | CtrlA => "CtrlA"         | CtrlE => "CtrlE"
    | CtrlK => "CtrlK"     | CtrlU => "CtrlU"         | CtrlW => "CtrlW"
    | CtrlY => "CtrlY"     | CtrlL => "CtrlL"         | CtrlC => "CtrlC"
    | CtrlD => "CtrlD"     | CtrlR => "CtrlR"         | Alt c => "Alt #\"" ^ String.str c ^ "\""

fun chars s = List.map Char (String.explode s)

(* Run a key script, tracing each step. *)
fun drive label st0 keys =
  let
    val () = print ("\n== " ^ label ^ " ==\n")
    fun show (s, a) =
      let val {text, cursor} = render s
      in print ("  " ^ StringCvt.padRight #" " 12 ("[" ^ actStr a ^ "]")
                ^ " |" ^ text ^ "|  (cursor col " ^ Int.toString cursor ^ ")\n")
      end
    fun loop (s, _) [] = s
      | loop (s, _) (k :: ks) =
          let
            val (s', a) = step s k
            val () = print ("  key " ^ StringCvt.padRight #" " 12 (keyStr k))
            val () = show (s', a)
          in loop (s', a) ks end
  in loop (st0, Noop) keys end

(* A toy completer: completes the word "co" to "console" and "li" to "line". *)
val comp : completer =
  fn (buf, _) =>
    if String.isSuffix "co" buf
    then {replacement = "console", candidates = ["console"]}
    else if String.isSuffix "li" buf
    then {replacement = "line", candidates = ["line", "list"]}
    else {replacement = "", candidates = []}

val () =
  let
    (* 1. Type a word, jump to the start, prepend, kill a word, yank it back. *)
    val s = init {prompt = "sml> ", history = []}
    val s = drive "edit: insert, C-a, C-w, C-y"
              s (chars "hello world" @ [CtrlW, CtrlY, CtrlA, Char #">", Char #" "])

    (* 2. Tab completion via the injected pure completer. *)
    val s2 = initWith {prompt = "sml> ", history = [], completer = comp}
    val _ = drive "complete: type 'echo co' then Tab"
              s2 (chars "echo co" @ [Tab])

    (* 3. History recall across submits. *)
    val h = init {prompt = "sml> ", history = []}
    val h = drive "history: submit two lines, recall with Up/Down"
              h (chars "let x = 1" @ [Enter] @ chars "let y = 2" @ [Enter]
                 @ [Up, Up, Down])

    (* 4. Decode a raw terminal byte stream (arrow keys + a partial tail). *)
    val ESC = String.str (Char.chr 27)
    val raw = "ab" ^ ESC ^ "[D" ^ ESC ^ "[3~" ^ ESC ^ "["
    val (keys, leftover) = decode raw
    val () = print "\n== decode: raw \"ab ESC[D ESC[3~ ESC[\" ==\n"
    val () = print ("  keys     = ["
                    ^ String.concatWith ", " (List.map keyStr keys) ^ "]\n")
    val () = print ("  leftover = " ^ Int.toString (String.size leftover)
                    ^ " byte(s) held for the next read\n")
  in () end
