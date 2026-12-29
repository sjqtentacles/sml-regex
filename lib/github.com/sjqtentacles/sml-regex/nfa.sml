(* nfa.sml — Thompson NFA compiler (instruction list with patch lists). *)

structure Nfa =
struct
  open Ast

  datatype instr =
      IChar of char
    | IClass of (char -> bool)
    | IAny
    | ISplit of int * int
    | IJump of int
    | ISave of int
    | IMatch
    | IBol | IEol | IBos | IEos | IWordB | INotWordB

  (* The out-list holds the edges still to be patched: the pc of the jump or
     split, and for a split whether it is the first (preferred) target. *)
  type frag = {start : int, out : (int * bool) list}

  type prog =
      { instrs : instr Array.array
      , start : int
      , ncap : int
      , names : (string * int) list
      }

  fun patch (code, holes, target) =
      List.app
        (fn (pc, first) =>
           Array.update (code, pc,
             case Array.sub (code, pc) of
                 ISplit (a, b) => if first then ISplit (target, b) else ISplit (a, target)
               | IJump _ => IJump target
               | x => x))
        holes

  fun compile ({ast, ngroup, names}) =
      let
        val code = ref (Array.array (64, IMatch))
        val size = ref 0

        fun emit instr =
            let
              val pc = !size
              val cap = Array.length (!code)
            in
              if pc >= maxInstrs then raise Syntax "pattern too large" else ();
              if pc < cap then ()
              else
                let val bigger = Array.array (2 * cap, IMatch)
                in Array.copy {src = !code, dst = bigger, di = 0}; code := bigger end;
              Array.update (!code, pc, instr);
              size := pc + 1;
              pc
            end

        fun patchFrags (holes, target) = patch (!code, holes, target)

        fun concat (f1 : frag, f2 : frag) : frag =
            ( patchFrags (#out f1, #start f2)
            ; {start = #start f1, out = #out f2}
            )

        fun altCompile compileLeft compileRight : frag =
            let
              val splitPc = emit (ISplit (0, 0))
              val left : frag = compileLeft ()
              val right : frag = compileRight ()
              val () = patchFrags ([(splitPc, true)], #start left)
              val () = patchFrags ([(splitPc, false)], #start right)
              (* The order of the holes is irrelevant. Consing a single one keeps
                 the nested x(x(x)?)? of a bounded repeat linear. *)
              fun join ([x], ys) = x :: ys
                | join (xs, [y]) = y :: xs
                | join (xs, ys) = xs @ ys
            in {start = splitPc, out = join (#out left, #out right)} end

        (* x+: the body, then a split that prefers the body again when greedy
           and the exit when lazy. *)
        fun plus (q, body : frag) : frag =
            let
              val greedy = q = Greedy
              val splitPc = emit (ISplit (0, 0))
              val () = patchFrags (#out body, splitPc)
              val () = patchFrags ([(splitPc, greedy)], #start body)
            in {start = #start body, out = [(splitPc, not greedy)]} end

        fun mkFrag mk =
            let val pc = mk ()
                val jmp = emit (IJump 0)
            in {start = pc, out = [(jmp, true)]} : frag end

        fun go node : frag =
            case node of
                Empty =>
                  let val pc = emit (IJump 0)
                  in {start = pc, out = [(pc, true)]} end
              | Char c => mkFrag (fn () => emit (IChar c))
              | Dot => mkFrag (fn () => emit IAny)
              | Class (_, p) => mkFrag (fn () => emit (IClass p))
              | Alt xs => compileAlts xs
              | Seq xs =>
                  List.foldl (fn (x, f) => concat (f, go x)) (go Empty) xs
              (* x* is (x+)? so that a body able to match the empty string gets
                 its first iteration, as in Perl. *)
              | Star (x, q) => go (Quest (Plus (x, q), q))
              | Plus (x, q) => plus (q, go x)
              | Quest (x, Greedy) =>
                  altCompile (fn () => go x) (fn () => go Empty)
              | Quest (x, Lazy) =>
                  altCompile (fn () => go Empty) (fn () => go x)
              | Cap (gid, x) =>
                  let
                    val entry = emit (ISave (2 * gid))
                    val body = go x
                    val exit = emit (ISave (2 * gid + 1))
                    val jmp = emit (IJump 0)
                    val () = patchFrags (#out body, exit)
                  in {start = entry, out = [(jmp, true)]} end
              | NamedCap (_, gid, x) => go (Cap (gid, x))
              | NoCap x => go x
              | Anchor Bol => mkFrag (fn () => emit IBol)
              | Anchor Eol => mkFrag (fn () => emit IEol)
              | Anchor Bos => mkFrag (fn () => emit IBos)
              | Anchor Eos => mkFrag (fn () => emit IEos)
              | Anchor WordB => mkFrag (fn () => emit IWordB)
              | Anchor NotWordB => mkFrag (fn () => emit INotWordB)

        and compileAlts xs =
            case xs of
                [] => go Empty
              | [x] => go x
              | h :: t => altCompile (fn () => go h) (fn () => compileAlts t)

        val save0 = emit (ISave 0)
        val body = go ast
        val save1 = emit (ISave 1)
        val () = patchFrags (#out body, save1)
        val _ = emit IMatch
        val ncap = 2 * (ngroup + 1)
      in
        { instrs = Array.tabulate (!size, fn i => Array.sub (!code, i))
        , start = save0
        , ncap = ncap
        , names = names
        }
      end
end
