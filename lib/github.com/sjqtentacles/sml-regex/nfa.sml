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

  type frag = {start : int, out : int list ref}

  type prog =
      { instrs : instr Array.array
      , start : int
      , ncap : int
      , names : (string * int) list
      , flags : flags
      , lazy : bool
      , alt : bool
      }

  fun grow (code, instr) =
      let
        val pc = Array.length code
        val bigger = Array.array (pc + 1, IJump 0)
      in
        Array.copy {src = code, dst = bigger, di = 0};
        Array.update (bigger, pc, instr);
        (bigger, pc)
      end

  fun patch (code, pcs, target) =
      List.app
        (fn pc =>
           Array.update (code, pc,
             case Array.sub (code, pc) of
                 ISplit (a, _) => ISplit (a, target)
               | IJump _ => IJump target
               | x => x))
        pcs

  fun patchFirst (code, pc, target) =
      Array.update (code, pc,
        case Array.sub (code, pc) of
            ISplit (_, b) => ISplit (target, b)
          | x => x)

  fun hasAlt node =
      case node of
          Alt _ => true
        | Seq xs => List.exists hasAlt xs
        | Star (x, _) => hasAlt x
        | Plus (x, _) => hasAlt x
        | Quest (x, _) => hasAlt x
        | Cap (_, x) => hasAlt x
        | NamedCap (_, _, x) => hasAlt x
        | NoCap x => hasAlt x
        | _ => false

  fun hasLazy node =
      case node of
          Star (_, Lazy) => true
        | Plus (_, Lazy) => true
        | Quest (_, Lazy) => true
        | Alt xs => List.exists hasLazy xs
        | Seq xs => List.exists hasLazy xs
        | Cap (_, x) => hasLazy x
        | NamedCap (_, _, x) => hasLazy x
        | NoCap x => hasLazy x
        | _ => false

  fun compile ({ast, flags, ngroup, names}) =
      let
        val code = ref (Array.fromList [] : instr Array.array)

        fun emit instr =
            let val (c', pc) = grow (!code, instr)
            in code := c'; pc end

        val lazyExits = ref ([] : int list)

        fun patchExit splitPc target =
            patchFirst (!code, splitPc, target)

        fun patchFrags (pcs, target) =
            List.app
              (fn pc =>
                 if List.exists (fn x => x = pc) (!lazyExits) then patchExit pc target
                 else patch (!code, [pc], target))
              pcs

        fun concat (f1, f2) =
            ( patchFrags (! (#out f1), #start f2)
            ; {start = #start f1, out = #out f2}
            )

        fun altCompile compileLeft compileRight =
            let
              val splitPc = emit (ISplit (0, 0))
              val left = compileLeft ()
              val right = compileRight ()
              val _ = patchFirst (!code, splitPc, #start left)
              val _ = patch (!code, [splitPc], #start right)
            in {start = splitPc, out = ref ((! (#out left)) @ (! (#out right)))} end

        fun star (greedy, compileFrag) =
            let
              val splitPc = emit (ISplit (0, 0))
              val frag = compileFrag ()
              val _ =
                  if greedy then patchFirst (!code, splitPc, #start frag)
                  else patch (!code, [splitPc], #start frag)
              val _ = patch (!code, ! (#out frag), splitPc)
            in
              if greedy then {start = splitPc, out = ref [splitPc]}
              else (lazyExits := splitPc :: !lazyExits; {start = splitPc, out = ref [splitPc]})
            end

        fun mkFrag mk =
            let val pc = mk ()
                val jmp = emit (IJump 0)
            in {start = pc, out = ref [jmp]} end

        fun go node =
            case node of
                Empty =>
                  let val pc = emit (IJump 0)
                  in {start = pc, out = ref [pc]} end
              | Char c => mkFrag (fn () => emit (IChar c))
              | Dot => mkFrag (fn () => emit IAny)
              | Class (_, p) => mkFrag (fn () => emit (IClass p))
              | Alt xs => compileAlts xs
              | Seq xs =>
                  List.foldl (fn (x, f) => concat (f, go x)) (go Empty) xs
              | Star (x, q) => star (q = Greedy, fn () => go x)
              | Plus (x, q) => concat (go x, star (q = Greedy, fn () => go x))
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
                    val _ = patch (!code, ! (#out body), exit)
                  in {start = entry, out = ref [jmp]} end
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
        val _ = patchFrags (! (#out body), save1)
        val _ = emit IMatch
        val ncap = 2 * (ngroup + 1)
      in
        { instrs = !code
        , start = save0
        , ncap = ncap
        , names = names
        , flags = flags
        , lazy = hasLazy ast
        , alt = hasAlt ast
        }
      end
end
