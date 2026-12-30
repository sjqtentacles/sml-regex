(* ast.sml — internal AST and compile-time flags for sml-regex. *)

structure Ast =
struct
  datatype quant = Greedy | Lazy

  (* Bol and Eol are the (?m) line anchors; without (?m) the parser emits Bos
     and Eos for '^' and '$'. *)
  datatype anchor =
      Bol | Eol | Bos | Eos | WordB | NotWordB

  datatype node =
      Empty
    | Char of char
    | Dot                      (* any character but newline *)
    | Class of string * (char -> bool)
    | Alt of node list
    | Seq of node list
    | Star of node * quant
    | Plus of node * quant
    | Quest of node * quant
    | Cap of int * node
    | NamedCap of string * int * node
    | NoCap of node
    | Anchor of anchor

  type flags =
      { icase : bool
      , multiline : bool
      , dotall : bool
      }

  val defaultFlags = {icase = false, multiline = false, dotall = false}

  exception Syntax of string

  (* Largest compiled program, in instructions. It bounds the expansion of
     counted repeats, nested ones included. *)
  val maxInstrs = 500000

  fun isWord c =
      Char.isAlphaNum c orelse c = #"_"

  fun icaseChar c =
      if Char.isUpper c then Char.toLower c
      else if Char.isLower c then Char.toUpper c
      else c

  fun digitPred c = Char.isDigit c
  fun wordPred c = isWord c
  fun spacePred c =
      c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
      orelse c = #"\f" orelse c = #"\v"
end
