(* ast.sml — internal AST and compile-time flags for sml-regex. *)

structure Ast =
struct
  datatype quant = Greedy | Lazy

  datatype anchor =
      Bol | Eol | Bos | Eos | WordB | NotWordB

  datatype node =
      Empty
    | Char of char
    | Dot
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

  fun mergeFlags (base : flags) (delta : flags) : flags =
      { icase = #icase delta orelse #icase base
      , multiline = #multiline delta orelse #multiline base
      , dotall = #dotall delta orelse #dotall base
      }

  fun isWord c =
      Char.isAlphaNum c orelse c = #"_"

  fun icaseChar c =
      if Char.isUpper c then Char.toLower c
      else if Char.isLower c then Char.toUpper c
      else c

  fun eqChar (c1, c2, icase) =
      if icase then c1 = c2 orelse c1 = icaseChar c2
      else c1 = c2

  fun digitPred c = Char.isDigit c
  fun wordPred c = isWord c
  fun spacePred c =
      c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
      orelse c = #"\f" orelse c = #"\v"
end
