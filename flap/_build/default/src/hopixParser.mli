
(* The type of tokens. *)

type token = 
  | WHILE
  | VIRGULE
  | UNTIL
  | UNIV
  | TYPE_VARIABLE of (string)
  | TYPE
  | TO
  | THEN
  | STRING of (string)
  | RPAREN
  | REF
  | RCROCH
  | RCHEVRON
  | RACCOL
  | POINT_VIRGULE
  | POINT
  | PLUS
  | MOINS
  | MATCH
  | LPAREN
  | LET
  | LECTURE
  | LCROCH
  | LCHEVRON
  | LACCOL
  | INT of (int64)
  | IF
  | IDENT of (string)
  | FUN
  | FROM
  | FOR
  | FLECHE
  | EXTERN
  | ETOILE
  | EST_SUP_EGAL
  | EST_SUP
  | EST_INF_EGAL
  | EST_INF
  | EST_EGAL
  | EOF
  | ELSE
  | EGAL
  | DO
  | DIV
  | CONSTR_ID of (string)
  | CONJONCT
  | COMP_OR
  | COMP_AND
  | CHAR of (char)
  | BSLASH
  | BARRE
  | ANNOT
  | AND
  | AFFECT

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val program: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (HopixAST.t)

module MenhirInterpreter : sig
  
  (* The incremental API. *)
  
  include MenhirLib.IncrementalEngine.INCREMENTAL_ENGINE
    with type token = token
  
end

(* The entry point(s) to the incremental API. *)

module Incremental : sig
  
  val program: Lexing.position -> (HopixAST.t) MenhirInterpreter.checkpoint
  
end
