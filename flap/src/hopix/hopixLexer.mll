{ (* -*- tuareg -*- *)
  open Lexing
  open Error
  open Position
  open HopixParser

  let next_line_and f lexbuf  =
    Lexing.new_line lexbuf;
    f lexbuf

  let error lexbuf =
    error "during lexing" (lex_join lexbuf.lex_start_p lexbuf.lex_curr_p)


}

let newline = ('\010' | '\013' | "\013\010")

let blank   = [' ' '\009' '\012']

let digit = ['0'-'9']

let lettre_min = ['a'-'z']
let lettre_maj = ['A'-'Z']
let alpha_num = lettre_min | lettre_maj | digit | '_'

let atom = (['\000'-'\038' '\040'-'\255'] (* On exclut le guillemet simple ici *)
            | "\\x" ['0'-'9' 'a'-'f' 'A'-'F'] ['0'-'9' 'a'-'f' 'A'-'F']
            | '\\' | '\'' | '\n' | '\t' | '\b' | '\r')

let atom_ss_guil_double = (['\000'-'\033' '\035'-'\038' '\040'-'\255'] (* On exclut les guill. simples & double ici *)
            | "\\x" ['0'-'9' 'a'-'f' 'A'-'F'] ['0'-'9' 'a'-'f' 'A'-'F']
            | '\\' | '\'' | '\n' | '\t' | '\b' | '\r')

rule token = parse
  (** Layout *)
  (* On ignore déjà les sauts de ligne / tab. / espaces dans le code de base *)
  | newline         { next_line_and token lexbuf }
  | blank+          { token lexbuf               }
  | eof             { EOF       }

  (* Commentaires *)
  | "##" { next_line_and token lexbuf } (* Pour les commentaires en une ligne on passe juste à la ligne suivante *)
  | "{*" { commentaire 1 lexbuf } (* Commentaires en plusieurs lignes avec {* *} *)

  (* Identificateurs *)
  | lettre_min alpha_num* { VAR_ID (Lexing.lexeme lexbuf) } (* Identificateur de variables préfixe *)
  | lettre_maj alpha_num* { CONSTR_ID (Lexing.lexeme lexbuf) } (* Identificateur de constructeurs de données *)
  | lettre_min alpha_num* { LABEL_ID (Lexing.lexeme lexbuf) } (* Identificateur d’étiquettes d’enregistrement *)
  | lettre_min alpha_num* { TYPE_CON (Lexing.lexeme lexbuf) } (* Identificateur de constructeurs de type *)
  | '`' lettre_min alpha_num* { TYPE_VARIABLE (Lexing.lexeme lexbuf) } (* Identificateur de variables de type *)

  (* Littéraux entiers *)
  (* On utilise Int64 de la biblio. d'OCaml comme la consigne nous dit que
    "Les entiers utilisent une représentation binaire sur 64 bits en complément à deux" *)
  | '-'? digit+ as n { INT (Int64.of_string n) } (* Base décimale *)
  | "0x" ['0'-'9' 'a'-'f' 'A'-'F']+ as n { INT (Int64.of_string n) } (* Base hexa *)
  | "0b" ['0' '1']+ as n { INT (Int64.of_string n) } (* Binaire *)
  | "0o" ['0'-'7']+ as n { INT (Int64.of_string n) } (* Base octale *)

  (* Littéraux caractères *)
  | '\'' atom '\'' { CHAR (Lexing.lexeme lexbuf).[1] } (* On prend le 2e caractère comme le premier et le troisième c'est le guillemet simple *)

  (* Littéraux chaînes de caractères *)
  | '"' (atom_ss_guil_double | '\'' | '\"')* '"' { STRING (Lexing.lexeme lexbuf) }

  (* Mots-clés *)
  | "type" { TYPE }
  | "extern" { EXTERN }
  | "let" { LET }
  | "fun" { FUN }
  | "and" { AND }
  | "match" { MATCH }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE }
  | "ref" { REF }
  | "while" { WHILE }
  | "do" { DO }
  | "until" { UNTIL }
  | "for" { FOR }
  | "from" { FROM }
  | "to" { TO }

  (* Opérateurs *)
  | '+' { PLUS }
  | '-' { MOINS }
  | '*' { FOIS }
  | '/' { DIV }

  (* Comparaisons *)
  | "&&" { COMP_AND }
  | "||" { COMP_OR }
  | "=?" { EST_EGAL }
  | "<=?" { EST_INF_EGAL }
  | ">=?" { EST_SUP_EGAL }
  | "<?" { EST_INF }
  | ">?" { EST_SUP }

  (* Ponctuation *)
  | '<' { LCHEVRON }
  | '>' { RCHEVRON }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | ',' { VIRGULE }
  | '!' { LECTURE }
  | '=' { EGAL }
  | "->" { FLECHE }
  | "*" { UPLET } (* pour les n-uplets *)
  | ":=" { AFFECT }
  | ':' { ANNOT }
  | '_' { UNIV } (* Le motif universel non liant *)
  | '|' { DISJONCT } (* Pour la disjonction dans les motifs *)
  | '&' { CONJONCT } (* Pour la conjonction dans les motifs *)
  | '|' { BRANCHE } (* Pour les listes de cas *)
  | ';' { SEQ } (* Pour les séquencements *)
  | "let" { LOCADEF } (* Pour les définitions locales *)
  | '{' { LACCOL }
  | '}' { RACCOL }
  | '\\' { BSLASH }

  (* Opérateurs binaires *)

  (* TODO : compléter si ambigüité *)

  (** Lexing error. *)
  | _               { error lexbuf "unexpected character." }

and commentaire nb_com = parse (* On crée une règle auxiliaire pour les commentaires, 
                          quand on rencontre un début de comm. avec {* on ignore jusqu'à
                          tomber sur un *} tt en gérant les comm. imbriqués *)
  | "{*" { commentaire (nb_com + 1) lexbuf } (* Nv. comm. donc imbrication + 1 *)
  | "*}" { if nb_com = 1 then token lexbuf else commentaire (nb_com - 1) lexbuf } (* Fin de comm. donc on remonte d'un niveau (si pas d'imbrication on revient aux règles de base *)
  | newline { next_line_and (commentaire nb_com) lexbuf } (* On ignore les sauts de ligne comme ça peut s'étendre sur plusieurs lignes *)
  | _ { commentaire nb_com lexbuf }