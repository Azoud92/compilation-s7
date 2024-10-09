%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token EOF
%token TYPE EXTERN LET FUN AND MATCH IF THEN ELSE REF WHILE DO UNTIL FOR FROM TO
%token LCHEVRON RCHEVRON LPAREN RPAREN VIRGULE LECTURE EGAL FLECHE UPLET AFFECT ANNOT UNIV DISJONCT CONJONCT BRANCHE SEQ LOCADEF LACCOL RACCOL BSLASH
%token PLUS MOINS FOIS DIV COMP_AND COMP_OR EST_EGAL EST_INF_EGAL EST_SUP_EGAL EST_INF EST_SUP
%token<string> VAR_ID CONSTR_ID LABEL_ID TYPE_CON TYPE_VARIABLE STRING
%token<int64> INT
%token<char> CHAR

%start<HopixAST.t> program

%%

program: EOF
{
   []
}

expr:
  | entier=located(INT) { located(Literal (LInt entier)) }
  | ch=located(CHAR) { located(Literal (LChar ch)) }
  | str=located(STRING) { located(Literal (LString str)) }
  | (* | var_id [ < [ type { , type } ] > ] *)
  | (* | constr_id [ < [ type { , type } ] > ] [ ( expr { , expr } ) ] *)
  | LPAREN RPAREN { Tuple [] }
  | LPAREN e1=located(expr) VIRGULE e2=located(expr) lst=expr_lst RPAREN { Tuple (e1::e2::lst) }
  | (* | { label_id = expr { , label_id = expr } } [ < [ type { , type } ] > ] *)
  | (* | expr . label_id [ < [ type { , type } ] > ] *)
  | e1=located(expr) SEQ e2=located(expr) { Sequence [e1; e2] }
  | vdefinition=vdefinition DEFLOCA expr=located(expr) { Define (vdefinition, expr) }
  | BSLASH pattern=located(pattern) FLECHE expr=located(expr) { Fun (FunctionDefinition (pattern, expr)) }
  | e1=located(expr) e2=located(expr) { Apply (e1, e2) }
  | e1=located(expr) op=located(binop) e2=located(expr) { (* à faire *) }
  | MATCH LPAREN expr=located(expr) RPAREN LACCOL branches=branches RACCOL { Case (expr, branches) }
  | IF LPAREN e1=located(expr) RPAREN THEN LACCOL e2=located(expr) RACCOL opt_else=opt_else { IfThenElse (e1, e2, opt_else) }
  | REF expr=located(expr) { Ref expr }
  | e1=located(expr) AFFECT e2=located(expr) { Assign (e1, e2) }
  | LECTURE expr=located(expr) { Read expr }
  | WHILE LPAREN e1=located(expr) RPAREN LACCOL e2=located(expr) RACCOL { While (e1, e2) }
  | DO LACCOL e1=located(expr) RACCOL UNTIL LPAREN e2=located(expr) RPAREN { While (e2, e1) }
  | FOR var_id=located(VAR_ID) FROM LPAREN e1=located(expr) RPAREN TO LPAREN e2=located(expr) RPAREN LACCOL e3=located(expr) RACCOL { For (var_id, e1, e2, e3) }
  | LPAREN expr=located(expr) RPAREN { expr }
  | LPAREN expr=located(expr) ANNOT ty=located(type) RPAREN { TypeAnnotation (expr, ty) }

expr_lst:
  | { [] }
  | VIRGULE expr=located(expr) lst=expr_lst { expr::lst }

opt_else:
  | { located(Literal (LInt 0)) }
  | ELSE LACCOL expr=located(expr) RACCOL { expr }

%inline binop:
  | PLUS { "`+`" }
  | MOINS { "`-`" }
  | FOIS { "`*`" }
  | DIV { "`/`" }
  | COMP_AND { "`&&`" }
  | COMP_OR { "`||`" }
  | EST_EGAL { "`=?`" }
  | EST_INF_EGAL { "`<=?`" }
  | EST_SUP_EGAL { "`>=?`" }
  | EST_INF { "`<?`" }
  | EST_SUP { "`>?`" }

branches:
  | opt_bar branche=located(branch) lst=branch_lst { branche::lst }

branch_lst:
  | { [] }
  | BRANCHE branche=located(branch) lst=branch_lst { branche::lst }

branch;
  | pattern=located(pattern) FLECHE expr=located(expr) { Branch (pattern, expr) }

pattern:
  | var_id=located(VAR_ID) { PVariable var_id }
  | UNIV { PWildcard }
  | LPAREN RPAREN { PTuple [] }
  | LPAREN pattern=located(pattern) lst=pattern_lst RPAREN { PTuple (pattern::lst) }
  | pattern=located(pattern) ANNOT ty=located(type) { PTypeAnnotation (pattern, ty) }
  | entier=located(INT) { located(PLiteral (LInt entier)) }
  | ch=located(CHAR) { located(PLiteral (LChar ch)) }
  | str=located(STRING) { located(PLiteral (LString str)) }
  | (* | constr_id [ < [ type { , type } ] > ] [ ( pattern { , pattern } ) *)
  | (* { label_id = pattern { , label_id = pattern } } [ < [ type { , type } ] > ] *)
  | p1=located(pattern) DISJONCT p2=located(pattern) { POr [p1; p2] }
  | p1=located(pattern) CONJONCT p2=located(pattern) { PAnd [p1; p2] }

pattern_lst:
  | { [] }
  | VIRGULE pattern=located(pattern) lst=pattern_lst { pattern::lst }

%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
