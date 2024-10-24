%{ (* -*- tuareg -*- *)

  open HopixAST


%}

%token EOF
%token TYPE EXTERN LET FUN AND MATCH IF THEN ELSE REF WHILE DO UNTIL FOR FROM TO
%token LCHEVRON RCHEVRON LPAREN RPAREN VIRGULE LECTURE EGAL FLECHE AFFECT ANNOT UNIV DISJONCT CONJONCT LACCOL RACCOL LCROCH RCROCH SEQ BSLASH POINT
%token PLUS MOINS FOIS DIV COMP_AND COMP_OR EST_EGAL EST_INF_EGAL EST_SUP_EGAL EST_INF EST_SUP
%token<string> IDENT CONSTR_ID TYPE_VARIABLE STRING
%token<int64> INT
%token<char> CHAR

%start<HopixAST.t> program

%left SEQ

%nonassoc LET FUN

%right FLECHE

%left PLUS MOINS
%left FOIS DIV

%left REF

%left EGAL

%left DISJONCT
%left CONJONCT
%nonassoc ANNOT

%%

program:
  | defs=definitions EOF { defs }
  | error { raise (Failure "Syntax error") }

definitions:
  | def=located(definition) { [def] }
  | def=located(definition) lst=definitions { def :: lst }

definition:
  | TYPE t_con=located(tcon) t_variables=type_variables t_def=type_definition { DefineType (t_con, t_variables, t_def) }
  | EXTERN var_id=located(ident) ANNOT t_scheme=located(type_scheme) { DeclareExtern (var_id, t_scheme) }
  | vdef=vdefinition { DefineValue vdef }

tcon:
  | t_con=IDENT { TCon t_con }
  
type_variables:
  | { [] }
  | LCHEVRON ty_var=located(t_variable) lst=t_vars RCHEVRON { ty_var :: lst }

t_vars:
  | { [] }
  | VIRGULE ty_var=located(t_variable) lst=t_vars { ty_var :: lst }

type_definition:
  | { Abstract }
  | EGAL t_def=tdefinition { t_def }

ident:
  | id = IDENT { Id id }

and_fun_def:
  | { [] }
  | AND fun_def=fun_def lst=and_fun_def { fun_def :: lst }

fun_def:
  | ANNOT t_scheme=located(type_scheme) var_id=located(ident) pattern=located(pattern) EGAL e=located(expr) { (var_id, Some (t_scheme), FunctionDefinition (pattern, e)) }
  | var_id=located(ident) pattern=located(pattern) EGAL e=located(expr) { (var_id, None, FunctionDefinition (pattern, e)) }

tdefinition:
  | opt_bar constr=located(constr_id) ty_lst=opt_paren_types constr_lst=other_constr { DefineSumType ((constr, ty_lst) :: constr_lst) }
  | LACCOL lbl=located(label) ANNOT ty=located(type_) record_lst=other_record RACCOL { DefineRecordType ((lbl, ty) :: record_lst) }

constr_id:
  | constr=CONSTR_ID { KId constr }

label:
  | lbl=IDENT { LId lbl }

opt_bar:
  | { [] }
  | DISJONCT { [] }

opt_paren_types:
  | { [] }
  | LPAREN lst=types RPAREN { lst }

types:
  | t=located(type_) { [t] }
  | t=located(type_) VIRGULE lst=types { t :: lst }

other_constr:
  | { [] }
  | DISJONCT constr=located(constr_id) ty_lst=opt_paren_types constr_lst=other_constr { (constr, ty_lst) :: constr_lst }

other_record:
  | { [] }
  | VIRGULE lbl=located(label) ANNOT ty=located(type_) record_lst=other_record { (lbl, ty) :: record_lst }

type_:
  | type1=located(type_tuple) FLECHE type2=located(type_) { TyArrow (type1, type2) }
  | t=type_tuple { t }

type_tuple:
  | tuple=separated_nonempty_list(FOIS, located(other_type)) { 
    match tuple with 
      | [t] -> Position.value t
      | _ -> TyTuple tuple }

other_type:
  | t_con=IDENT ty_lst=opt_chevr_types { TyCon (TCon t_con, ty_lst) }
  | ty_var=TYPE_VARIABLE { TyVar (TId ty_var) }
  | LPAREN ty=type_ RPAREN { ty }

opt_chevr_types:
  | { [] }
  | LCHEVRON t=types RCHEVRON { t }


type_scheme:
  | ty_var_lst=opt_croch_tvars ty=located(type_) { ForallTy (ty_var_lst, ty) }

opt_croch_tvars:
  | { [] }
  | LCROCH ty_var=located(t_variable) lst=t_vars RCROCH { ty_var :: lst }

t_variable:
  | ty_var=TYPE_VARIABLE { TId ty_var }

/* TODO : à completer/ajuster les 3 regles et adapter le reste du code en conséquence*/
expr_simple: 
  | var_id=v_id lst=opt_chevr { Variable(var_id, lst) }
  | constr=located(constr_id) t_lst=opt_chevr e_lst=opt_parent_expr { Tagged(constr, t_lst, e_lst) }  
  | LPAREN e1=located(expr) VIRGULE e2=located(expr) lst=expr_lst RPAREN { Tuple (e1::e2::lst) }
  | LACCOL lbl=located(label) EGAL e=located(expr) record_lst=other_record_egal RACCOL t_lst=opt_chevr{ Record ((lbl, e) :: record_lst, t_lst) }
  | e=located(expr) POINT lbl=located(label) t_lst=opt_chevr { Field (e, lbl, t_lst) }
  | BSLASH pattern=located(pattern) FLECHE expr=located(expr) { Fun (FunctionDefinition (pattern, expr)) }
  | apply_binop=located(apply_binop) e2=located(expr) { Apply (apply_binop, e2) }
  | MATCH LPAREN expr=located(expr) RPAREN LACCOL branches=branches RACCOL { Case (expr, branches) }
  | IF LPAREN e1=located(expr) RPAREN THEN LACCOL e2=located(expr) RACCOL opt_else=opt_else { IfThenElse (e1, e2, opt_else) }
  | REF expr=located(expr) { Ref expr }
  | LECTURE expr=located(expr) { Read expr }
  | e1=located(expr_app) AFFECT e2=located(expr) { Assign (e1, e2) }
  | WHILE LPAREN e1=located(expr) RPAREN LACCOL e2=located(expr) RACCOL { While (e1, e2) }
  | DO LACCOL e1=located(expr) RACCOL UNTIL LPAREN e2=located(expr) RPAREN { While (e2, e1) }
  | FOR var_id=located(ident) FROM LPAREN e1=located(expr) RPAREN TO LPAREN e2=located(expr) RPAREN LACCOL e3=located(expr) RACCOL { For (var_id, e1, e2, e3) }
  | LPAREN expr=expr RPAREN { expr }
  | LPAREN expr=located(expr) ANNOT ty=located(type_) RPAREN { TypeAnnotation (expr, ty) }

expr: 
  | lit=located(literal) { Literal lit }
  | LPAREN RPAREN { Tuple [] }
  | e=expr_app {e}

expr_app: 
  | vdef=vdefinition SEQ expr=located(expr) { Define (vdef, expr) }
  | apply=located(appl) SEQ e=located(expr) { Sequence [apply; e] }
  | apply=appl { apply }
  | e=expr_simple {e}

appl:
  | e1=located(expr) e2=located(expr) { Apply (e1, e2) }

/*
expr:
  | lit=located(literal) { Literal lit }
  | LPAREN RPAREN { Tuple [] }
  | var_id=v_id lst=opt_chevr { Variable(var_id, lst) }
  | constr=located(constr_id) t_lst=opt_chevr e_lst=opt_parent_expr { Tagged(constr, t_lst, e_lst) }  
  | LPAREN e1=located(expr) VIRGULE e2=located(expr) lst=expr_lst RPAREN { Tuple (e1::e2::lst) }
  | LACCOL lbl=located(label) EGAL e=located(expr) record_lst=other_record_egal RACCOL t_lst=opt_chevr{ Record ((lbl, e) :: record_lst, t_lst) }
  | e=located(expr) POINT lbl=located(label) t_lst=opt_chevr { Field (e, lbl, t_lst) }
  | BSLASH pattern=located(pattern) FLECHE expr=located(expr) { Fun (FunctionDefinition (pattern, expr)) }
  | e1=located(expr) e2=located(expr) { Apply (e1, e2) }
  | apply_binop=located(apply_binop) e2=located(expr) { Apply (apply_binop, e2) }
  | MATCH LPAREN expr=located(expr) RPAREN LACCOL branches=branches RACCOL { Case (expr, branches) }
  | IF LPAREN e1=located(expr) RPAREN THEN LACCOL e2=located(expr) RACCOL opt_else=opt_else { IfThenElse (e1, e2, opt_else) }
  | REF expr=located(expr) { Ref expr }
  | e1=located(expr) AFFECT e2=located(expr) { Assign (e1, e2) }
  | LECTURE expr=located(expr) { Read expr }
  | WHILE LPAREN e1=located(expr) RPAREN LACCOL e2=located(expr) RACCOL { While (e1, e2) }
  | DO LACCOL e1=located(expr) RACCOL UNTIL LPAREN e2=located(expr) RPAREN { While (e2, e1) }
  | FOR var_id=located(ident) FROM LPAREN e1=located(expr) RPAREN TO LPAREN e2=located(expr) RPAREN LACCOL e3=located(expr) RACCOL { For (var_id, e1, e2, e3) }
  | LPAREN expr=expr RPAREN { expr }
  | LPAREN expr=located(expr) ANNOT ty=located(type_) RPAREN { TypeAnnotation (expr, ty) }
  | e1=located(expr) SEQ e2=located(expr) { Sequence [e1; e2] }
  | vdef=vdefinition SEQ expr=located(expr) { Define (vdef, expr) }*/

vdefinition:
  | LET var_id=located(ident) EGAL e=located(expr) { SimpleValue (var_id, None, e) }
  | LET var_id=located(ident) ANNOT t_scheme=located(type_scheme) EGAL e=located(expr) { SimpleValue (var_id, Some (t_scheme), e) }
  | FUN fun_def=fun_def lst=and_fun_def { RecFunctions(fun_def :: lst) }

%inline apply_binop:
  | expr=located(expr) variable_op=located(variable_op) { Apply (variable_op, expr) }

%inline variable_op:
  | ident_op=located(ident_op) { Variable (ident_op, None) }

%inline ident_op:
  | op=binop { Id op }

v_id:
  | var_id=located(ident) { var_id }

opt_chevr:
  | {None}
  | LCHEVRON lst=opt_types RCHEVRON {Some (lst)}

opt_types:
  | { [] }
  | t_lst=types { t_lst }

opt_parent_expr:
  | { [] }
  | LPAREN e=located(expr) lst=expr_lst RPAREN { e :: lst }

expr_lst:
  | { [] }
  | VIRGULE expr=located(expr) lst=expr_lst { expr::lst }

opt_else:
  | lit_else=located(litt_else) { lit_else }
  | ELSE LACCOL expr=located(expr) RACCOL { expr }

litt_else:
  | { Tuple [] }

other_record_egal:
  | { [] }
  | VIRGULE lbl=located(label) EGAL expr=located(expr) record_lst=other_record_egal { (lbl, expr) :: record_lst }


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

opt_bar_branch:
  | { [] }
  | DISJONCT { [] }

branches:
  | opt_bar_branch branche=located(branch) lst=branch_lst { branche :: lst }

branch_lst:
  | { [] }
  | DISJONCT branche=located(branch) lst=branch_lst { branche :: lst }

branch:
  | pattern=located(pattern) FLECHE expr=located(expr) { Branch (pattern, expr) }

pattern:
  | var_id=located(ident) { PVariable var_id }
  | UNIV { PWildcard }
  | LPAREN RPAREN { PTuple [] }
  | LPAREN pattern=located(pattern) lst=pattern_lst RPAREN { PTuple (pattern :: lst) }
  | pattern=located(pattern) ANNOT ty=located(type_) { PTypeAnnotation (pattern, ty) }
  | constr=located(constr_id) t_lst=opt_chevr e_lst=opt_parent_pattern { PTaggedValue (constr, t_lst, e_lst) }
  | LACCOL lbl=located(label) EGAL pattern=located(pattern) record_lst=other_record_pattern RACCOL t_lst=opt_chevr { PRecord ((lbl, pattern) :: record_lst, t_lst) }
  | lit=located(literal) { PLiteral lit }
  | p1=located(pattern) DISJONCT p2=located(pattern) { POr [p1; p2] }
  | p1=located(pattern) CONJONCT p2=located(pattern) { PAnd [p1; p2] }
  | LPAREN p=pattern RPAREN { p }

literal:
  | entier=INT { LInt entier }
  | ch=CHAR { LChar ch }
  | str=STRING { LString str }

opt_parent_pattern:
  | { [] }
  | LPAREN p=located(pattern) lst=pattern_lst RPAREN { p :: lst }

pattern_lst:
  | { [] }
  | VIRGULE pattern=located(pattern) lst=pattern_lst { pattern :: lst }

other_record_pattern:
 | { [] }
 | VIRGULE lbl=located(label) EGAL pattern=located(pattern) record_lst=other_record_pattern { (lbl, pattern) :: record_lst }

%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}