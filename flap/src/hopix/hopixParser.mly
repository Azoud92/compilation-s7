%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token EOF
%token TYPE EXTERN LET FUN AND MATCH IF THEN ELSE REF WHILE DO UNTIL FOR FROM TO
%token LCHEVRON RCHEVRON LPAREN RPAREN VIRGULE LECTURE EGAL FLECHE UPLET AFFECT ANNOT UNIV DISJONCT CONJONCT BRANCHE LACC RACC LCROCH RCROCH
%token PLUS MOINS FOIS DIV MOD COMP_AND COMP_OR EST_EGAL EST_INF_EGAL EST_SUP_EGAL EST_INF EST_SUP
%token<string> VAR_ID CONSTR_ID LABEL_ID TYPE_CON TYPE_VARIABLE STRING
%token<int64> INT
%token<char> CHAR

%start<HopixAST.t> program

%%

program:
  | defs=definitions EOF { defs }

definitions:
  | def=definition { [def] }
  | def=definition lst=definitions { def :: lst }

definition:
  | TYPE t_con=located(TYPE_CON) t_variables=located(type_variables) t_def=type_definition { DefineType (t_con, t_variables, t_def) }
  | EXTERN var_id=located(VAR_ID) ANNOT t_scheme=located(type_scheme) { DeclareExtern (var_id, t_scheme) }
  | vdef=vdefinition { DefineValue vdef }
  
type_variables:
  | { [] }
  | LCHEVRON t_variables=TYPE_VARIABLE lst=t_vars RCHEVRON { TId (t_variables) :: lst }

t_vars:
  | { [] }
  | VIRGULE t_variables=TYPE_VARIABLE lst=t_vars { TId (t_variables) :: lst }

type_definition:
  | { Abstract }
  | EGAL t_def=tdefinition { t_def }

vdefinition:
  | LET var_id=located(VAR_ID) EGAL e=located(expr) { SimpleValue (var_id, None, e) }
  | LET var_id=located(VAR_ID) ANNOT t_scheme=located(type_scheme) EGAL e=located(expr) { SimpleValue (var_id, Some (t_scheme), e) }
  | FUN fun_def=fun_def lst=and_fun_def { RecFunctions(fun_def :: lst) }

and_fun_def:
  | { [] }
  | AND fun_def=fun_def lst=and_fun_def { fun_def :: lst }

fun_def:
  | ANNOT t_scheme=located(type_scheme) var_id=located(VAR_ID) pattern=located(pattern) EGAL e=located(expr) { [var_id, Some (t_scheme), FunctionDefinition (pattern, e)] }
  | var_id=located(VAR_ID) pattern=located(pattern) EGAL e=located(expr) { [var_id, None, FunctionDefinition (pattern, e)] }

tdefinition:
  | opt_bar constr=CONSTR_ID ty_lst=opt_paren_types constr_lst=other_constr { DefineSumType (located(KId constr), ty_lst) :: constr_lst }
  | LACC label=LABEL_ID ANNOT ty=located(type_) record_lst=other_record RACC { DefineRecordType (located (LId label), ty) :: record_lst }

opt_bar:
  | { [] }
  | DISJONCT { [] }

opt_paren_types:
  | { [] }
  | LPAREN lst=types RPAREN { lst }

types:
  | t=located(type_) { [t] }
  | t=type_ VIRGULE lst=types { t :: lst }

other_constr:
  | { [] }
  | DISJONCT constr=CONSTR_ID ty_lst=opt_paren_types constr_lst=other_constr { (located(KId constr), ty_lst) :: constr_lst }

other_record:
  | { [] }
  | VIRGULE label=LABEL_ID ANNOT ty=located(type_) record_lst=other_record { (located (LId label), ty) :: record_lst }

type_:
  | t_con=TYPE_CON ty_lst=opt_chevr_types { TyCon (TCon t_con, ty_lst) }
  | type1=located(type_) FLECHE type2=located(type_) { TyArrow (type1, type2) }
  | type1=located(type_) UPLET type2=located(type_) lst=opt_uplets  { TyTuple (type1 :: type2 :: lst) }
  | ty_var=TYPE_VARIABLE { TyVar (TId (ty_var)) }
  | LPAREN ty=type_ RPAREN { ty }

opt_chevr_types:
  | { [] }
  | LCHEVRON t=types RCHEVRON { t }

opt_uplets:
  | { [] }
  | UPLET ty=located(type_) lst=opt_uplets { ty :: lst }

type_scheme:
  | ty_var_lst=opt_croch_tvars ty=located(type_) { ForallTy (ty_var_lst, ty) }

opt_croch_tvars:
  | { [] }
  | LCROCH ty_var=TYPE_VARIABLE lst=t_vars RCROCH { TId (ty_var) :: lst }



%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
