%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token EOF
%token TYPE EXTERN LET FUN AND MATCH IF THEN ELSE REF WHILE DO UNTIL FOR FROM TO
%token LCHEVRON RCHEVRON LPAREN RPAREN VIRGULE LECTURE EGAL FLECHE UPLET AFFECT ANNOT UNIV DISJONCT CONJONCT BRANCHE
%token PLUS MOINS FOIS DIV MOD COMP_AND COMP_OR EST_EGAL EST_INF_EGAL EST_SUP_EGAL EST_INF EST_SUP
%token<string> VAR_ID CONSTR_ID LABEL_ID TYPE_CON TYPE_VARIABLE STRING
%token<int64> INT
%token<char> CHAR

%start<HopixAST.t> program

%%

program: EOF
{
   []
}

%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
