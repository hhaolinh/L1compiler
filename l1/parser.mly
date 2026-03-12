/* File parser.mly */

%{

let get_loc = Parsing.symbol_start_pos 

%}

%token <int> INT
%token ADD SUB MUL DIV SEMICOLON
%token IF THEN ELSE ENDIF
%token TRUE FALSE
%token LPAREN RPAREN
%token EOF
%token OR AND EQ NEQ LE LT GE GT NOT

%left OR
%left AND
%nonassoc EQ NEQ LE LT GE GT
%left ADD SUB
%left MUL DIV
%right NOT
%right UMINUS


%start main
%type <Past.expr> simple_expr 
%type <Past.expr> expr 
%type <Past.expr list> exprlist
%type <Past.expr> main

%%
main:
	exprlist EOF                { Past.Seq(get_loc (), $1) }
;
simple_expr:
| INT                                { Past.Integer (get_loc(), $1) }
| TRUE                         		 { Past.Bool(get_loc(), true) }
| FALSE                        		 { Past.Bool(get_loc(), false) }
| LPAREN expr RPAREN                 { $2 }

expr:
| simple_expr                        {  $1 }
| expr ADD expr                      { Past.Op(get_loc(), $1, Past.ADD, $3) }
| expr SUB expr                      { Past.Op(get_loc(), $1, Past.SUB, $3) }
| expr MUL expr                      { Past.Op(get_loc(), $1, Past.MUL, $3) }
| expr DIV expr                      { Past.Op(get_loc(), $1, Past.DIV, $3) }
| IF expr THEN expr ELSE expr ENDIF	 { Past.If(get_loc(), $2, $4, $6) }
| NOT expr                     		 { Past.UnaryOp(get_loc(), Past.NOT, $2) }
| SUB expr %prec UMINUS        		 { Past.UnaryOp(get_loc(), Past.NEG, $2) }
| expr EQ expr                 		 { Past.Op(get_loc(), $1, Past.EQ,  $3) }
| expr NEQ expr                		 { Past.Op(get_loc(), $1, Past.NEQ, $3) }
| expr LT expr                 		 { Past.Op(get_loc(), $1, Past.LT,  $3) }
| expr LE expr                		 { Past.Op(get_loc(), $1, Past.LE,  $3) }
| expr GT expr                		 { Past.Op(get_loc(), $1, Past.GT,  $3) }
| expr GE expr               		 { Past.Op(get_loc(), $1, Past.GE,  $3) }
| expr AND expr               		 { Past.Op(get_loc(), $1, Past.AND, $3) }
| expr OR expr                		 { Past.Op(get_loc(), $1, Past.OR,  $3) }

exprlist:
|   expr                             { [$1] }
|   expr  SEMICOLON exprlist         { $1 :: $3  }


