(*   translate_expr : Past.expr -> Ast.expr 
     
	 Lifted and amended from the original Slang interpreter

*) 

(*   translate_expr : Past.expr -> Ast.expr *)

let translate_uop = function 
  | Past.NEG -> Ast.NEG 
  | Past.NOT -> Ast.NOT

let translate_bop = function 
  | Past.ADD -> Ast.ADD 
  | Past.MUL -> Ast.MUL
  | Past.DIV -> Ast.DIV
  | Past.SUB -> Ast.SUB
  | Past.EQ  -> Ast.EQ
  | Past.NEQ -> Ast.NEQ
  | Past.LE  -> Ast.LE
  | Past.LT  -> Ast.LT
  | Past.GE  -> Ast.GE
  | Past.GT  -> Ast.GT
  | Past.AND -> Ast.AND
  | Past.OR  -> Ast.OR

let rec translate_expr = function 
    | Past.Integer(_, n)      -> Ast.Integer n
    | Past.Bool(_, b)         -> Ast.Bool b
    | Past.UnaryOp(_, op, e)  -> Ast.UnaryOp(translate_uop op, translate_expr e)
    | Past.Op(_, e1, op, e2)  -> Ast.Op(translate_expr e1, translate_bop op, translate_expr e2)
    | Past.If(_, e1, e2, e3)  -> Ast.If(translate_expr e1, translate_expr e2, translate_expr e3)
    | Past.Seq(_, el)         -> Ast.Seq(List.map translate_expr el)