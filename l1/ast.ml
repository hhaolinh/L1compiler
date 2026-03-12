type var = string 

type oper = 
  | ADD | MUL | DIV | SUB
  | EQ | NEQ | LE | LT | GE | GT
  | AND | OR

type unary_oper = NEG | NOT

type expr = 
       | Integer of int
       | Bool of bool
       | UnaryOp of unary_oper * expr
       | Op of expr * oper * expr
       | If of expr * expr * expr
       | Seq of (expr list)

and lambda = var * expr 


open Format

let pp_uop = function 
  | NEG -> "-" 
  | NOT -> "NOT"

let pp_bop = function 
  | ADD -> "+" 
  | MUL -> "*" 
  | DIV -> "/" 
  | SUB -> "-" 
  | EQ  -> "="
  | NEQ -> "<>"
  | LE  -> "<="
  | LT  -> "<"
  | GE  -> ">="
  | GT  -> ">"
  | AND -> "AND"
  | OR  -> "OR"

let string_of_oper = pp_bop 
let string_of_unary_oper = pp_uop 

let fstring ppf s = fprintf ppf "%s" s

let pp_unary ppf t = fstring ppf (pp_uop t) 
let pp_binary ppf t = fstring ppf (pp_bop t) 

let rec pp_expr ppf = function 
    | Integer n        -> fstring ppf (string_of_int n)
    | Bool b           -> fstring ppf (string_of_bool b)
    | UnaryOp(op, e)   -> fprintf ppf "%a(%a)" pp_unary op pp_expr e 
    | Op(e1, op, e2)   -> fprintf ppf "(%a %a %a)" pp_expr e1 pp_binary op pp_expr e2 
    | If(e1, e2, e3)   -> fprintf ppf "IF %a THEN %a ELSE %a" pp_expr e1 pp_expr e2 pp_expr e3
    | Seq el           -> fprintf ppf "begin %a end" pp_expr_list el 
	
and pp_expr_list ppf = function 
  | [] -> () 
  | [e] -> pp_expr ppf e 
  | e :: rest -> fprintf ppf "%a; %a" pp_expr e pp_expr_list rest 

let print_expr e = 
    let _ = pp_expr std_formatter e
    in print_flush () 

let eprint_expr e = 
    let _ = pp_expr err_formatter e
    in pp_print_flush err_formatter () 

let string_of_uop = function 
  | NEG -> "NEG" 
  | NOT -> "NOT"

let string_of_bop = function 
  | ADD -> "ADD" 
  | MUL -> "MUL" 
  | DIV -> "DIV" 
  | SUB -> "SUB" 
  | EQ  -> "EQ"
  | NEQ -> "NEQ"
  | LE  -> "LE"
  | LT  -> "LT"
  | GE  -> "GE"
  | GT  -> "GT"
  | AND -> "AND"
  | OR  -> "OR"

let mk_con con l = 
    let rec aux carry = function 
      | [] -> carry ^ ")"
      | [s] -> carry ^ s ^ ")"
      | s::rest -> aux (carry ^ s ^ ", ") rest 
    in aux (con ^ "(") l 

let rec string_of_expr = function 
    | Integer n        -> mk_con "Integer" [string_of_int n] 
    | Bool b           -> mk_con "Bool" [string_of_bool b]
    | UnaryOp(op, e)   -> mk_con "UnaryOp" [string_of_uop op; string_of_expr e]
    | Op(e1, op, e2)   -> mk_con "Op" [string_of_expr e1; string_of_bop op; string_of_expr e2]
    | If(e1, e2, e3)   -> mk_con "If" [string_of_expr e1; string_of_expr e2; string_of_expr e3]
    | Seq el           -> mk_con "Seq" [string_of_expr_list el] 

and string_of_expr_list = function 
  | [] -> "" 
  | [e] -> string_of_expr e 
  | e :: rest -> (string_of_expr e) ^ "; " ^ (string_of_expr_list rest)