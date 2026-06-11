open MicroCamlTypes
open Utils
open TokenTypes

(* Provided functions - DO NOT MODIFY *)

(* Matches the next token in the list, throwing an error if it doesn't match the given token *)
let match_token (toks: token list) (tok: token) =
  match toks with
  | [] -> raise (InvalidInputException(string_of_token tok))
  | h::t when h = tok -> t
  | h::_ -> raise (InvalidInputException(
      Printf.sprintf "Expected %s from input %s, got %s"
        (string_of_token tok)
        (string_of_list string_of_token toks)
        (string_of_token h)))

(* Matches a sequence of tokens given as the second list in the order in which they appear, throwing an error if they don't match *)
let match_many (toks: token list) (to_match: token list) =
  List.fold_left match_token toks to_match

(* Return the next token in the token list as an option *)
let lookahead (toks: token list) = 
  match toks with
  | [] -> None
  | h::t -> Some h

(* Return the token at the nth index in the token list as an option*)
let rec lookahead_many (toks: token list) (n: int) = 
  match toks, n with
  | h::_, 0 -> Some h
  | _::t, n when n > 0 -> lookahead_many t (n-1)
  | _ -> None

(* Part 2: Parsing expressions *)
let rec parse_expr toks =
  match lookahead toks with
  | Some Tok_Let -> parse_let_expr toks
  | Some Tok_If -> parse_if_expr toks
  | Some Tok_Fun -> parse_fun_expr toks
  | _ -> parse_or_expr toks


and parse_let_expr toks =
  let toks = match_token toks Tok_Let in
  let is_rec = lookahead toks = Some Tok_Rec in
  let toks = if is_rec then match_token toks Tok_Rec else toks in
  match lookahead toks with
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      let toks = match_token toks Tok_Equal in
      let (toks, expr1) = parse_expr toks in
      let toks = match_token toks Tok_In in
      let (toks, expr2) = parse_expr toks in
      (toks, Let (id, is_rec, expr1, expr2))
  | _ -> raise (InvalidInputException "Expected identifier in let expression")


and parse_if_expr toks =
  let toks = match_token toks Tok_If in
  let (toks, cond) = parse_expr toks in
  let toks = match_token toks Tok_Then in
  let (toks, then_expr) = parse_expr toks in
  let toks = match_token toks Tok_Else in
  let (toks, else_expr) = parse_expr toks in
  (toks, If (cond, then_expr, else_expr))


and parse_fun_expr toks =
  let toks = match_token toks Tok_Fun in
  match lookahead toks with
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      let toks = match_token toks Tok_Arrow in
      let (toks, body) = parse_expr toks in
      (toks, Fun (id, body))
  | _ -> raise (InvalidInputException "Expected identifier in fun expression")


and parse_or_expr toks =
  let (toks, lhs) = parse_and_expr toks in
  match lookahead toks with
  | Some Tok_Or ->
      let toks = match_token toks Tok_Or in
      let (toks, rhs) = parse_or_expr toks in
      (toks, Binop (Or, lhs, rhs))
  | _ -> (toks, lhs)


and parse_and_expr toks =
  let (toks, lhs) = parse_equality_expr toks in
  match lookahead toks with
  | Some Tok_And ->
      let toks = match_token toks Tok_And in
      let (toks, rhs) = parse_and_expr toks in
      (toks, Binop (And, lhs, rhs))
  | _ -> (toks, lhs)


and parse_equality_expr toks =
  let (toks, lhs) = parse_relational_expr toks in
  match lookahead toks with
  | Some Tok_Equal ->
      let toks = match_token toks Tok_Equal in
      let (toks, rhs) = parse_equality_expr toks in
      (toks, Binop (Equal, lhs, rhs))
  | Some Tok_NotEqual ->
      let toks = match_token toks Tok_NotEqual in
      let (toks, rhs) = parse_equality_expr toks in
      (toks, Binop (NotEqual, lhs, rhs))
  | _ -> (toks, lhs)


and parse_relational_expr toks =
  let (toks, lhs) = parse_additive_expr toks in
  match lookahead toks with
  | Some Tok_Less ->
      let toks = match_token toks Tok_Less in
      let (toks, rhs) = parse_relational_expr toks in
      (toks, Binop (Less, lhs, rhs))
  | Some Tok_Greater ->
      let toks = match_token toks Tok_Greater in
      let (toks, rhs) = parse_relational_expr toks in
      (toks, Binop (Greater, lhs, rhs))
  | Some Tok_LessEqual ->
      let toks = match_token toks Tok_LessEqual in
      let (toks, rhs) = parse_relational_expr toks in
      (toks, Binop (LessEqual, lhs, rhs))
  | Some Tok_GreaterEqual ->
      let toks = match_token toks Tok_GreaterEqual in
      let (toks, rhs) = parse_relational_expr toks in
      (toks, Binop (GreaterEqual, lhs, rhs))
  | _ -> (toks, lhs)


and parse_additive_expr toks =
  let (toks, lhs) = parse_multiplicative_expr toks in
  match lookahead toks with
  | Some Tok_Add ->
      let toks = match_token toks Tok_Add in
      let (toks, rhs) = parse_additive_expr toks in
      (toks, Binop (Add, lhs, rhs))
  | Some Tok_Sub ->
      let toks = match_token toks Tok_Sub in
      let (toks, rhs) = parse_additive_expr toks in
      (toks, Binop (Sub, lhs, rhs))
  | _ -> (toks, lhs)


and parse_multiplicative_expr toks =
  let (toks, lhs) = parse_concat_expr toks in
  match lookahead toks with
  | Some Tok_Mult ->
      let toks = match_token toks Tok_Mult in
      let (toks, rhs) = parse_multiplicative_expr toks in
      (toks, Binop (Mult, lhs, rhs))
  | Some Tok_Div ->
      let toks = match_token toks Tok_Div in
      let (toks, rhs) = parse_multiplicative_expr toks in
      (toks, Binop (Div, lhs, rhs))
  | _ -> (toks, lhs)


and parse_concat_expr toks =
  let (toks, lhs) = parse_unary_expr toks in
  match lookahead toks with
  | Some Tok_Concat ->
      let toks = match_token toks Tok_Concat in
      let (toks, rhs) = parse_concat_expr toks in
      (toks, Binop (Concat, lhs, rhs))
  | _ -> (toks, lhs)


and parse_unary_expr toks =
  match lookahead toks with
  | Some Tok_Not ->
      let toks = match_token toks Tok_Not in
      let (toks, expr) = parse_unary_expr toks in
      (toks, Not expr)
  | _ -> parse_function_call_expr toks


and parse_function_call_expr toks =
  let (toks, lhs) = parse_primary_expr toks in
  match lookahead toks with
  | Some Tok_LParen | Some (Tok_Int _) | Some (Tok_Bool _) | Some (Tok_String _) | Some (Tok_ID _) ->
      let (toks, rhs) = parse_primary_expr toks in
      (toks, FunctionCall (lhs, rhs))
  | _ -> (toks, lhs)


and parse_primary_expr toks =
  match lookahead toks with
  | Some (Tok_Int i) ->
      let toks = match_token toks (Tok_Int i) in
      (toks, Value (Int i))
  | Some (Tok_Bool b) ->
      let toks = match_token toks (Tok_Bool b) in
      (toks, Value (Bool b))
  | Some (Tok_String s) ->
      let toks = match_token toks (Tok_String s) in
      (toks, Value (String s))
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      (toks, ID id)
  | Some Tok_LParen ->
      let toks = match_token toks Tok_LParen in
      let (toks, expr) = parse_expr toks in
      let toks = match_token toks Tok_RParen in
      (toks, expr)
  | _ -> raise (InvalidInputException "Expected primary expression")



(* Part 3: Parsing mutop *)

let rec parse_mutop toks =
  match toks with
  | Tok_DoubleSemi :: rest -> (rest, NoOp)
  | Tok_Def :: Tok_ID var_name :: Tok_Equal :: rest ->
    let (rest_after_expr, expr) = parse_expr rest in
    begin
      match rest_after_expr with
      | Tok_DoubleSemi :: rest -> (rest, Def (var_name, expr))
      | _ -> raise (InvalidInputException "Expected ';;' after expression")
    end
  | _ ->
    let (rest_after_expr, expr) = parse_expr toks in
    begin
      match rest_after_expr with
      | Tok_DoubleSemi :: rest -> (rest, Expr expr)
      | _ -> raise (InvalidInputException "Expected ';;' after expression")
    end
