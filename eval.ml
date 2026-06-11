open MicroCamlTypes
open Utils

exception TypeError of string
exception DeclareError of string
exception DivByZeroError 

(* Provided functions
  Helpful for creating an environment. You can do this with references 
  (not taught) or without. 
  You do not have to use these and you can modify them if you want. 
  If you do not use references, you will need the following data type:
*)
type values = MicroCamlTypes.value

(* Adds mapping [x:v] to environment [env] *)
let ref_extend env x v = (x, ref v)::env

let extend env x v = (x,v)::env

(* Returns [v] if [x:v] is a mapping in [env]; uses the
   most recent if multiple mappings for [x] are present *)
let rec ref_lookup env x =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value)::t -> if x = var then !value else ref_lookup t x

let rec lookup env x = 
  match env with
  [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value)::t -> if x = var then value else lookup t x

(* Creates a placeholder mapping for [x] in [env]; needed
   for handling recursive definitions *)
let ref_extend_tmp env x = (x, ref (Int 0))::env

(* Updates the (most recent) mapping in [env] for [x] to [v] *)
let rec ref_update env x v =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value)::t -> if x = var then (value := v) else ref_update t x v
        
(* Removes the most recent variable,value binding from the environment *)
let rec remove env x = match env with
  [] -> []
  | (var,value)::t -> if x = var then t else (var,value)::(remove t x)

(* Part 1: Evaluating expressions *)

(* Evaluates MicroCaml expression [e] in environment [env],
   returning a value, or throwing an exception on error *)
let rec eval_expr env e =
  match e with
  | Value v -> v
  | ID id -> ref_lookup env id
  | Fun (var, body) -> Closure (env, var, body)
  | Not expr ->
      let res = eval_expr env expr in
      (match res with
       | Bool b -> Bool (not b)
       | _ -> raise (TypeError "Expected boolean for 'not' expression"))
  | Binop (op, lhs, rhs) ->
      let lhs_res = eval_expr env lhs in
      let rhs_res = eval_expr env rhs in
      (match op, lhs_res, rhs_res with
       | Add, Int l, Int r -> Int (l + r)
       | Sub, Int l, Int r -> Int (l - r)
       | Mult, Int l, Int r -> Int (l * r)
       | Div, Int l, Int r ->
           if r = 0 then raise DivByZeroError else Int (l / r)
       | Equal, Int l, Int r -> Bool (l = r)
       | NotEqual, Int l, Int r -> Bool (l <> r)
       | Concat, String l, String r -> String (l ^ r)
       | And, Bool l, Bool r -> Bool (l && r)
       | Or, Bool l, Bool r -> Bool (l || r)
       | _ -> raise (TypeError "Invalid types for binary operation"))
  | If (cond, then_expr, else_expr) ->
      let cond_res = eval_expr env cond in
      (match cond_res with
       | Bool b -> if b then eval_expr env then_expr else eval_expr env else_expr
       | _ -> raise (TypeError "Expected boolean for 'if' condition"))
  | FunctionCall (func, arg) ->
      let func_res = eval_expr env func in
      let arg_res = eval_expr env arg in
      (match func_res with
       | Closure (closure_env, var, body) ->
           let new_env = ref_extend closure_env var arg_res in
           eval_expr new_env body
       | _ -> raise (TypeError "Expected a function for function call"))
  | Let (var, is_rec, expr1, expr2) ->
      let expr1_value = eval_expr env expr1 in
      let env' =
        if is_rec then
          (match expr1_value with
           | Closure (closure_env, closure_var, body) ->
               let tmp_env = ref_extend_tmp env var in
               let updated_closure = Closure (tmp_env, closure_var, body) in
               ref_update tmp_env var updated_closure;
               tmp_env
           | _ -> raise (TypeError "Expected a function for recursive let binding"))
        else
          ref_extend env var expr1_value
      in
      eval_expr env' expr2

(* Part 2: Evaluating mutop directive *)

(* Evaluates MicroCaml mutop directive [m] in environment [env],
   returning a possibly updated environment paired with
   a value option; throws an exception on error *)
let eval_mutop env m =
  match m with
  | Def (var, e) ->
      let value = eval_expr env e in
      let new_env = ref_extend env var value in
      (new_env, Some value)
  | Expr e ->
      let value = eval_expr env e in
      (env, Some value)
  | NoOp ->
      (env, None)
