
open Ast_shared
open Ast_c

(*Provided fresh counter in ast_shared*)

let subtype type1 type2 = 
  match type1, type2 with
  | Bool_Type, Bool_Type -> true
  | Int_Type, Int_Type -> true
  | Unknown_Type _, Bool_Type -> true
  | Unknown_Type _, Int_Type -> true
  | Unknown_Type _, Unknown_Type _ -> true
  | _, _ -> false

let var_type env x =
  try List.assoc x env
  with Not_found -> raise (DeclareError ("Unbound variable"))

let rec expr_type env expr = 
  match expr with 
  | Value -> Unknown_Type 0
  | Boolean _ -> Bool_Type
  | Integer _ -> Int_Type
  | VarID x -> var_type env x
  | OpNot x -> 
      let t = expr_type env x in
      if subtype t Bool_Type then 
        Bool_Type
      else
        raise (TypeError "Expected bool")
  | OpBin(op, x, y) ->
      let t1 = expr_type env x in 
      let t2 = expr_type env y in
      match op with 
      | Add | Sub | Mult | Div -> 
          if subtype t1 Int_Type && subtype t2 Int_Type then
            Int_Type
          else
            raise (TypeError "Expected int for operands")
      | Equal | NotEqual ->
          if subtype t1 t2 && subtype t2 t1 then
            Bool_Type
          else 
            raise (TypeError "Operands not same type")
      | Greater | Less | GreaterEqual | LessEqual -> 
          if subtype t1 Int_Type && subtype t2 Int_Type then
            Bool_Type
          else 
            raise (TypeError "Expected int for relations")
      | And | Or ->
          if subtype t1 Bool_Type && subtype t2 Bool_Type then 
            Bool_Type
          else
            raise (TypeError "Operands not bool")

let merge_env env1 env2 = 
  let bind acc (x,t) = 
    match List.assoc_opt x acc with 
    | Some old_t -> 
        if subtype t old_t && subtype old_t t then 
          acc
        else 
          raise (TypeError "branches must be of same type")
    | None -> (x,t) :: acc
  in
  List.fold_left bind env1 env2

let rec stmt_type env stmt = 
  match stmt with
  | NoOp -> env
  | Seq(x, y) -> 
      let env2 = stmt_type env x in
      stmt_type env2 y
  | Print x -> 
      let _ = expr_type env x in 
      env
  | Assign (x, t_orig, expr) ->
      let t_expr = expr_type env expr in 
      if subtype t_expr t_orig || subtype t_orig t_expr then
        (x, t_orig) :: List.remove_assoc x env
      else 
        raise (TypeError "Type mismatch")
  | If (condition, x, y) ->
      let t = expr_type env condition in
      if not (subtype t Bool_Type) then
        raise (TypeError "Condition must be of type boolean");
      let env_x = stmt_type env x in
      let env_y = stmt_type env y in
      merge_env env_x env_y
  | While (condition, body) ->
      let t = expr_type env condition in
      if not (subtype t Bool_Type) then
        raise (TypeError "Condition must be of type boolean");
      let _ = stmt_type env body in 
      env
  | For (x, for_start, for_end, body) -> 
      let t_start = expr_type env for_start in
      let t_end = expr_type env for_end in 
      if not (subtype t_start Int_Type && subtype t_end Int_Type) then 
        raise (TypeError "Bounds must be integers");
      (match List.assoc_opt x env with 
      | Some tp -> 
          if not (subtype tp Int_Type) then 
 		    raise (TypeError "var must be int");
          stmt_type env body
      | None -> 
          let x_env = (x, Int_Type) :: env in 
		  stmt_type x_env body)

let typecheck stmt = 
  match stmt_type [] stmt with
  | _ -> true

