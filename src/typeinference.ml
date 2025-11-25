open Ast_shared
open Ast_o

(*Provided fresh counter in ast_shared*)

let rec to_sub constr = 
  match constr with 
  | (tp1, tp2) :: xt -> 
      let xs = to_sub xt in 
      (match (tp1, tp2) with 
      | TTick n, ty | ty, TTick n -> (n, ty) :: xs
      | _ -> xs)
  | [] -> []

let rec sub_type sub tp = 
  match tp with 
  | TInt | TBool -> tp
  | TTick n -> 
      (match List.assoc_opt n sub with 
        | Some t -> t
        | None -> tp)
  | TArrow (x,y) -> 
      TArrow (sub_type sub x, sub_type sub y)
  | TRec fields -> 
      TRec (List.map (fun (label, t) -> (label, sub_type sub t)) fields)   
  | TScheme _ -> tp

let substitute constr tyT = 
  let sub = to_sub constr in 
  sub_type sub tyT

let rec exists n tp = 
  match tp with
  | TTick m -> n = m
  | TArrow (x, y) -> exists n x || exists n y
  | TRec fields -> 
      List.exists (fun (_,t) -> exists n t) fields
  | TInt | TBool | TScheme _ -> false

let unify constr = 
  let rec process constr sub =
    match constr with
	| (tp1, tp2) :: xt -> 
		let tp1 = sub_type sub tp1 in
 		let tp2 = sub_type sub tp2 in 
        if tp1 = tp2 then
 		  process xt sub
	    else  
 	      (match (tp1, tp2) with
	      | TTick n, ty | ty, TTick n -> 
		      if not (exists n ty) then 
 			    let new_sub = (n, ty) :: sub in
 				let new_xt = 
 				  List.map (fun (a,b) -> (sub_type new_sub a, sub_type new_sub b)) xt	
		        in 
				process new_xt new_sub  
			  else 
				failwith "unable to unify"
	      | TArrow (x1, y1), TArrow (x2,y2) -> 
			  process ((x1, x2) :: (y1, y2) :: xt) sub
		  | TRec fields1, TRec fields2 ->
		      if List.length fields1 = List.length fields2 then 
		        let sort1 = List.sort (fun (Lab l1, _) (Lab l2, _) -> compare l1 l2) fields1 in
                let sort2 = List.sort (fun (Lab l1, _) (Lab l2, _) -> compare l1 l2) fields2 in
				let rec create_constr f1 f2 acc = 
			      match (f1, f2) with
			        | (label1, tp1) :: xs, (label2, tp2) :: ys -> 
				        if label1 = label2 then 
						  create_constr xs ys ((tp1, tp2) :: acc)	
						else 
						  failwith "unable to make constr"
					| [], [] -> acc
					| _ -> failwith "unable to make constr"
				in 
				let new_xt = create_constr sort1 sort2 xt in 
				process new_xt sub
		      else 
			    failwith "unable to unify"
	 	 | _ -> failwith "unable to unify")
	  | [] -> sub 
	in 
 	let sub = process constr [] in
    List.map (fun (n, ty) -> (TTick n, ty)) sub 

let rec infer_help env t = 
  match t with 
  | Int _ -> (TInt, [])
  | Bool _ -> (TBool, [])
  | ID x -> 
      (match List.assoc_opt x env with
	   | Some tp -> (tp, [])
       | None -> failwith "Unbound var")
  | Not expr ->
      let (tp, constr) = infer_help env expr in
	  let new_constr = (tp, TBool) :: constr in 
	  (TBool, new_constr) 
  | Binop (op, x, y) ->
      let (tp1, constr1) = infer_help env x in
	  let (tp2, constr2) = infer_help env y in
      let constr = constr1 @ constr2 in
      (match op with
      | Add | Sub | Mult | Div -> 
          (TInt, (tp1, TInt) :: (tp2, TInt) :: constr)
      | And | Or -> 
	      (TBool, (tp1, TBool) :: (tp2, TBool) :: constr)
      | Less | Greater | LessEqual | GreaterEqual | Equal | NotEqual -> 
          (TBool, (tp1, tp2) :: (tp2, tp1) :: constr))
  | If (cond, expr1, expr2) ->
      let (cond_tp, cond_constr) = infer_help env cond in 
      let (expr1_tp, expr1_constr) = infer_help env expr1 in
      let (expr2_tp, expr2_constr) = infer_help env expr2 in 
      let new_constr = 
        (cond_tp, TBool) :: (expr1_tp, expr2_tp) :: (cond_constr @ expr1_constr @ expr2_constr) in
      (expr1_tp, new_constr)
  | Fun (x, body) -> 
      let tick = TTick (fresh()) in
      let new_env = (x, tick) :: env in 
      let (tp_body, constr_body) = infer_help new_env body in
      (TArrow (tick, tp_body), constr_body) 
  | App (expr1, expr2) -> 
      let (tp1, constr1) = infer_help env expr1 in 
      let (tp2, constr2) = infer_help env expr2 in 
      let tick = TTick (fresh()) in 
      let new_constr = (tp1, TArrow (tp2, tick)) in
      (tick, new_constr :: (constr1 @ constr2))
  | Let (x, ann, expr1, expr2) -> 
      let (tp1, constr1) = infer_help env expr1 in
      let uni_constr = unify constr1 in 
      let new_tp1 = substitute uni_constr tp1 in
	  let new_env = (x, new_tp1) :: env in 
      let (tp2, constr2) = infer_help new_env expr2 in
      (tp2, constr1 @ constr2)
  | Record fields -> 
      let rec infer_fields lst = 
  	    match lst with 
        | (label, expr) :: xt ->
            let (tp, constr) = infer_help env expr in 
            let (xt_tp, xt_constr) = infer_fields xt in 
            ((label, tp) :: xt_tp, constr @ xt_constr)
        | [] -> ([], [])
      in
      let (fields_tp, fields_constr) =  infer_fields fields in 
      (TRec fields_tp, fields_constr)
  | Select (label, expr) ->
      let (tp, constr) = infer_help env expr in 
      match tp with 
      | TRec fields -> 
          (match List.assoc_opt label fields with 
          | Some field_tp -> (field_tp, constr)
          | None -> raise (TypeError "label not found"))
      | _ -> raise (TypeError "selection not found")
     

let infer t = 
  let (tp, constr) = infer_help [] t in
  let sub_con = unify constr in
  substitute sub_con tp 
