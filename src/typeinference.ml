open Ast_shared
open Ast_o

(*Provided fresh counter in ast_shared*)

let substitute constr tyT = failwith "unimplemented"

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
      TRec (List.map (fun (label, t) -> (lbl, sub_type sub t)) fields)   
  | TScheme _ ->
      tp

let rec exists n tp = 
  match tp with
  | TTick m -> 
      n = m
  | TArrow (x, y) -> 
      occurs n x || occurs n y
  | TRec fields -> 
      List.exists (fun (_,t) -> occurs n t) fields
  | TInt | TBool | TScheme _ -> 
      false

let unify constr = 
  let rec 

let infer t = failwith "unimplemented"
