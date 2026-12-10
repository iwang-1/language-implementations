open SmallCTypes
open Utils
open TokenTypes

exception TypeError of string
exception DeclareError of string
exception DivByZeroError

let rec eval_expr env t =
  match t with
  | Int n->Int_Val n
  | Bool b->Bool_Val b
  | ID name->
      (try List.assoc name env with Not_found->raise (DeclareError ""))
  | Add(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Int_Val(i1+i2)
       | _->raise (TypeError ""))
  | Sub(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Int_Val(i1-i2)
       | _->raise (TypeError ""))
  | Mult(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Int_Val(i1*i2)
       | _->raise (TypeError ""))
  | Div(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val _,Int_Val 0)->raise DivByZeroError
       | (Int_Val i1,Int_Val i2)->Int_Val(i1/i2)
       | _->raise (TypeError ""))
  | Pow(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val base,Int_Val exponent)->Int_Val(int_of_float(floor(float_of_int base)**(float_of_int exponent)))
       | _->raise (TypeError ""))
  | Greater(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1>i2)
       | _->raise (TypeError ""))
  | Less(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1<i2)
       | _->raise (TypeError ""))
  | GreaterEqual(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1>=i2)
       | _->raise (TypeError ""))
  | LessEqual(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1<=i2)
       | _->raise (TypeError ""))
  | Equal(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1=i2)
       | (Bool_Val b1,Bool_Val b2)->Bool_Val(b1=b2)
       | _->raise (TypeError ""))
  | NotEqual(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Int_Val i1,Int_Val i2)->Bool_Val(i1<>i2)
       | (Bool_Val b1,Bool_Val b2)->Bool_Val(b1<>b2)
       | _->raise (TypeError ""))
  | Or(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Bool_Val b1,Bool_Val b2)->Bool_Val(b1||b2)
       | _->raise (TypeError ""))
  | And(e1,e2)->
      let v1=eval_expr env e1 in
      let v2=eval_expr env e2 in
      (match (v1,v2) with
       | (Bool_Val b1,Bool_Val b2)->Bool_Val(b1&&b2)
       | _->raise (TypeError ""))
  | Not e1->
      let v=eval_expr env e1 in
      (match v with
       | Bool_Val b->Bool_Val(not b)
       | _->raise (TypeError ""))

let rec eval_stmt env s =
  match s with
  | NoOp->env
  | Seq(s1,s2)->eval_stmt (eval_stmt env s1) s2
  | Declare(dt,var)->
      if List.exists (fun (x,_) -> x=var) env then
        raise (DeclareError "")
      else
        let init_value=
          match dt with
          | Int_Type->Int_Val 0
          | Bool_Type->Bool_Val false
        in
        (var,init_value)::env
  | Assign(var,expr)->
      let new_val=eval_expr env expr in
      let old_val=
        try List.assoc var env with Not_found->raise (DeclareError "")
      in
      (match (old_val,new_val) with
       | (Int_Val _,Int_Val _) ->
           List.map (fun (x,v)->if x=var then (x,new_val) else (x,v)) env
       | (Bool_Val _,Bool_Val _) ->
           List.map (fun (x,v)->if x=var then (x,new_val) else (x,v)) env
       | _->raise (TypeError ""))
  | If(cond,x,y)->
      let c=eval_expr env cond in
      (match c with
       | Bool_Val true->eval_stmt env x
       | Bool_Val false->eval_stmt env y
       | _->raise (TypeError ""))
  | While(cond,body)->
      let c=eval_expr env cond in
      (match c with
       | Bool_Val true->eval_stmt (eval_stmt env body) (While(cond,body))
       | Bool_Val false->env
       | _->raise (TypeError ""))
  | For(v,start_e,end_e,b)->
      let start_val=match eval_expr env start_e with
                    | Int_Val n->n
                    | _->raise (TypeError "") in
      let end_val=match eval_expr env end_e with
                  | Int_Val n->n
                  | _->raise (TypeError "") in
      let env_var=if List.exists (fun (x,_) -> x= v) env then
                    List.map (fun (x,val_)->if x=v then (x,Int_Val start_val) else (x,val_)) env
                  else (v,Int_Val start_val)::env in
      let rec loop curr_env=
        let curr_val=match List.assoc v curr_env with
                     | Int_Val i->i
                     | _->raise (TypeError "") in
        if curr_val>end_val then curr_env
        else
          let env_body=eval_stmt curr_env b in
          let curr_after_body=match List.assoc v env_body with
                             | Int_Val i->i
                             | _->raise (TypeError "") in
          let env_inc=List.map (fun (x,val_)->if x=v then (x,Int_Val (curr_after_body+1)) else (x,val_)) env_body in
          loop env_inc
      in
      loop env_var
  | Print expr->
      let v=eval_expr env expr in
      (match v with
       | Int_Val i->let _=print_output_int i in let _=print_output_newline () in env
       | Bool_Val b->let _=print_output_bool b in let _=print_output_newline () in env)
