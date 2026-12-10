open Ast
open Utils

let subtype t1 t2=
  match t1,t2 with
 |Unknown_Type _,_
 |_,Unknown_Type _->true
 |_->t1=t2

let unknownT t=
  match t with
 |Unknown_Type _->true
 |_->false

let binopTC t1 t2 op=
  match op with
 |Add|Sub|Mult|Div|Pow->
      if t1=Int_Type&&t2=Int_Type then Int_Type
      else raise (TypeError "")
 |And|Or->
      if t1=Bool_Type&&t2=Bool_Type then Bool_Type
      else raise (TypeError "")
 |Equal|NotEqual|Greater|Less|GreaterEqual|LessEqual->
      if subtype t1 t2||subtype t2 t1 then Bool_Type
      else raise (TypeError "")
 |_->raise (TypeError "")

let rec optimize_expr_env env expr=
  match expr with
 |Int _|Bool _|Value->expr
 |ID x->
    (match List.assoc_opt x env with
   |Some optExpr->optExpr
   |None->raise (DeclareError x))
 |Not left->
    let optL=optimize_expr_env env left in
    (match optL with
   |Bool b->Bool (not b)
   |Not inner->inner
   |_->Not optL)
 |Binop(Add,left,right)->
    optimize_add_chain env left right
 |Binop(Sub,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
  |Int n1,Int n2->Int (n1-n2)
  |_,Int 0->optL
  |_->Binop(Sub,optL,optR))
 |Binop(Mult,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int 0,_|_,Int 0->Int 0
   |Int 1,x|x,Int 1->x
   |Int n1,Int n2->Int (n1 * n2)
   |_->Binop(Mult,optL,optR))
 |Binop(Div,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int _,Int 0->raise DivByZeroError
   |Int n1,Int n2->Int (n1 / n2)
   |x,Int 1->x
   |_->Binop(Div,optL,optR))
 |Binop(Pow,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int 0,Int 0->raise (TypeError "")
   |_,Int 0->Int 1
   |x,Int 1->x
   |Int n1,Int n2->Int (int_of_float ((float n1)**(float n2)))
   |_->Binop(Pow,optL,optR))
 |Binop(And,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Bool false,_|_,Bool false->Bool false
   |Bool true,x|x,Bool true->x
   |_->Binop(And,optL,optR))
 |Binop(Or,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Bool true,_|_,Bool true->Bool true
   |Bool false,x|x,Bool false->x
   |_->Binop(Or,optL,optR))
 |Binop(Equal,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1=n2)
   |Bool b1,Bool b2->Bool (b1=b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(Equal,optL,optR))
 |Binop(NotEqual,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1 <> n2)
   |Bool b1,Bool b2->Bool (b1 <> b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(NotEqual,optL,optR))
 |Binop(Greater,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1>n2)
   |Bool b1,Bool b2->Bool (b1>b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(Greater,optL,optR))
 |Binop(Less,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1<n2)
   |Bool b1,Bool b2->Bool (b1<b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(Less,optL,optR))
 |Binop(GreaterEqual,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1>=n2)
   |Bool b1,Bool b2->Bool (b1>=b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(GreaterEqual,optL,optR))
 |Binop(LessEqual,left,right)->
    let optL=optimize_expr_env env left in
    let optR=optimize_expr_env env right in
    (match optL,optR with
   |Int n1,Int n2->Bool (n1<=n2)
   |Bool b1,Bool b2->Bool (b1<=b2)
   |Int _,Bool _|Bool _,Int _->raise (TypeError "")
   |_->Binop(LessEqual,optL,optR))
 |Binop(op,left,right)->
      let optL=optimize_expr_env env left in
      let optR=optimize_expr_env env right in
      Binop(op,optL,optR)

and optimize_add_chain env left right=
  let optL=optimize_expr_env env left in
  let optR=optimize_expr_env env right in
  let rec total term=
    match term with
  |Binop(Add,a,b)->total a @ total b
  |t->[t]
  in
  let terms=total optL @ total optR in
  let sum,others=
    List.fold_left (fun (sum,others) term->
      match term with
    |Int n->(sum+n,others)
    |_->(sum,others @ [term])
    ) (0,[]) terms
  in
  let rec chain ts=
    match ts with
  |[]->Int 0
  |[term]->term
  |term::rest->Binop(Add,term,chain rest)
  in
  match sum,others with
|0,[]->Int 0
|0,ts->chain ts
|sum,[]->Int sum
|sum,ts->chain (Int sum::ts)

let rec optimize e =
  let rec optimize_stmt_env env decls stmt=
    match stmt with
|NoOp->NoOp
|Seq(first,second)->
    let opt1=optimize_stmt_env env decls first in
    let env1=
      match opt1 with
    |Assign(x,_,optExpr)->
          let bind=
            match optExpr with
          |Int _|Bool _->optExpr
          |_->ID x in (x,bind)::env
    |_->env
     in let opt2=optimize_stmt_env env1 decls second in Seq(opt1,opt2)
|Assign(x,ty,expr)->
      let optExpr=optimize_expr_env env expr in
      if not (subtype (match optExpr with|Int _->Int_Type|Bool _->Bool_Type|_->Unknown_Type 0) ty) then
       raise (TypeError "")
      else Assign(x,ty,optExpr)
|Print expr->
    Print (optimize_expr_env env expr)
 |If(cond,sideT,sideF)->
      let optCond=optimize_expr_env env cond in
      let optTrue=optimize_stmt_env env decls sideT in
      let optFalse=optimize_stmt_env env decls sideF in
      (match optCond with
    |Bool true->optTrue
    |Bool false->optFalse
    |_->
          if optTrue=optFalse then optTrue
          else If(optCond,optTrue,optFalse))
|While(cond,body)->
    let optCond=optimize_expr_env env cond in
    (match optCond with
   |Bool false->NoOp
   |_->While(optCond,optimize_stmt_env env decls body))
 |For(x,expr1,expr2,body)->
    let optExpr1=optimize_expr_env env expr1 in
    let optExpr2=optimize_expr_env env expr2 in
    (match optExpr1,optExpr2 with
    |Int n1,Int n2 ->
         if n1>n2||n1=n2 then Assign(x,Int_Type,optExpr1)
         else let env3=(x,Int_Type)::List.remove_assoc x (List.map (fun (k,v) ->
                (k,match v with
                Int _->Int_Type
               |Bool _->Bool_Type
               |_->Unknown_Type 0)) env) in
              For(x,optExpr1,optExpr2,optimize_stmt_env env (x::decls) body)
    |_->For(x,optExpr1,optExpr2,optimize_stmt_env ((x,optExpr1)::env) (x::decls) body))
    in optimize_stmt_env [] [] e

let rec lookup env x=
match List.assoc_opt x env with
| Some t->if unknownT t then raise (DeclareError x) else t
| None->raise (DeclareError x)

let rec tc_expr env expr=
  match expr with
|Int _->Int_Type
|Bool _->Bool_Type
|Value->Unknown_Type 0
|ID x->
    let t=List.assoc x env in
    if unknownT t then raise (DeclareError x) else t
|Not e->
      let t=tc_expr env e in
      if subtype t Bool_Type then Bool_Type else raise (TypeError "")
|Binop (op,left,right)->
      let t1=tc_expr env left in
      let t2=tc_expr env right in
      binopTC t1 t2 op

let rec typecheck e =
  let rec typecheck_stmt(env:(string*exptype) list)(e:stmt):(string*exptype) list=
    match e with
  |NoOp->env
  |Seq(first,second)->
        let envA=typecheck_stmt env first in
        let envB=typecheck_stmt envA second in
        envB
  |Assign(x,declT,expr)->
        let exprT=tc_expr env expr in
        if not (subtype exprT declT) then raise (TypeError "")
        else (x,declT)::List.remove_assoc x env
  |If(cond,sideT,sideF)->
        let condT=tc_expr env cond in
        let _=
          if not (subtype condT Bool_Type) then
            raise (TypeError "")
          else () in
        let _=typecheck_stmt env sideT in
        let _=typecheck_stmt env sideF in
        env
  |While(cond,body)->
        let condT=tc_expr env cond in
        let _=
          if not (subtype condT Bool_Type) then
            raise (TypeError "")
          else() in let _=typecheck_stmt env body in env
  |For(x,expr1,expr2,body)->
        let t1=tc_expr env expr1 and t2=tc_expr env expr2 in
        if not (subtype t1 Int_Type&&subtype t2 Int_Type) then raise (TypeError "")
        else
          let env1=(x,Int_Type)::env in
          let _=typecheck_stmt env1 body in
          env
  |Print expr->
        let _=tc_expr env expr in env in let _=typecheck_stmt [] e in true

let rec infer_expr env expr=
  match expr with
|Int _->Int_Type
|Bool _->Bool_Type
|Value->Unknown_Type 0
|ID x->
    let t=lookup env x in
    if unknownT t then raise (DeclareError x) else t
|Not e->
      let t=infer_expr env e in
      if t=Bool_Type then Bool_Type
      else if unknownT t then Bool_Type
      else raise (TypeError "")
|Binop (op,left,right)->
      let t1=infer_expr env left in
      let t2=infer_expr env right in
      match op with
      | Add | Sub | Mult | Div | Pow ->
          if subtype t1 Int_Type&&subtype t2 Int_Type then Int_Type
          else raise (TypeError "")
      | And | Or ->
          if subtype t1 Bool_Type&&subtype t2 Bool_Type then Bool_Type
          else raise (TypeError "")
      | Equal | NotEqual | Greater | Less | GreaterEqual | LessEqual ->
          if subtype t1 t2 || subtype t2 t1 then Bool_Type
          else raise (TypeError "")
      | _ -> raise (TypeError "")

let rec boolID cond env=
  match cond with
|ID x->if List.mem_assoc x env then env else (x,Bool_Type)::env
|Not e->boolID e env
|Binop(And,l,r)|Binop(Or,l,r)->
      let env1=boolID l env in boolID r env1
|_->env

let rec infer e =
    let rec infer_stmt env stmt=
    match stmt with
  |NoOp->(env,NoOp)
  |Seq(Assign(x,Unknown_Type _,Value),If(ID y,sideT,sideF))->
      if x=y then
        let assignNode=Assign(x,Bool_Type,Value) in
        let env1=(x,Bool_Type)::env in
        let env2,optThen=infer_stmt env1 sideT in
        let env3,optElse=infer_stmt env2 sideF in
        (env3,Seq(assignNode,If(ID y,optThen,optElse)))
      else
        let env1,opt1=infer_stmt env (Assign(x,Unknown_Type 0,Value)) in
        let env2,opt2=infer_stmt env1 (If(ID y,sideT,sideF)) in
        (env2,Seq(opt1,opt2))
  |Seq(first,second)->
        let env1,opt1=infer_stmt env first in
        let env2,opt2=infer_stmt env1 second in
        (env2,Seq(opt1,opt2))
  |Assign(x,declT,expr)->
       let exprT=infer_expr env expr in
       let newT=
         match declT with
       |Unknown_Type _->
             (match expr with
            |Value->
                  if List.mem_assoc x (boolID (ID x) env) then Bool_Type
                  else if List.mem_assoc x env then List.assoc x env
                  else exprT
            |_->exprT)
       |_->declT
       in
       let env1=
         if List.mem_assoc x env then
           let oldT=List.assoc x env in
           if oldT=Unknown_Type 0||subtype oldT newT then (x,newT)::List.remove_assoc x env
           else raise (TypeError "")
         else (x,newT)::env
       in
       let outputExpr=
         match expr with
        |Value->if newT=Bool_Type||newT=Int_Type then Value else expr
        |_->expr
       in
       (env1,Assign(x,newT,outputExpr))
  |If(cond,sideT,sideF)->
        let condT=infer_expr env cond in
        let env1=boolID cond env in
        if subtype condT Bool_Type then
          let env2,optTrue=infer_stmt env1 sideT in
          let env3,optFalse=infer_stmt env2 sideF in
          (env3,If(cond,optTrue,optFalse))
        else raise (TypeError "")
  |While(cond,body)->
        let condT=infer_expr env cond in
        let env1=boolID cond env in
        if subtype condT Bool_Type then
          let env2,optBody=infer_stmt env1 body in (env2,While(cond,optBody))
        else raise (TypeError "")
  |For(x,expr1,expr2,body)->
        let t1=infer_expr env expr1 and t2=infer_expr env expr2 in
        if subtype t1 Int_Type&&subtype t2 Int_Type then
          let env1=(x,Int_Type)::env in
          let env2,optBody=infer_stmt env1 body in
          let env3=(x,Int_Type)::List.remove_assoc x env2 in
          (env3,For(x,expr1,expr2,optBody))
        else raise (TypeError "")
  |Print expr->
        let _=infer_expr env expr in (env,Print expr)
   in let env,stmtOpt=infer_stmt [] e in stmtOpt
