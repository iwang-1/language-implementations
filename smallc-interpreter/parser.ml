open SmallCTypes
open Utils
open TokenTypes

type stmt_result = token list * stmt
type expr_result = token list * expr

let lookahead (toks : token list) : token =
  match toks with
  | [] -> raise (InvalidInputException "No more tokens")
  | h::_ -> h

let match_token (toks : token list) (tok : token) : token list =
  match toks with
  | [] -> raise (InvalidInputException(string_of_token tok))
  | h::t when h = tok -> t
  | h::_ -> raise (InvalidInputException(
      Printf.sprintf "Expected %s from input %s, got %s"
        (string_of_token tok)
        (string_of_list string_of_token toks)
        (string_of_token h)
    ))

let rec parse_expr toks : expr_result =parse_or toks

and parse_or(toks:token list):expr_result=
  let(toksR,left)=parse_and toks in
  match lookahead toksR with
  |Tok_Or->
      let afterOr=match_token toksR Tok_Or in
      let(toksF,right)=parse_or afterOr in
      (toksF,Or(left,right))
  |_ ->(toksR,left)

and parse_and(toks:token list):expr_result=
  let(toksR,left)=parse_equality toks in
  match lookahead toksR with
  |Tok_And->
      let tokAAnd=match_token toksR Tok_And in
      let(toksF,right)=parse_and tokAAnd in
      (toksF,And(left,right))
  |_ ->(toksR,left)

and parse_equality(toks:token list):expr_result=
  let(toksR,left)=parse_relational toks in
  match lookahead toksR with
  |Tok_Equal->
      let tokensEqual=match_token toksR Tok_Equal in
      let(toksF,right)=parse_equality tokensEqual in
      (toksF,Equal(left,right))
  |Tok_NotEqual->
      let tokensNotEqual=match_token toksR Tok_NotEqual in
      let(toksF,right)=parse_equality tokensNotEqual in
      (toksF,NotEqual(left,right))
  |_ ->(toksR,left)

and parse_relational(toks:token list):expr_result=
  let(toksR,left)=parse_additive toks in
  match lookahead toksR with
  |Tok_Less->
      let tokensLess=match_token toksR Tok_Less in
      let(toksF,right)=parse_relational tokensLess in
      (toksF,Less(left,right))
  |Tok_Greater->
      let tokensGreater=match_token toksR Tok_Greater in
      let(toksF,right)=parse_relational tokensGreater in
      (toksF,Greater(left,right))
  |Tok_LessEqual->
      let tokensLessEqual=match_token toksR Tok_LessEqual in
      let(toksF,right)=parse_relational tokensLessEqual in
      (toksF,LessEqual(left,right))
  |Tok_GreaterEqual->
      let tokensGreaterEqual=match_token toksR Tok_GreaterEqual in
      let(toksF,right)=parse_relational tokensGreaterEqual in
      (toksF,GreaterEqual(left,right))
  |_ ->(toksR,left)

and parse_additive(toks:token list):expr_result=
  let(toksR,left)=parse_multiplicative toks in
  match lookahead toksR with
  |Tok_Add->
      let tokensPlus=match_token toksR Tok_Add in
      let(toksF,right)=parse_additive tokensPlus in
      (toksF,Add(left,right))
  |Tok_Sub->
      let tokensSub=match_token toksR Tok_Sub in
      let(toksF,right)=parse_additive tokensSub in
      (toksF,Sub(left,right))
  |_ ->(toksR,left)

and parse_multiplicative(toks:token list):expr_result=
  let(toksR,left)=parse_power toks in
  match lookahead toksR with
  |Tok_Mult->
      let tokensMult=match_token toksR Tok_Mult in
      let(toksF,right)=parse_multiplicative tokensMult in
      (toksF,Mult(left,right))
  |Tok_Div->
      let tokensDiv=match_token toksR Tok_Div in
      let(toksF,right)=parse_multiplicative tokensDiv in
      (toksF,Div(left,right))
  |_ ->(toksR,left)

and parse_power(toks:token list):expr_result=
  let(toksR,left)=parse_unary toks in
  match lookahead toksR with
  |Tok_Pow->
      let tokensPow=match_token toksR Tok_Pow in
      let(toksF,right)=parse_power tokensPow in
      (toksF,Pow(left,right))
  |_ ->(toksR,left)

and parse_unary(toks:token list):expr_result=
  match lookahead toks with
  |Tok_Not->
      let tokensNot=match_token toks Tok_Not in
      let(remainingAfterExpr,expr)=parse_unary tokensNot in
      (remainingAfterExpr,Not expr)
  |_ ->parse_primary toks

and parse_primary(toks:token list):expr_result=
  match lookahead toks with
  |Tok_Int n->
      let tokAInt=match_token toks (Tok_Int n) in
      (tokAInt,Int n)
  |Tok_Bool b->
      let tokABool=match_token toks (Tok_Bool b) in
      (tokABool,Bool b)
  |Tok_ID x->
      let tokAID=match_token toks (Tok_ID x) in
      (tokAID,ID x)
  |Tok_LParen->
      let tokensLParen=match_token toks Tok_LParen in
      let(tokensExpr,expr)=parse_expr tokensLParen in
      let tokensRParen=match_token tokensExpr Tok_RParen in
      (tokensRParen,expr)
  |_ ->raise(InvalidInputException "")

let rec parse_stmt toks : stmt_result =
  match lookahead toks with
  |Tok_RBrace
  |EOF->
      (toks,NoOp)
  |_ ->
      let(tokAStmt,firstStmt)=parse_single_stmt toks in
      let(tokARest,restStmt)=parse_stmt tokAStmt in
      (tokARest,Seq(firstStmt,restStmt))

and parse_single_stmt(toks:token list):stmt_result=
  match lookahead toks with
  |Tok_Int_Type
  |Tok_Bool_Type->
      let typeToken=lookahead toks in
      let dataType=
        match typeToken with
        |Tok_Int_Type->Int_Type
        |Tok_Bool_Type->Bool_Type
        |_ ->raise(InvalidInputException "")
      in
      let(tokAType)=match_token toks typeToken in
      (match lookahead tokAType with
       |Tok_ID varName->
           let(tokAID)=match_token tokAType (Tok_ID varName) in
           let(tokASemi)=match_token tokAID Tok_Semi in
           (tokASemi,Declare(dataType,varName))
       |_ ->raise(InvalidInputException ""))
  |Tok_ID varName->
      let(tokAID)=match_token toks (Tok_ID varName) in
      let(tokAAssign)=match_token tokAID Tok_Assign in
      let(tokAExpr,expression)=parse_expr tokAAssign in
      let(tokASemi)=match_token tokAExpr Tok_Semi in
      (tokASemi,Assign(varName,expression))
  |Tok_Print->
      let(tokAPrint)=match_token toks Tok_Print in
      let(tokALP)=match_token tokAPrint Tok_LParen in
      let(tokAExpr,exprToPrint)=parse_expr tokALP in
      let(tokARP)=match_token tokAExpr Tok_RParen in
      let(tokASemi)=match_token tokARP Tok_Semi in
      (tokASemi,Print(exprToPrint))
  |Tok_If->
      let(tokAIf)=match_token toks Tok_If in
      let(tokALP)=match_token tokAIf Tok_LParen in
      let(tokACond,condExpr)=parse_expr tokALP in
      let(tokARP)=match_token tokACond Tok_RParen in
      let(tokALBrace)=match_token tokARP Tok_LBrace in
      let(tokAThen,thenStmt)=parse_stmt tokALBrace in
      let(tokAThenBrace)=match_token tokAThen Tok_RBrace in
      (match lookahead tokAThenBrace with
       |Tok_Else->
           let(tokAElse)=match_token tokAThenBrace Tok_Else in
           let(tokALBrace2)=match_token tokAElse Tok_LBrace in
           let(tokAElseStmt,elseStmt)=parse_stmt tokALBrace2 in
           let(tokARBrace2)=match_token tokAElseStmt Tok_RBrace in
           (tokARBrace2,If(condExpr,thenStmt,elseStmt))
       |_ ->(tokAThenBrace,If(condExpr,thenStmt,NoOp)))
  |Tok_For->
      let(tokAFor)=match_token toks Tok_For in
      let(tokALP)=match_token tokAFor Tok_LParen in
      (match lookahead tokALP with
       |Tok_ID loopVar->
           let(tokAID)=match_token tokALP (Tok_ID loopVar) in
           let(tokAFrom)=match_token tokAID Tok_From in
           let(tokAStart,startExpr)=parse_expr tokAFrom in
           let(tokATo)=match_token tokAStart Tok_To in
           let(tokAEnd,endExpr)=parse_expr tokATo in
           let(tokARP)=match_token tokAEnd Tok_RParen in
           let(tokALBrace)=match_token tokARP Tok_LBrace in
           let(tokABody,bodyStmt)=parse_stmt tokALBrace in
           let(tokARBrace)=match_token tokABody Tok_RBrace in
           (tokARBrace,For(loopVar,startExpr,endExpr,bodyStmt))
       |_ ->raise(InvalidInputException ""))
  |Tok_While->
      let(tokAWhile)=match_token toks Tok_While in
      let(tokALP)=match_token tokAWhile Tok_LParen in
      let(tokACond,condExpr)=parse_expr tokALP in
      let(tokARP)=match_token tokACond Tok_RParen in
      let(tokALBrace)=match_token tokARP Tok_LBrace in
      let(tokABody,bodyStmt)=parse_stmt tokALBrace in
      let(tokARBrace)=match_token tokABody Tok_RBrace in
      (tokARBrace,While(condExpr,bodyStmt))
  |_ ->raise(InvalidInputException "")

let parse_main toks : stmt =
  let(tokAInt)=match_token toks Tok_Int_Type in
  let(tokAMain)=match_token tokAInt Tok_Main in
  let(tokALP)=match_token tokAMain Tok_LParen in
  let(tokARP)=match_token tokALP Tok_RParen in
  let(tokALBrace)=match_token tokARP Tok_LBrace in
  let(tokABody,bodyStmt)=parse_stmt tokALBrace in
  let(tokARBrace)=match_token tokABody Tok_RBrace in
  match tokARBrace with
  |[EOF]->bodyStmt
  |_ ->raise(InvalidInputException "")
