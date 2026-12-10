type data_type =
  | Int_Type
  | Bool_Type

type expr =
  | ID of string
  | Int of int
  | Bool of bool
  | Add of expr * expr
  | Sub of expr * expr
  | Mult of expr * expr
  | Div of expr * expr
  | Pow of  expr * expr
  | Greater of expr * expr
  | Less of expr * expr
  | GreaterEqual of expr * expr
  | LessEqual of expr * expr
  | Equal of expr * expr
  | NotEqual of expr * expr
  | Or of expr * expr
  | And of expr * expr
  | Not of expr

type stmt =
  | NoOp                                  
  | Seq of stmt * stmt                    
  | Declare of data_type * string         
  | Assign of string * expr               
  | If of expr * stmt * stmt              
  | For of string * expr * expr * stmt    
  | While of expr * stmt                  
  | Print of expr                         

type value =
  | Int_Val of int
  | Bool_Val of bool

type environment = (string * value) list
