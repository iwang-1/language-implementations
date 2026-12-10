type person = { name : string; age : int; hobbies : string list }
type comparator = person -> person -> int
type condition =
  | True
  | False
  | Age of (int -> bool)
  | Name of (string -> bool)
  | Hobbies of (string list -> bool)
  | And of condition * condition
  | Or of condition * condition
  | Not of condition
  | If of condition * condition * condition

type db = person list

let newDatabase = []

let insert person db = person::db

let remove name db =
List.filter (fun f->f.name<>name)db

let sort comparator db =
  List.sort comparator db

let rec eval_condition (cond: condition) (p: person) : bool =
  match cond with
  | True -> true
  | False -> false
  | Age f -> f p.age
  | Name f -> f p.name
  | Hobbies f -> f p.hobbies
  | And (c1, c2) -> eval_condition c1 p && eval_condition c2 p
  | Or (c1, c2) -> eval_condition c1 p || eval_condition c2 p
  | Not c -> not (eval_condition c p)
  | If (c1, c2, c3) -> if eval_condition c1 p then eval_condition c2 p else eval_condition c3 p

let query (cond: condition) (db: db) : person list =
  List.filter (eval_condition cond) db

let queryBy condition db comparator =
  List.sort comparator (query condition db)

let update condition db change =
  List.map (fun p -> if eval_condition condition p then change p else p) db

let deleteAll condition db =
  List.filter (fun p -> not (eval_condition condition p)) db
