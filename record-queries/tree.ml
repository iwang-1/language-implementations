type 'a tree =
  | Node of 'a tree * 'a * 'a tree
  | Leaf

let rec tree_fold f init tree =
  match tree with
  | Leaf -> init
  | Node (left, value, right) ->
      let left_acc = tree_fold f init left in
      let right_acc = tree_fold f init right in
      f left_acc value right_acc

let map tree f =
  let fold left_acc value right_acc =
    Node (left_acc, f value, right_acc) in
  tree_fold fold Leaf tree

let mirror tree =
  let fold left_acc value right_acc =
    Node (right_acc, value, left_acc) in
  tree_fold fold Leaf tree

let in_order tree =
  tree_fold (fun left value right -> left @ (value :: right)) [] tree

let pre_order tree = 
  tree_fold (fun left value right -> value :: (left @ right)) [] tree

let compose tree =
  tree_fold (fun left f right -> fun x -> right (f (left x))) (fun x -> x) tree

let depth tree = 
  tree_fold (fun l _ r -> 1 + max l r) 0 tree

let trim tree n =
  let trim_helper = tree_fold
    (fun left value right -> fun m ->
        if m <= 0 then Leaf
        else Node (left (m - 1) , value , right (m - 1))) (fun _ -> Leaf) tree in
  trim_helper n

let rec tree_init f v =
  match f v with
  | None -> Leaf
  | Some (v1, v2, v3) -> Node (tree_init f v1, v2, tree_init f v3)
      
let rec split lst v =
  match lst with
  | [] -> ([], [])
  | h :: t ->
      if h = v then ([], t)
      else let before, after = split t v in
        (h :: before, after)

let from_pre_in pre in_ord =
  let rec length_split lst n =
    if n <= 0 then ([], lst)
    else
      match lst with
      | [] -> ([], [])
      | h :: t -> let left, right = length_split t (n - 1) in
        (h :: left, right)
  in
  let generator (pre, in_ord) =
    match pre with
    | [] -> None
    | root :: preT ->
        let inL, inR = split in_ord root in
        let sizeL = List.length inL in
        let preL, preR = length_split preT sizeL in
        Some ((preL, inL), root, (preR, inR))
  in
  tree_init generator (pre, in_ord)
