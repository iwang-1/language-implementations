open List
open Utils

let move (nfa: ('q,'s) nfa_t) (qs: 'q list) (s: 's option) : 'q list =
  List.sort_uniq Stdlib.compare
    (List.fold_left (fun acc { input; states = (n, m) } ->
       if input = s && elem n qs then insert m acc else acc) [] nfa.delta)

let e_closure (nfa: ('q,'s) nfa_t) (qs: 'q list) : 'q list =
  let rec aux seen lst =
    match lst with
    | [] -> seen
    | state :: rest ->
        let next = move nfa [state] None in
        let newL = List.filter (fun state -> not (elem state seen)) next in
        aux (seen @ newL) (rest @ newL)
  in List.sort_uniq Stdlib.compare (aux qs qs)

let accept (nfa: ('q,char) nfa_t) (s: string) : bool =
  let chars = explode s in
  let final_states =
    List.fold_left (fun states x ->
      e_closure nfa (move nfa states (Some x))) (e_closure nfa [nfa.q0]) chars
  in List.exists (fun x -> elem x nfa.fs) final_states

let new_states (nfa: ('q,'s) nfa_t) (qs: 'q list) : 'q list list =
  List.map (fun x -> e_closure nfa (move nfa qs (Some x))) nfa.sigma

let new_trans (nfa: ('q,'s) nfa_t) (qs: 'q list) : ('q list, 's) transition list =
  List.map (fun x -> let n = e_closure nfa (move nfa qs (Some x)) in
{ input = Some x; states = (qs, n)}) nfa.sigma

let new_finals (nfa: ('q,'s) nfa_t) (qs: 'q list) : 'q list list =
  if List.exists (fun x -> elem x nfa.fs) qs then [qs] else []

let rec nfa_to_dfa_step (nfa: ('q,'s) nfa_t) (dfa: ('q list, 's) nfa_t)
    (work: 'q list list) : ('q list, 's) nfa_t =
  failwith "this function is optional"

let nfa_to_dfa (nfa: ('q,'s) nfa_t) : ('q list, 's) nfa_t =
  let stateS = e_closure nfa [nfa.q0] in
  let rec go lst seen trans =
    match lst with
    | [] ->
        let last = List.filter (fun x -> List.exists (fun q -> elem q nfa.fs) x) seen in
        { sigma = nfa.sigma;
          qs = seen;
          q0 = stateS;
          fs = last;
          delta = trans }
    | stateC :: rest ->
        let (seenN, lstN, transN) =
          List.fold_left (fun (vis, lst, t) x ->
            let all = e_closure nfa (move nfa stateC (Some x)) in
            let transT = { input = Some x; states = (stateC, all) } in
            if List.exists (fun v -> eq all v) vis then (vis, lst, transT :: t)
            else (all :: vis, all :: lst, transT :: t)) (seen, rest, []) nfa.sigma
        in go lstN seenN (trans @ List.rev transN)
  in go [stateS] [stateS] []
