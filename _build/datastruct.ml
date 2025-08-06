
module type OrderedType = sig
  type t
  val compare : t -> t -> int
end

module Treap (E : OrderedType) : sig
  type elt = E.t
  type t
  val empty : t
  val is_empty : t -> bool
  val insert : t -> elt -> t
  val merge : t -> t -> t
  val split : t -> elt -> t * t
  val extract_min : t -> (elt * t) option
end = struct
  type elt = E.t
  type t = Empty | Node of elt * int * t * t

  let empty = Empty
  let is_empty = function Empty -> true | _ -> false

  (* Initialize random seed once *)
  let () = Random.self_init ()
  let priority () = Random.int (1 lsl 30 - 1) + 1  (* Ensure non-zero priority *)

  let rec merge left right = match left, right with
    | Empty, t | t, Empty -> t
    | Node (lv, lp, ll, lr), Node (rv, rp, rl, rr) ->
        if lp < rp then
          Node (lv, lp, ll, merge lr right)
        else
          Node (rv, rp, merge left rl, rr)

  let split t x =
    let rec split_aux t x =
      match t with
      | Empty -> (Empty, Empty)
      | Node (v, p, l, r) ->
          if E.compare x v < 0 then
            let (ll, lr) = split_aux l x in
            (ll, merge lr (Node (v, p, Empty, r)))
          else
            let (rl, rr) = split_aux r x in
            (merge (Node (v, p, l, Empty)) rl, rr)
    in
    split_aux t x

  let insert t x =
    let (left, right) = split t x in
    merge left (merge (Node (x, priority (), Empty, Empty)) right)

  let rec extract_min = function
    | Empty -> None
    | Node (v, _, Empty, r) -> Some (v, r)
    | Node (v, _, l, r) ->
        match extract_min l with
        | None -> Some (v, r)
        | Some (min, l') -> Some (min, merge l' (Node (v, 0, Empty, r)))
end

module PersistentLeftistHeap (E : OrderedType) = struct
  type elt = E.t
  type heap =
    | Empty
    | Node of {
        rank : int;
        elem : elt;
        left : heap;
        right : heap;
      }

  let empty = Empty
  let is_empty h = h = Empty
  let rank = function Empty -> 0 | Node { rank; _ } -> rank

  let make x a b =
    let ra = rank a and rb = rank b in
    if ra >= rb then Node { rank = rb + 1; elem = x; left = a; right = b }
    else Node { rank = ra + 1; elem = x; left = b; right = a }

  let rec merge h1 h2 = match h1, h2 with
    | Empty, h | h, Empty -> h
    | Node { elem = x; left = l1; right = r1; _ },
      Node { elem = y; left = l2; right = r2; _ } ->
      if E.compare x y <= 0 then make x l1 (merge r1 h2)
      else make y l2 (merge h1 r2)

  let insert x h = merge (Node { rank = 1; elem = x; left = Empty; right = Empty }) h

  let find_min = function
    | Empty -> None
    | Node { elem; _ } -> Some elem

  let delete_min = function
    | Empty -> None
    | Node { left; right; _ } -> Some (merge left right)

  let extract_min h = match find_min h, delete_min h with
    | Some x, Some h' -> Some (x, h')
    | _ -> None
end
