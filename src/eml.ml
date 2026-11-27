(* Pure EML expression trees.

   Grammar of the paper:

       S ::= 1 | eml(S, S)

   plus input variables as additional terminals.  The constructor [Eml]
   therefore has no numeric constants at all: every constant used by the
   compiler is itself a tree of [Eml] nodes over the terminal [One]. *)

type t =
  | One
  | Var of string
  | Eml of t * t

let one = One
let var s = Var s
let app a b = Eml (a, b)

let rec equal a b =
  a == b ||
  match a, b with
  | One, One -> true
  | Var x, Var y -> String.equal x y
  | Eml (a1, b1), Eml (a2, b2) -> equal a1 a2 && equal b1 b2
  | _ -> false

let rec hash = function
  | One -> 17
  | Var s -> 31 * Hashtbl.hash s
  | Eml (a, b) -> (37 * hash a) + hash b

module Key = struct
  type nonrec t = t
  let equal = equal
  let hash = hash
end

module Table = Hashtbl.Make (Key)

(* ------------------------------------------------------------------ *)
(* Metrics                                                             *)
(* ------------------------------------------------------------------ *)

(* Number of tokens in the postfix (RPN) rendering; this is the K of
   Table 4 in the paper (LeafCount in Mathematica). *)
let rec size = function
  | One | Var _ -> 1
  | Eml (a, b) -> 1 + size a + size b

let rec eml_nodes = function
  | One | Var _ -> 0
  | Eml (a, b) -> 1 + eml_nodes a + eml_nodes b

let rec depth = function
  | One | Var _ -> 0
  | Eml (a, b) -> 1 + max (depth a) (depth b)

let rec vars acc = function
  | One -> acc
  | Var x -> if List.mem x acc then acc else x :: acc
  | Eml (a, b) -> vars (vars acc a) b

let variables t = List.rev (vars [] t)

(* Number of distinct nodes of the DAG obtained by hash-consing.  This
   is the relevant size when the tree is evaluated as a circuit with
   sharing, and it is what the [dag] output prints. *)
let shared_size t =
  let tbl = Table.create 1024 in
  let rec go t =
    if Table.mem tbl t then 0
    else begin
      Table.add tbl t ();
      match t with
      | One | Var _ -> 1
      | Eml (a, b) -> 1 + go a + go b
    end
  in
  go t

(* ------------------------------------------------------------------ *)
(* Printing                                                            *)
(* ------------------------------------------------------------------ *)

let rec to_string = function
  | One -> "1"
  | Var x -> x
  | Eml (a, b) -> "eml(" ^ to_string a ^ ", " ^ to_string b ^ ")"

let rec to_sexp = function
  | One -> "1"
  | Var x -> x
  | Eml (a, b) -> "(eml " ^ to_sexp a ^ " " ^ to_sexp b ^ ")"

let to_rpn t =
  let b = Buffer.create (2 * size t) in
  let rec go = function
    | One -> Buffer.add_string b "1 "
    | Var x -> Buffer.add_string b x; Buffer.add_char b ' '
    | Eml (a, c) -> go a; go c; Buffer.add_string b "E "
  in
  go t;
  let s = Buffer.contents b in
  String.sub s 0 (String.length s - 1)

(* Compact RPN, in the style of the paper ("11xE1EE").  Only safe for
   one-character variable names; the CLI checks this. *)
let to_rpn_compact t =
  let b = Buffer.create (size t) in
  let rec go = function
    | One -> Buffer.add_char b '1'
    | Var x -> Buffer.add_string b x
    | Eml (a, c) -> go a; go c; Buffer.add_char b 'E'
  in
  go t;
  Buffer.contents b

(* SSA listing of the shared DAG.  Nodes are emitted in topological
   order: every definition only refers to earlier ones. *)
let to_dag t =
  let order = ref [] in
  let seen = Table.create 1024 in
  let rec visit t =
    if not (Table.mem seen t) then begin
      Table.add seen t ();
      (match t with
       | Eml (a, b) -> visit a; visit b
       | One | Var _ -> ());
      order := t :: !order
    end
  in
  visit t;
  let nodes = List.rev !order in
  let name_of = Table.create (List.length nodes) in
  List.iteri (fun i node -> Table.add name_of node (Printf.sprintf "%%%d" i)) nodes;
  let b = Buffer.create (8 * List.length nodes) in
  List.iteri
    (fun i node ->
      let name = Printf.sprintf "%%%d" i in
      match node with
      | One -> Buffer.add_string b (name ^ " = 1\n")
      | Var x -> Buffer.add_string b (name ^ " = " ^ x ^ "\n")
      | Eml (a, c) ->
          Buffer.add_string b
            (Printf.sprintf "%s = eml(%s, %s)\n" name
               (Table.find name_of a) (Table.find name_of c)))
    nodes;
  Buffer.add_string b
    ("result = " ^ Table.find name_of t ^ "\n");
  Buffer.contents b

(* ------------------------------------------------------------------ *)
(* Construction helpers used by the compiler                           *)
(* ------------------------------------------------------------------ *)

(* Every named helper below is a literal instance of the paper's
   identities, written exactly as the compiler emits them. *)

let e = Eml (One, One)                       (* e, K = 3 *)

let exp_ x = Eml (x, One)                    (* exp(x), +2 tokens *)

let ln_ x = Eml (One, Eml (Eml (One, x), One))  (* ln(x), +6 tokens *)

let zero = ln_ One                           (* 0 = ln(1), K = 7 *)

let neg_ x = Eml (ln_ zero, exp_ x)          (* -x, K = 17 for a leaf *)

let sub_ a b = Eml (ln_ a, exp_ b)           (* a - b, +9 tokens *)

let add_ a b = sub_ a (neg_ b)               (* a + b, +25 tokens *)

let div_ a b = exp_ (Eml (ln_ (ln_ a), b))   (* a / b, +15 tokens *)

let mul_ a b = exp_ (add_ (ln_ a) (ln_ b))   (* a * b, +39 tokens *)

let pow_ a b = exp_ (mul_ b (ln_ a))         (* a ^ b, +47 tokens *)

let inv_ a = exp_ (Eml (ln_ zero, a))        (* 1 / a, +16 tokens *)
