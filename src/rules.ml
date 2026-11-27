(* The identity table: every primitive of the scientific-calculator basis
   is paired with an EML term.

   A rule is a pair (pattern, template).  The compiler instantiates
   patterns against the parsed AST and substitutes the compiled
   subterms into the template; the decompiler walks the same table in
   the other direction.  One table therefore gives both conversions and
   makes the round trip provable by construction.

   All identities are exact over the complex domain with the principal
   branch of the logarithm, following the paper.  See docs/IDENTITIES.md
   for the derivation of each line and for its numerical check. *)

(* ------------------------------------------------------------------ *)
(* Closed EML terms used as constants                                  *)
(* ------------------------------------------------------------------ *)

let two = Eml.add_ Eml.one Eml.one            (* 2, K = 27 *)
let three = Eml.add_ two Eml.one
let minus_one = Eml.neg_ Eml.one              (* -1, K = 17 *)
let half = Eml.div_ Eml.one two               (* 1/2, K = 43 *)
let ten = Eml.add_ (Eml.mul_ (Eml.mul_ two two) two) two

let i_term = Eml.pow_ minus_one half          (* i = (-1)^(1/2) *)
let pi_term =
  (* pi = -i ln(-1) *)
  Eml.mul_ (Eml.neg_ i_term) (Eml.ln_ minus_one)

let rec int_term n =
  if n = 0 then Eml.zero
  else if n > 0 then begin
    if n = 1 then Eml.one
    else
      let q = n / 2 in
      let t = int_term q in
      if n mod 2 = 0 then Eml.add_ t t else Eml.add_ (Eml.add_ t t) Eml.one
  end else Eml.neg_ (int_term (-n))

(* ------------------------------------------------------------------ *)
(* Patterns over the surface AST                                       *)
(* ------------------------------------------------------------------ *)

type pattern =
  | PHole of int
  | PNum of Rat.t
  | PConst of string
  | PVar of string
  | PNeg of pattern
  | PAdd of pattern * pattern
  | PSub of pattern * pattern
  | PMul of pattern * pattern
  | PDiv of pattern * pattern
  | PPow of pattern * pattern
  | PSqrt of pattern
  | PRoot of int * pattern
  | PFun of string * pattern list
  | PEml of pattern * pattern

type template =
  | TOne
  | THole of int
  | TEml of template * template
  | TClosed of Eml.t

type rule = { name : string; pat : pattern; tmpl : template }

let rule name pat tmpl = { name; pat; tmpl }

(* ------------------------------------------------------------------ *)
(* Template combinators (mirroring Eml's constructors)                 *)
(* ------------------------------------------------------------------ *)

let t_exp x = TEml (x, TOne)
let t_ln x = TEml (TOne, TEml (TEml (TOne, x), TOne))
let t_zero = t_ln TOne
let t_neg x = TEml (t_ln t_zero, t_exp x)
let t_sub a b = TEml (t_ln a, t_exp b)
let t_add a b = t_sub a (t_neg b)
let t_div a b = t_exp (TEml (t_ln (t_ln a), b))
let t_mul a b = t_exp (t_add (t_ln a) (t_ln b))
let t_pow a b = t_exp (t_mul b (t_ln a))
let t_inv a = t_exp (TEml (t_ln t_zero, a))

let t_one = TOne
let t_two = TClosed two
let t_i = TClosed i_term
let t_pi = TClosed pi_term
let t_half = TClosed half
let t_h0 = THole 0
let t_h1 = THole 1
let p_h0 = PHole 0
let p_h1 = PHole 1

(* ------------------------------------------------------------------ *)
(* Pattern matching                                                    *)
(* ------------------------------------------------------------------ *)

let merge a b =
  match a, b with
  | Some xs, Some ys ->
      let ok =
        List.for_all
          (fun (i, v) ->
            match List.assoc_opt i ys with
            | None -> true
            | Some w -> Ast.to_string v = Ast.to_string w)
          xs
      in
      if ok then Some (xs @ ys) else None
  | _ -> None

let rec match_pattern p e =
  match p, e with
  | PHole i, e -> Some [ (i, e) ]
  | PNum r, Ast.Num s when Rat.equal r s -> Some []
  | PConst c, Ast.Const d when c = d -> Some []
  | PVar v, Ast.Var w when v = w -> Some []
  | PNeg a, Ast.Neg b -> match_pattern a b
  | PAdd (a, b), Ast.Add (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | PSub (a, b), Ast.Sub (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | PMul (a, b), Ast.Mul (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | PDiv (a, b), Ast.Div (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | PPow (a, b), Ast.Pow (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | PSqrt a, Ast.Sqrt b -> match_pattern a b
  | PRoot (n, a), Ast.Root (m, b) when n = m -> match_pattern a b
  | PFun (f, ps), Ast.Fun (g, es) when f = g && List.length ps = List.length es ->
      List.fold_left2
        (fun acc p e -> merge acc (match_pattern p e))
        (Some []) ps es
  | PEml (a, b), Ast.Eml (x, y) -> merge (match_pattern a x) (match_pattern b y)
  | _ -> None

(* ------------------------------------------------------------------ *)
(* Template instantiation and matching                                 *)
(* ------------------------------------------------------------------ *)

let rec instantiate bindings t =
  match t with
  | TOne -> Eml.one
  | THole i ->
      (match List.assoc_opt i bindings with
       | Some e -> e
       | None -> invalid_arg "Rules.instantiate: unbound hole")
  | TEml (a, b) -> Eml.Eml (instantiate bindings a, instantiate bindings b)
  | TClosed e -> e

let rec match_template t term =
  match t, term with
  | TOne, Eml.One -> Some []
  | THole i, term -> Some [ (i, term) ]
  | TClosed e, term when Eml.equal e term -> Some []
  | TEml (a, b), Eml.Eml (x, y) ->
      merge_term (match_template a x) (match_template b y)
  | _ -> None

and merge_term a b =
  match a, b with
  | Some xs, Some ys ->
      let ok =
        List.for_all
          (fun (i, v) ->
            match List.assoc_opt i ys with
            | None -> true
            | Some w -> Eml.equal v w)
          xs
      in
      if ok then Some (xs @ ys) else None
  | _ -> None

let rec template_size = function
  | TOne -> 1
  | THole _ -> 1
  | TClosed e -> Eml.size e
  | TEml (a, b) -> 1 + template_size a + template_size b

(* Rebuild the AST denoted by a pattern, replacing holes by the values
   produced by [hole].  Used by the decompiler. *)
let rec ast_of_pattern ~hole p =
  match p with
  | PHole i -> hole i
  | PNum r -> Ast.Num r
  | PConst c -> Ast.Const c
  | PVar v -> Ast.Var v
  | PNeg a -> Ast.Neg (ast_of_pattern ~hole a)
  | PAdd (a, b) -> Ast.Add (ast_of_pattern ~hole a, ast_of_pattern ~hole b)
  | PSub (a, b) -> Ast.Sub (ast_of_pattern ~hole a, ast_of_pattern ~hole b)
  | PMul (a, b) -> Ast.Mul (ast_of_pattern ~hole a, ast_of_pattern ~hole b)
  | PDiv (a, b) -> Ast.Div (ast_of_pattern ~hole a, ast_of_pattern ~hole b)
  | PPow (a, b) -> Ast.Pow (ast_of_pattern ~hole a, ast_of_pattern ~hole b)
  | PSqrt a -> Ast.Sqrt (ast_of_pattern ~hole a)
  | PRoot (n, a) -> Ast.Root (n, ast_of_pattern ~hole a)
  | PFun (f, ps) -> Ast.Fun (f, List.map (ast_of_pattern ~hole) ps)
  | PEml (a, b) -> Ast.Eml (ast_of_pattern ~hole a, ast_of_pattern ~hole b)

(* ------------------------------------------------------------------ *)
(* The table                                                           *)
(* ------------------------------------------------------------------ *)

let constant_rules =
  let mk n =
    let r = Rat.of_int n in
    rule ("int" ^ string_of_int n) (PNum r) (TClosed (int_term n))
  in
  [ rule "zero" (PNum Rat.zero) (t_zero);
    rule "one" (PNum Rat.one) TOne;
    rule "half" (PNum Rat.half) (TClosed half) ]
  @ List.concat_map (fun n -> if n = 0 || n = 1 then [] else [ mk n ])
      [ -10; -9; -8; -7; -6; -5; -4; -3; -2; -1; 2; 3; 4; 5; 6; 7; 8; 9; 10 ]

let core_rules =
  [ rule "e" (PConst "e") (TEml (TOne, TOne));
    rule "i" (PConst "i") (TClosed i_term);
    rule "pi" (PConst "pi") (TClosed pi_term);
    rule "neg" (PNeg p_h0) (t_neg t_h0);
    rule "add" (PAdd (p_h0, p_h1)) (t_add t_h0 t_h1);
    rule "sub" (PSub (p_h0, p_h1)) (t_sub t_h0 t_h1);
    rule "mul" (PMul (p_h0, p_h1)) (t_mul t_h0 t_h1);
    rule "div" (PDiv (p_h0, p_h1)) (t_div t_h0 t_h1);
    rule "pow" (PPow (p_h0, p_h1)) (t_pow t_h0 t_h1);
    rule "sqrt" (PSqrt p_h0) (t_pow t_h0 t_half);
    rule "exp" (PFun ("exp", [ p_h0 ])) (t_exp t_h0);
    rule "ln" (PFun ("ln", [ p_h0 ])) (t_ln t_h0);
    rule "log" (PFun ("log", [ p_h0; p_h1 ])) (t_div (t_ln t_h1) (t_ln t_h0));
    rule "abs" (PFun ("abs", [ p_h0 ])) (t_pow (t_pow t_h0 t_two) t_half) ]

(* Elementary functions built from exp, ln and the arithmetic core. *)

let t_sin z =
  t_div
    (t_sub (t_exp (t_mul t_i z)) (t_exp (t_neg (t_mul t_i z))))
    (t_mul t_two t_i)

let t_cos z =
  t_div (t_add (t_exp (t_mul t_i z)) (t_exp (t_neg (t_mul t_i z)))) t_two

let t_sinh z = t_div (t_sub (t_exp z) (t_exp (t_neg z))) t_two
let t_cosh z = t_div (t_add (t_exp z) (t_exp (t_neg z))) t_two

let t_asin z =
  t_mul (t_neg t_i)
    (t_ln (t_add (t_mul t_i z) (t_pow (t_sub t_one (t_pow z t_two)) t_half)))

let t_acos z = t_sub (t_div t_pi t_two) (t_asin z)
let t_atan z =
  t_mul (t_div t_i t_two)
    (t_ln (t_div (t_sub t_one (t_mul t_i z)) (t_add t_one (t_mul t_i z))))

let t_asinh z =
  t_ln (t_add z (t_pow (t_add (t_pow z t_two) t_one) t_half))

let t_acosh z =
  t_ln (t_add z (t_pow (t_sub (t_pow z t_two) t_one) t_half))

let t_atanh z = t_mul t_half (t_ln (t_div (t_add t_one z) (t_sub t_one z)))

let t_sigmoid z = t_inv (t_add t_one (t_exp (t_neg z)))

let function_rules =
  [ rule "sin" (PFun ("sin", [ p_h0 ])) (t_sin t_h0);
    rule "cos" (PFun ("cos", [ p_h0 ])) (t_cos t_h0);
    rule "tan" (PFun ("tan", [ p_h0 ])) (t_div (t_sin t_h0) (t_cos t_h0));
    rule "cot" (PFun ("cot", [ p_h0 ])) (t_div (t_cos t_h0) (t_sin t_h0));
    rule "sec" (PFun ("sec", [ p_h0 ])) (t_inv (t_cos t_h0));
    rule "csc" (PFun ("csc", [ p_h0 ])) (t_inv (t_sin t_h0));
    rule "sinh" (PFun ("sinh", [ p_h0 ])) (t_sinh t_h0);
    rule "cosh" (PFun ("cosh", [ p_h0 ])) (t_cosh t_h0);
    rule "tanh" (PFun ("tanh", [ p_h0 ])) (t_div (t_sinh t_h0) (t_cosh t_h0));
    rule "coth" (PFun ("coth", [ p_h0 ])) (t_div (t_cosh t_h0) (t_sinh t_h0));
    rule "asin" (PFun ("asin", [ p_h0 ])) (t_asin t_h0);
    rule "acos" (PFun ("acos", [ p_h0 ])) (t_acos t_h0);
    rule "atan" (PFun ("atan", [ p_h0 ])) (t_atan t_h0);
    rule "asinh" (PFun ("asinh", [ p_h0 ])) (t_asinh t_h0);
    rule "acosh" (PFun ("acosh", [ p_h0 ])) (t_acosh t_h0);
    rule "atanh" (PFun ("atanh", [ p_h0 ])) (t_atanh t_h0);
    rule "sigmoid" (PFun ("sigmoid", [ p_h0 ])) (t_sigmoid t_h0) ]

let all = constant_rules @ core_rules @ function_rules

let find name = List.find_opt (fun r -> r.name = name) all

(* Largest templates first: the decompiler needs the most specific
   match before its subterms are considered individually. *)
let decompile_order =
  List.sort
    (fun a b -> compare (template_size b.tmpl) (template_size a.tmpl))
    all
