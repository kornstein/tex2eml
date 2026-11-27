(* Numerical semantics.

   Both the surface AST and the EML tree are evaluated over C with the
   principal branch of the logarithm.  Real-valued inputs therefore
   produce real-valued results whenever the identity is defined, but
   intermediates may be complex (Euler's formula), exactly as in the
   paper. *)

exception Unbound of string

type env = (string * Cnum.t) list

let find env x =
  match List.assoc_opt x env with
  | Some v -> v
  | None -> raise (Unbound x)

let one = Cnum.one
let two = Cnum.of_float 2.

let rec eval_ast env e =
  match e with
  | Ast.Num r -> Cnum.of_rat r
  | Ast.Const "e" -> Cnum.exp Cnum.one
  | Ast.Const "pi" -> Cnum.of_float Float.pi
  | Ast.Const "i" -> Cnum.i
  | Ast.Const "inf" -> Cnum.make Float.infinity 0.
  | Ast.Const c -> raise (Unbound c)
  | Ast.Var x -> find env x
  | Ast.Neg a -> Cnum.neg (eval_ast env a)
  | Ast.Add (a, b) -> Cnum.add (eval_ast env a) (eval_ast env b)
  | Ast.Sub (a, b) -> Cnum.sub (eval_ast env a) (eval_ast env b)
  | Ast.Mul (a, b) -> Cnum.mul (eval_ast env a) (eval_ast env b)
  | Ast.Div (a, b) -> Cnum.div (eval_ast env a) (eval_ast env b)
  | Ast.Pow (a, b) -> Cnum.pow (eval_ast env a) (eval_ast env b)
  | Ast.Sqrt a -> Cnum.pow (eval_ast env a) (Cnum.of_float 0.5)
  | Ast.Root (n, a) -> Cnum.pow (eval_ast env a) (Cnum.of_float (1. /. float_of_int n))
  | Ast.Fun (f, args) -> eval_fun env f (List.map (eval_ast env) args)
  | Ast.Eml (a, b) -> eval_eml_values (eval_ast env a) (eval_ast env b)

and eval_fun env f args =
  match f, args with
  | "exp", [ z ] -> Cnum.exp z
  | "ln", [ z ] -> Cnum.log z
  | "log", [ b; z ] -> Cnum.div (Cnum.log z) (Cnum.log b)
  | "sin", [ z ] ->
      let iz = Cnum.mul Cnum.i z in
      Cnum.div (Cnum.sub (Cnum.exp iz) (Cnum.exp (Cnum.neg iz)))
        (Cnum.mul two Cnum.i)
  | "cos", [ z ] ->
      let iz = Cnum.mul Cnum.i z in
      Cnum.div (Cnum.add (Cnum.exp iz) (Cnum.exp (Cnum.neg iz))) two
  | "tan", [ z ] -> Cnum.div (eval_fun env "sin" [ z ]) (eval_fun env "cos" [ z ])
  | "cot", [ z ] -> Cnum.div (eval_fun env "cos" [ z ]) (eval_fun env "sin" [ z ])
  | "sec", [ z ] -> Cnum.div Cnum.one (eval_fun env "cos" [ z ])
  | "csc", [ z ] -> Cnum.div Cnum.one (eval_fun env "sin" [ z ])
  | "sinh", [ z ] ->
      Cnum.div (Cnum.sub (Cnum.exp z) (Cnum.exp (Cnum.neg z))) two
  | "cosh", [ z ] ->
      Cnum.div (Cnum.add (Cnum.exp z) (Cnum.exp (Cnum.neg z))) two
  | "tanh", [ z ] -> Cnum.div (eval_fun env "sinh" [ z ]) (eval_fun env "cosh" [ z ])
  | "coth", [ z ] -> Cnum.div (eval_fun env "cosh" [ z ]) (eval_fun env "sinh" [ z ])
  | "asin", [ z ] ->
      let iz = Cnum.mul Cnum.i z in
      let root = Cnum.pow (Cnum.sub Cnum.one (Cnum.mul z z)) (Cnum.of_float 0.5) in
      Cnum.mul (Cnum.neg Cnum.i) (Cnum.log (Cnum.add iz root))
  | "acos", [ z ] ->
      Cnum.sub (Cnum.div (Cnum.of_float Float.pi) two)
        (eval_fun env "asin" [ z ])
  | "atan", [ z ] ->
      let iz = Cnum.mul Cnum.i z in
      Cnum.mul (Cnum.div Cnum.i two)
        (Cnum.log (Cnum.div (Cnum.sub Cnum.one iz) (Cnum.add Cnum.one iz)))
  | "asinh", [ z ] ->
      Cnum.log (Cnum.add z (Cnum.pow (Cnum.add (Cnum.mul z z) Cnum.one) (Cnum.of_float 0.5)))
  | "acosh", [ z ] ->
      Cnum.log (Cnum.add z (Cnum.pow (Cnum.sub (Cnum.mul z z) Cnum.one) (Cnum.of_float 0.5)))
  | "atanh", [ z ] ->
      Cnum.mul (Cnum.of_float 0.5)
        (Cnum.log (Cnum.div (Cnum.add Cnum.one z) (Cnum.sub Cnum.one z)))
  | "sigmoid", [ z ] ->
      Cnum.div Cnum.one (Cnum.add Cnum.one (Cnum.exp (Cnum.neg z)))
  | "abs", [ z ] -> Cnum.of_float (Cnum.abs z)
  | _ -> raise (Unbound f)

and eval_eml_values a b = Cnum.sub (Cnum.exp a) (Cnum.log b)

let rec eval_eml env t =
  match t with
  | Eml.One -> Cnum.one
  | Eml.Var x -> find env x
  | Eml.Eml (a, b) -> eval_eml_values (eval_eml env a) (eval_eml env b)

(* Absolute and relative discrepancy, with a scale that avoids division
   by zero. *)
let error expected got =
  let diff = Cnum.abs (Cnum.sub expected got) in
  if Float.is_nan diff then Float.infinity
  else diff /. (1. +. Cnum.abs expected)
