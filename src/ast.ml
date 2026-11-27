(* Surface syntax of a mathematical expression.

   The same type is produced by the LaTeX parser, consumed by the EML
   compiler and produced again by the EML decompiler.  It is deliberately
   small: it only contains the scientific-calculator basis of the paper
   (constants, arithmetic, powers, roots and the usual elementary
   functions). *)

type t =
  | Num of Rat.t
  | Const of string          (* "e", "pi", "i", "inf" *)
  | Var of string
  | Neg of t
  | Add of t * t
  | Sub of t * t
  | Mul of t * t
  | Div of t * t
  | Pow of t * t
  | Sqrt of t
  | Root of int * t          (* n-th root, n >= 2 *)
  | Fun of string * t list   (* "sin", "ln", "log" (base, arg), ... *)
  | Eml of t * t             (* only used when reading EML as input *)

let num = function n -> Num n
let zero = Num Rat.zero
let one = Num Rat.one

(* ------------------------------------------------------------------ *)
(* Basic queries                                                       *)
(* ------------------------------------------------------------------ *)

let rec vars acc = function
  | Num _ | Const _ -> acc
  | Var x -> if List.mem x acc then acc else x :: acc
  | Neg a | Sqrt a | Root (_, a) -> vars acc a
  | Add (a, b) | Sub (a, b) | Mul (a, b) | Div (a, b) | Pow (a, b)
  | Eml (a, b) -> vars (vars acc a) b
  | Fun (_, args) -> List.fold_left vars acc args

let variables e = List.rev (vars [] e)

let rec is_constant = function
  | Num _ | Const _ -> true
  | Var _ -> false
  | Neg a | Sqrt a | Root (_, a) -> is_constant a
  | Add (a, b) | Sub (a, b) | Mul (a, b) | Div (a, b) | Pow (a, b)
  | Eml (a, b) -> is_constant a && is_constant b
  | Fun (_, args) -> List.for_all is_constant args

(* ------------------------------------------------------------------ *)
(* Constant folding and elementary simplifications                     *)
(* ------------------------------------------------------------------ *)

let rec fold e =
  let e = map_fold e in
  match e with
  | Num _ | Const _ | Var _ -> e
  | Neg (Num n) -> Num (Rat.neg n)
  | Neg (Neg x) -> x
  | Add (Num a, Num b) -> Num (Rat.add a b)
  | Sub (Num a, Num b) -> Num (Rat.sub a b)
  | Mul (Num a, Num b) -> Num (Rat.mul a b)
  | Div (Num a, Num b) when not (Rat.is_zero b) -> Num (Rat.div a b)
  | Pow (Num a, Num b) when Rat.is_integer b ->
      (try Num (Rat.pow_int a (Rat.to_int b)) with _ -> e)
  | Add (Num a, x) when Rat.is_zero a -> x
  | Add (x, Num a) when Rat.is_zero a -> x
  | Sub (x, Num a) when Rat.is_zero a -> x
  | Sub (Num a, x) when Rat.is_zero a -> Neg x
  | Mul (Num a, _) when Rat.is_zero a -> zero
  | Mul (_, Num a) when Rat.is_zero a -> zero
  | Mul (Num a, x) when Rat.is_one a -> x
  | Mul (x, Num a) when Rat.is_one a -> x
  | Div (x, Num a) when Rat.is_one a -> x
  | Pow (_, Num a) when Rat.is_zero a -> one
  | Pow (x, Num a) when Rat.is_one a -> x
  | _ -> e

and map_fold = function
  | Num _ | Const _ | Var _ as e -> e
  | Neg a -> Neg (fold a)
  | Add (a, b) -> Add (fold a, fold b)
  | Sub (a, b) -> Sub (fold a, fold b)
  | Mul (a, b) -> Mul (fold a, fold b)
  | Div (a, b) -> Div (fold a, fold b)
  | Pow (a, b) -> Pow (fold a, fold b)
  | Sqrt a -> Sqrt (fold a)
  | Root (n, a) -> Root (n, fold a)
  | Fun (f, args) -> Fun (f, List.map fold args)
  | Eml (a, b) -> Eml (fold a, fold b)

(* ------------------------------------------------------------------ *)
(* LaTeX rendering                                                     *)
(* ------------------------------------------------------------------ *)

let greek =
  [ "alpha"; "beta"; "gamma"; "delta"; "epsilon"; "varepsilon"; "zeta";
    "eta"; "theta"; "vartheta"; "iota"; "kappa"; "lambda"; "mu"; "nu";
    "xi"; "omicron"; "pi"; "rho"; "varrho"; "sigma"; "varsigma"; "tau";
    "upsilon"; "phi"; "varphi"; "chi"; "psi"; "omega";
    "Gamma"; "Delta"; "Theta"; "Lambda"; "Xi"; "Pi"; "Sigma"; "Upsilon";
    "Phi"; "Psi"; "Omega" ]

let is_greek s = List.mem s greek

let var_to_latex s =
  let base_latex b =
    if is_greek b then "\\" ^ b
    else if String.length b = 1 then b
    else "\\mathrm{" ^ b ^ "}"
  in
  match String.index_opt s '_' with
  | Some i ->
      let base = String.sub s 0 i in
      let sub = String.sub s (i + 1) (String.length s - i - 1) in
      base_latex base ^ "_{" ^ sub ^ "}"
  | None -> base_latex s

(* precedence levels used by the pretty printer *)
let prec = function
  | Add _ | Sub _ -> 10
  | Neg _ -> 15
  | Mul _ | Div _ -> 20
  | Pow _ -> 30
  | _ -> 40

let parens s = "(" ^ s ^ ")"

let rec latex ?(p = 0) e =
  match e with
  | Num r ->
      if Rat.is_integer r then Int64.to_string (Rat.numerator r)
      else if Rat.sign r < 0 then "-" ^ latex ~p (Num (Rat.abs r))
      else
        "\\frac{" ^ Int64.to_string (Rat.numerator r)
        ^ "}{" ^ Int64.to_string (Rat.denominator r) ^ "}"
  | Const "e" -> "e"
  | Const "pi" -> "\\pi"
  | Const "i" -> "i"
  | Const "inf" -> "\\infty"
  | Const s -> "\\mathrm{" ^ s ^ "}"
  | Var x -> var_to_latex x
  | Neg a ->
      let s = "-" ^ latex ~p:15 a in
      if p > 15 then parens s else s
  | Add (a, b) ->
      let s = latex ~p:10 a ^ " + " ^ latex ~p:11 b in
      if p > 10 then parens s else s
  | Sub (a, b) ->
      let s = latex ~p:10 a ^ " - " ^ latex ~p:11 b in
      if p > 10 then parens s else s
  | Mul (a, b) ->
      let s = latex ~p:20 a ^ " \\, " ^ latex ~p:21 b in
      if p > 20 then parens s else s
  | Div (a, b) -> "\\frac{" ^ latex a ^ "}{" ^ latex b ^ "}"
  | Pow (a, b) ->
      let base = if prec a <= 30 then parens (latex a) else latex a in
      base ^ "^{" ^ latex b ^ "}"
  | Sqrt a -> "\\sqrt{" ^ latex a ^ "}"
  | Root (n, a) -> "\\sqrt[" ^ string_of_int n ^ "]{" ^ latex a ^ "}"
  | Fun (f, args) -> latex_fun f args
  | Eml (a, b) ->
      "\\operatorname{eml}\\left(" ^ latex a ^ ",\\," ^ latex b ^ "\\right)"

and latex_fun f args =
  let name =
    match f with
    | "asin" -> "\\arcsin"
    | "acos" -> "\\arccos"
    | "atan" -> "\\arctan"
    | "asinh" -> "\\operatorname{arsinh}"
    | "acosh" -> "\\operatorname{arcosh}"
    | "atanh" -> "\\operatorname{artanh}"
    | "sigmoid" -> "\\sigma"
    | _ -> "\\" ^ f
  in
  match f, args with
  | "abs", [ a ] -> "\\left|" ^ latex a ^ "\\right|"
  | "log", [ base; x ] -> "\\log_{" ^ latex base ^ "}\\left(" ^ latex x ^ "\\right)"
  | _, [ a ] -> name ^ "\\left(" ^ latex a ^ "\\right)"
  | _, _ ->
      name ^ "\\left(" ^ String.concat ",\\," (List.map (fun a -> latex a) args) ^ "\\right)"

(* ------------------------------------------------------------------ *)
(* Debug / canonical rendering                                         *)
(* ------------------------------------------------------------------ *)

let rec to_string = function
  | Num r -> Rat.to_string r
  | Const c -> c
  | Var x -> x
  | Neg a -> "neg(" ^ to_string a ^ ")"
  | Add (a, b) -> "(" ^ to_string a ^ "+" ^ to_string b ^ ")"
  | Sub (a, b) -> "(" ^ to_string a ^ "-" ^ to_string b ^ ")"
  | Mul (a, b) -> "(" ^ to_string a ^ "*" ^ to_string b ^ ")"
  | Div (a, b) -> "(" ^ to_string a ^ "/" ^ to_string b ^ ")"
  | Pow (a, b) -> "(" ^ to_string a ^ "^" ^ to_string b ^ ")"
  | Sqrt a -> "sqrt(" ^ to_string a ^ ")"
  | Root (n, a) -> "root" ^ string_of_int n ^ "(" ^ to_string a ^ ")"
  | Fun (f, args) -> f ^ "(" ^ String.concat "," (List.map to_string args) ^ ")"
  | Eml (a, b) -> "eml(" ^ to_string a ^ "," ^ to_string b ^ ")"
