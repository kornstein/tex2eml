(* Recursive-descent parser for the documented LaTeX subset.

   Precedence, from loosest to tightest:

       + -  <  juxtaposition, * /  <  unary -  <  ^  <  atoms

   Function application follows the usual LaTeX reading: [\sin 2x] is
   sin(2x), while [\sin x \cos y] is sin(x) cos(y).  An explicit \cdot
   ends a function argument, so [\sin x \cdot \cos y] keeps its usual
   meaning. *)

open Latex_lexer

exception Error of string

type state = { toks : token array; mutable pos : int; src : string;
               mutable abs_depth : int }

type sentence = { lhs : Ast.t; rel : string option; rhs : Ast.t option }

let peek st = st.toks.(st.pos).k
let peek_pos st = st.toks.(st.pos).pos

let advance st =
  if st.pos < Array.length st.toks - 1 then st.pos <- st.pos + 1

let fail st msg =
  let p = peek_pos st in
  let line = ref 1 and col = ref 1 in
  let stop = min p (String.length st.src) in
  for i = 0 to stop - 1 do
    if st.src.[i] = '\n' then (incr line; col := 1) else incr col
  done;
  raise
    (Error
       (Printf.sprintf "line %d, column %d: %s (at %s)" !line !col msg
          (describe (peek st))))

let expect st k msg = if peek st = k then advance st else fail st msg

(* ------------------------------------------------------------------ *)
(* Vocabulary                                                          *)
(* ------------------------------------------------------------------ *)

let unary_functions =
  [ "exp"; "ln"; "sin"; "cos"; "tan"; "cot"; "sec"; "csc";
    "arcsin"; "arccos"; "arctan"; "asin"; "acos"; "atan";
    "sinh"; "cosh"; "tanh"; "coth";
    "arsinh"; "arcosh"; "artanh"; "asinh"; "acosh"; "atanh";
    "sigmoid" ]

let canon_fun = function
  | "arcsin" | "asin" -> "asin"
  | "arccos" | "acos" -> "acos"
  | "arctan" | "atan" -> "atan"
  | "arsinh" | "asinh" -> "asinh"
  | "arcosh" | "acosh" -> "acosh"
  | "artanh" | "atanh" -> "atanh"
  | f -> f

let inverse_of = function
  | "sin" -> "asin" | "cos" -> "acos" | "tan" -> "atan"
  | "sinh" -> "asinh" | "cosh" -> "acosh" | "tanh" -> "atanh"
  | _ -> ""

let operator_commands = [ "cdot"; "times"; "ast"; "div" ]

let structural_commands =
  [ "right"; "end"; "begin"; "label"; "nonumber"; "notag"; "tag";
    "limits"; "nolimits"; "displaystyle"; "textstyle"; "scriptstyle";
    "quad"; "qquad"; "hfill"; "\\" ]

let is_function_cmd = function
  | Cmd c -> List.mem c unary_functions || c = "log" || c = "lg" || c = "eml"
  | _ -> false

let starts_factor st k =
  match k with
  | Pipe -> st.abs_depth = 0
  | Num _ | Letter _ | Paren_l | Brace_l | Bracket_l -> true
  | Cmd c ->
      not (List.mem c structural_commands)
      && not (List.mem c operator_commands)
  | _ -> false

(* ------------------------------------------------------------------ *)
(* Parsing                                                             *)
(* ------------------------------------------------------------------ *)

let rec parse_expr st =
  let a = parse_term st in
  let rec loop a =
    match peek st with
    | Plus -> advance st; loop (Ast.Add (a, parse_term st))
    | Minus -> advance st; loop (Ast.Sub (a, parse_term st))
    | _ -> a
  in
  loop a

and parse_term st =
  let a = parse_unary st in
  let rec loop a =
    match peek st with
    | Star -> advance st; loop (Ast.Mul (a, parse_unary st))
    | Slash -> advance st; loop (Ast.Div (a, parse_unary st))
    | k when starts_factor st k -> loop (Ast.Mul (a, parse_unary st))
    | _ -> a
  in
  loop a

and parse_unary st =
  match peek st with
  | Minus -> advance st; Ast.Neg (parse_unary st)
  | Plus -> advance st; parse_unary st
  | _ -> parse_power st

and parse_power st =
  let base = parse_postfix st in
  match peek st with
  | Caret -> advance st; Ast.Pow (base, parse_script st)
  | _ -> base

and parse_postfix st =
  let a = parse_atom st in
  let rec loop e =
    match peek st with
    | Underscore ->
        advance st;
        let s = parse_subscript st in
        loop (subscript e s)
    | Caret -> advance st; loop (Ast.Pow (e, parse_script st))
    | _ -> e
  in
  loop a

(* x_i is a variable name, not arithmetic: subscripts are labels. *)
and subscript e s =
  match e with
  | Ast.Var v -> Ast.Var (v ^ "_" ^ s)
  | Ast.Const c -> Ast.Var (c ^ "_" ^ s)
  | _ -> e

and parse_script st =
  match peek st with
  | Brace_l ->
      advance st;
      let e = parse_expr st in
      expect st Brace_r "expected } after superscript";
      Ast.fold e
  | Minus -> advance st; Ast.Neg (parse_script st)
  | _ -> Ast.fold (parse_power st)

(* Subscript of a plain atom: x_i, x_1, x_{max}.  Subscripts are not
   arithmetic; they are merged into the variable name. *)
and parse_subscript st =
  match peek st with
  | Brace_l ->
      advance st;
      let b = Buffer.create 8 in
      while peek st <> Brace_r && peek st <> Eof do
        (match peek st with
         | Letter c -> Buffer.add_char b c
         | Num s -> Buffer.add_string b s
         | Cmd c -> Buffer.add_string b c
         | Comma -> Buffer.add_char b ','
         | Minus -> Buffer.add_char b '-'
         | Plus -> Buffer.add_char b '+'
         | Slash -> Buffer.add_char b '/'
         | Star -> Buffer.add_char b '*'
         | Rel r -> Buffer.add_string b r
         | _ -> ());
        advance st
      done;
      expect st Brace_r "expected } after subscript";
      Buffer.contents b
  | Letter c -> advance st; String.make 1 c
  | Num s -> advance st; s
  | _ -> fail st "expected a subscript"

and parse_atom st =
  match peek st with
  | Num s ->
      advance st;
      (try Ast.Num (Rat.of_string s)
       with _ -> fail st ("number out of range: " ^ s))
  | Letter c ->
      advance st;
      (match c with
       | 'e' -> Ast.Const "e"
       | 'i' -> Ast.Const "i"
       | _ -> Ast.Var (String.make 1 c))
  | Brace_l ->
      advance st;
      let e = parse_expr st in
      expect st Brace_r "expected }";
      e
  | Paren_l ->
      advance st;
      let e = parse_expr st in
      expect st Paren_r "expected )";
      e
  | Bracket_l ->
      advance st;
      let e = parse_expr st in
      expect st Bracket_r "expected ]";
      e
  | Pipe ->
      advance st;
      st.abs_depth <- st.abs_depth + 1;
      let e = parse_expr st in
      st.abs_depth <- st.abs_depth - 1;
      expect st Pipe "expected closing |";
      Ast.Fun ("abs", [ e ])
  | Cmd name -> parse_command st name
  | _ -> fail st "expected an expression"

and parse_command st name =
  match name with
  | "frac" | "dfrac" | "tfrac" ->
      advance st;
      let a = parse_arg st in
      let b = parse_arg st in
      Ast.Div (a, b)
  | "sqrt" ->
      advance st;
      let index =
        match peek st with
        | Bracket_l ->
            advance st;
            let n =
              match peek st with
              | Num s -> advance st; int_of_string s
              | _ -> fail st "expected an integer root index"
            in
            expect st Bracket_r "expected ] after root index";
            n
        | _ -> 2
      in
      let a = parse_arg st in
      if index = 2 then Ast.Sqrt a else Ast.Root (index, a)
  | "left" ->
      advance st;
      let opening = peek st in
      advance st;
      let e = parse_expr st in
      (match peek st with
       | Cmd "right" -> advance st
       | _ -> fail st "expected \\right");
      let closing = peek st in
      advance st;
      if closing = Pipe || opening = Pipe then Ast.Fun ("abs", [ e ]) else e
  | "right" -> fail st "unmatched \\right"
  | "mathrm" | "operatorname" | "mathit" | "mathbf" | "mathsf" | "mathtt" ->
      advance st;
      let text = parse_text_group st in
      if text = "e" then Ast.Const "e"
      else if text = "i" then Ast.Const "i"
      else if text = "pi" then Ast.Const "pi"
      else if text = "eml" then parse_eml_call st
      else if List.mem text unary_functions || text = "log" || text = "lg" then
        parse_function_tail st (canon_fun text)
      else if Ast.is_greek text then Ast.Var text
      else Ast.Var text
  | "text" ->
      fail st "\\text{...} is not an elementary expression"
  | "pi" -> advance st; Ast.Const "pi"
  | "infty" -> advance st; Ast.Const "inf"
  | "eml" -> advance st; parse_eml_call st
  | "partial" ->
      fail st "derivative notation (\\partial) is outside the supported subset"
  | "sum" | "prod" | "int" | "iint" | "iiint" | "oint" | "lim" | "limsup"
  | "liminf" | "sup" | "inf" | "max" | "min" ->
      fail st ("\\" ^ name ^ " is not an elementary function of the subset")
  | "begin" | "end" ->
      fail st ("environment \\" ^ name ^ " is not allowed inside an expression")
  | "cdot" | "times" | "ast" | "div" ->
      fail st ("unexpected operator \\" ^ name)
  | _ ->
      if Ast.is_greek name then (advance st; Ast.Var name)
      else if List.mem name unary_functions then
        (advance st; parse_function_tail st (canon_fun name))
      else if name = "log" || name = "lg" then
        (advance st; parse_function_tail st name)
      else fail st ("unknown command \\" ^ name)

and parse_arg st =
  match peek st with
  | Brace_l ->
      advance st;
      let e = parse_expr st in
      expect st Brace_r "expected }";
      e
  | _ -> parse_unary st

and parse_text_group st =
  expect st Brace_l "expected {";
  let b = Buffer.create 8 in
  while peek st <> Brace_r && peek st <> Eof do
    (match peek st with
     | Letter c -> Buffer.add_char b c
     | Num s -> Buffer.add_string b s
     | Cmd c -> Buffer.add_string b c
     | _ -> ());
    advance st
  done;
  expect st Brace_r "expected }";
  Buffer.contents b

(* \operatorname{eml}(a,b) and \eml(a,b) read back as the EML node. *)
and parse_eml_call st =
  expect st Paren_l "expected ( after eml";
  let a = parse_expr st in
  expect st Comma "expected , between the two EML arguments";
  let b = parse_expr st in
  expect st Paren_r "expected ) after the EML arguments";
  Ast.Eml (a, b)

(* Function application: scripts before the argument, then the
   argument itself. *)
and parse_function_tail st name =
  let post = ref None and base = ref None in
  let rec scripts () =
    match peek st with
    | Caret -> advance st; post := Some (parse_script st); scripts ()
    | Underscore -> advance st; base := Some (parse_script st); scripts ()
    | _ -> ()
  in
  scripts ();
  let arg =
    if peek st = Paren_l then begin
      advance st;
      let e = parse_expr st in
      expect st Paren_r "expected )";
      e
    end else if starts_factor st (peek st) then
      parse_fun_argument st
    else fail st ("missing argument for \\" ^ name)
  in
  let node =
    if name = "eml" then Ast.Eml (arg, Ast.Num Rat.one)
    else if name = "log" then
      match !base with
      | Some b -> Ast.Fun ("log", [ b; arg ])
      | None -> Ast.Fun ("ln", [ arg ])
    else if name = "lg" then Ast.Fun ("log", [ Ast.Num (Rat.of_int 10); arg ])
    else begin
      let f = canon_fun name in
      match !post with
      | Some (Ast.Num r) when Rat.equal r (Rat.of_int (-1)) ->
          let inv = inverse_of f in
          if inv <> "" then Ast.Fun (inv, [ arg ])
          else Ast.Pow (Ast.Fun (f, [ arg ]), Ast.Num r)
      | Some p -> Ast.Pow (Ast.Fun (f, [ arg ]), p)
      | None -> Ast.Fun (f, [ arg ])
    end
  in
  node

(* A function argument is a juxtaposition product.  It stops before an
   explicit operator and before another function application, so that
   \sin x \cos y parses as sin(x) cos(y). *)
and parse_fun_argument st =
  let first = parse_unary st in
  let rec loop acc =
    match peek st with
    | k when starts_factor st k && not (is_function_cmd k) ->
        loop (Ast.Mul (acc, parse_unary st))
    | _ -> acc
  in
  loop first

(* ------------------------------------------------------------------ *)
(* Entry points                                                        *)
(* ------------------------------------------------------------------ *)

let parse_sentence ?(source = "") src =
  ignore source;
  let st = { toks = tokenize src; pos = 0; src; abs_depth = 0 } in
  let lhs = parse_expr st in
  let result =
    match peek st with
    | Rel r ->
        advance st;
        let rhs = parse_expr st in
        { lhs; rel = Some r; rhs = Some rhs }
    | Eof -> { lhs; rel = None; rhs = None }
    | _ -> fail st "unexpected token after the expression"
  in
  (match peek st with
   | Eof -> ()
   | Amp -> fail st "unexpected alignment marker &"
   | _ -> fail st "unexpected trailing token");
  result

let parse ?source src =
  let s = parse_sentence ?source src in
  match s.rel with
  | None -> s.lhs
  | Some _ ->
      raise
        (Error
           ("a relation was found; use `extract` or split both sides explicitly"))

let parse_string s = parse s
