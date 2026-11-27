(* EML -> surface AST, by matching the templates of the identity table.

   The decompiler is the inverse of the compiler: the table is the same,
   read from right to left.  Any subterm that is not recognised is kept
   as an explicit [eml] node, so the output is always a faithful
   expression; it is only "nicer" when a known identity applies. *)

let rec decompile (t : Eml.t) : Ast.t =
  match try_rules t with
  | Some ast -> ast
  | None ->
      (match t with
       | Eml.One -> Ast.Num Rat.one
       | Eml.Var v -> Ast.Var v
       | Eml.Eml (a, b) -> Ast.Eml (decompile a, decompile b))

and try_rules t =
  let rec scan = function
    | [] -> None
    | r :: rest ->
        (match Rules.match_template r.Rules.tmpl t with
         | Some bindings ->
             let ast =
               Rules.ast_of_pattern ~hole:(fun i ->
                   match List.assoc_opt i bindings with
                   | Some sub -> decompile sub
                   | None -> Ast.Var (Printf.sprintf "_h%d" i))
                 r.Rules.pat
             in
             Some ast
         | None -> scan rest)
  in
  scan Rules.decompile_order

let to_latex t = Ast.latex (Ast.fold (decompile t))

let to_ast t = Ast.fold (decompile t)
