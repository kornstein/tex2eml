(* LaTeX AST -> pure EML.

   Every node is compiled bottom-up; when several rules match the same
   node, the smallest EML term (in RPN length) wins.  The translation is
   memoised on the AST, so shared subexpressions are compiled once. *)

exception Unsupported of string

let memo : (Ast.t, Eml.t) Hashtbl.t = Hashtbl.create 256

let rational_term r =
  if Rat.is_integer r then Rules.int_term (Rat.to_int r)
  else
    let n = Rat.numerator r and d = Rat.denominator r in
    Eml.div_ (Rules.int_term (Int64.to_int n)) (Rules.int_term (Int64.to_int d))

let rec compile_via_rules e =
  let best = ref None in
  List.iter
    (fun (r : Rules.rule) ->
      match Rules.match_pattern r.pat e with
      | None -> ()
      | Some bindings ->
          let subst =
            List.map (fun (i, ast) -> (i, compile ast)) bindings
          in
          let t = Rules.instantiate subst r.tmpl in
          let k = Eml.size t in
          match !best with
          | Some (_, k') when k' <= k -> ()
          | _ -> best := Some (t, k))
    Rules.all;
  match !best with
  | Some (t, _) -> t
  | None -> raise (Unsupported (Ast.to_string e))

and compile e =
  match Hashtbl.find_opt memo e with
  | Some t -> t
  | None ->
      let t =
        match e with
        | Ast.Num r -> rational_term r
        | Ast.Const c ->
            (match Rules.find c with
             | Some r -> Rules.instantiate [] r.tmpl
             | None -> raise (Unsupported ("constant " ^ c)))
        | Ast.Var v -> Eml.var v
        | Ast.Eml (a, b) -> Eml.Eml (compile a, compile b)
        | Ast.Root (n, a) ->
            Eml.pow_ (compile a) (rational_term (Rat.div Rat.one (Rat.of_int n)))
        | _ -> compile_via_rules e
      in
      Hashtbl.add memo e t;
      t

(* Public entry point: a fresh memo table per call keeps memory bounded
   for batch extraction. *)
let compile e =
  Hashtbl.reset memo;
  compile (Ast.fold e)
