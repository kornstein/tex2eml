(* Command-line interface. *)

type options = {
  mutable expr : string option;
  mutable format : string;
  mutable stats : bool;
  mutable quiet : bool;
  mutable sets : (string * Cnum.t) list;
  mutable eml_input : bool;
  mutable compare : bool;
  mutable samples : int;
  mutable seed : int;
  mutable kmax : int;
  mutable target : string option;
  mutable file : string option;
  mutable command : string;
}

let usage = {|tex2eml - LaTeX to EML (exp(x) - ln(y)) and back

Usage:
  tex2eml to-eml [options] [file]
  tex2eml to-tex [options] [file]
  tex2eml extract [options] file
  tex2eml eval  [options] [-e EXPR | file]
  tex2eml verify [options]
  tex2eml search --target EXPR [options]
  tex2eml rules
  tex2eml help

Commands:
  to-eml    translate a LaTeX expression into a pure EML tree
  to-tex    translate an EML expression back into LaTeX
  extract   translate every math segment of a LaTeX document
  eval      evaluate a LaTeX expression, or an EML tree with --eml
  verify    numerically check every identity of the compiler
  search    exhaustive RPN search for a short EML expression

Options:
  -e EXPR            use EXPR instead of a file or standard input
  -f, --format F     eml | sexp | rpn | rpn-long | dag | tex
  --stats            print size, depth and sharing on stderr
  --set x=1.5        bind a variable (eval; repeatable)
  --eml              the input of eval is EML, not LaTeX
  --compare          eval: compare the LaTeX and the compiled EML values
  --samples N        verify: number of sample points per rule (default 24)
  --seed N           verify: random seed
  --max-rpn N        search: largest RPN length to enumerate (default 15)
  --target EXPR      search: target expression in LaTeX
  --quiet            suppress non-essential diagnostics
  -h, --help         this message
  --version          version

Examples:
  tex2eml to-eml -e '\frac{x+1}{2y}'
  tex2eml to-eml --format dag -e '\sin x + \cos x'
  tex2eml to-tex -e 'eml(eml(x, 1), 1)'
  tex2eml eval -e '\sin(\pi/2)' --compare
  tex2eml verify
  tex2eml search --target 'x*y' --max-rpn 17
|}

let version = "tex2eml 1.0.0"

let die fmt =
  Printf.ksprintf (fun s -> prerr_endline ("tex2eml: " ^ s); exit 1) fmt

(* ------------------------------------------------------------------ *)
(* Small utilities                                                     *)
(* ------------------------------------------------------------------ *)

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let read_stdin () =
  let b = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_channel b stdin 4096
     done
   with End_of_file -> ());
  Buffer.contents b

let read_input opts =
  match opts.expr with
  | Some s -> s
  | None ->
      (match opts.file with
       | Some p -> read_file p
       | None -> read_stdin ())

let parse_complex s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then die "empty value in --set";
  if s.[n - 1] = 'i' then begin
    let body = String.trim (String.sub s 0 (n - 1)) in
    let rec split i =
      if i <= 0 then None
      else if s.[i] = '+' || s.[i] = '-' then Some i
      else split (i - 1)
    in
    match split (n - 2) with
    | Some i ->
        let re = float_of_string (String.trim (String.sub s 0 i)) in
        let ims = String.trim (String.sub s i (n - 1 - i)) in
        let ims = if ims = "+" then "1" else if ims = "-" then "-1" else ims in
        Cnum.make re (float_of_string ims)
    | None ->
        let ims =
          if body = "" || body = "+" then "1"
          else if body = "-" then "-1"
          else body
        in
        Cnum.make 0. (float_of_string ims)
  end else Cnum.make (float_of_string s) 0.

(* ------------------------------------------------------------------ *)
(* Argument parsing                                                    *)
(* ------------------------------------------------------------------ *)

let parse_args argv =
  let o = {
    expr = None; format = "eml"; stats = false; quiet = false; sets = [];
    eml_input = false; compare = false; samples = 24; seed = 20260323;
    kmax = 15; target = None; file = None; command = "help";
  } in
  let n = Array.length argv in
  if n < 2 then (print_string usage; exit 0);
  o.command <- argv.(1);
  let i = ref 2 in
  let next () =
    if !i + 1 >= n then die "option %s expects a value" argv.(!i);
    incr i;
    argv.(!i)
  in
  while !i < n do
    let a = argv.(!i) in
    (match a with
     | "-e" -> o.expr <- Some (next ())
     | "-f" | "--format" -> o.format <- next ()
     | "--stats" -> o.stats <- true
     | "--quiet" -> o.quiet <- true
     | "--eml" -> o.eml_input <- true
     | "--compare" -> o.compare <- true
     | "--set" ->
         let v = next () in
         (match String.index_opt v '=' with
          | Some k ->
              let name = String.sub v 0 k in
              let value = String.sub v (k + 1) (String.length v - k - 1) in
              o.sets <- (name, parse_complex value) :: o.sets
          | None -> die "--set expects name=value")
     | "--samples" -> o.samples <- int_of_string (next ())
     | "--seed" -> o.seed <- int_of_string (next ())
     | "--max-rpn" -> o.kmax <- int_of_string (next ())
     | "--target" -> o.target <- Some (next ())
     | "-h" | "--help" -> print_string usage; exit 0
     | "--version" -> print_endline version; exit 0
     | _ ->
         if String.length a > 0 && a.[0] = '-' && a <> "-" then
           die "unknown option %s" a
         else o.file <- Some a);
    incr i
  done;
  o

(* ------------------------------------------------------------------ *)
(* Commands                                                            *)
(* ------------------------------------------------------------------ *)

let stats_line t =
  Printf.eprintf "size=%d eml_nodes=%d depth=%d shared=%d vars=%s\n"
    (Eml.size t) (Eml.eml_nodes t) (Eml.depth t) (Eml.shared_size t)
    (match Eml.variables t with [] -> "-" | vs -> String.concat "," vs)

let compile_source src =
  let s = Latex_parser.parse_sentence ~source:src src in
  match s.rel with
  | None -> Compile.compile s.lhs
  | Some r ->
      die "the input is a relation (%s); use `tex2eml extract` for equations" r

let cmd_to_eml o =
  let src = read_input o in
  let t = compile_source src in
  let out =
    match o.format with
    | "eml" -> Eml.to_string t ^ "\n"
    | "sexp" -> Eml.to_sexp t ^ "\n"
    | "rpn" -> Eml.to_rpn_compact t ^ "\n"
    | "rpn-long" -> Eml.to_rpn t ^ "\n"
    | "dag" -> Eml.to_dag t
    | "tex" -> Decompile.to_latex t ^ "\n"
    | f -> die "unknown format %s" f
  in
  print_string out;
  if o.stats then stats_line t;
  if not o.quiet && o.format = "eml" && Eml.size t > 2000 then
    Printf.eprintf
      "tex2eml: warning: K=%d tokens; --format dag prints the shared circuit\n"
      (Eml.size t)

let cmd_to_tex o =
  let src = read_input o in
  let t =
    try Eml_parse.parse src
    with Eml_parse.Error m -> die "invalid EML input: %s" m
  in
  print_endline (Decompile.to_latex t)

let cmd_extract o =
  let src =
    match o.file with
    | Some p -> read_file p
    | None -> read_stdin ()
  in
  let r = Extract.items src in
  List.iter
    (fun (i : Extract.item) ->
      match i.relation, i.right with
      | Some rel, Some right ->
          Printf.printf "line %d [%s] %s %s %s\n" i.line i.env i.left rel right
      | _ -> Printf.printf "line %d [%s] %s\n" i.line i.env i.left)
    r.items;
  if not o.quiet then
    List.iter
      (fun (line, msg) ->
        Printf.eprintf "tex2eml: extraction, line %d: %s\n" line msg)
      r.errors

let cmd_eval o =
  let src = read_input o in
  let env = List.rev o.sets in
  if o.eml_input then begin
    let t =
      try Eml_parse.parse src
      with Eml_parse.Error m -> die "invalid EML input: %s" m
    in
    let v = Eval.eval_eml env t in
    print_endline (Cnum.to_string v);
    if o.stats then stats_line t
  end else begin
    let ast = Latex_parser.parse src in
    let ast = Ast.fold ast in
    let v = Eval.eval_ast env ast in
    print_endline (Cnum.to_string v);
    if o.compare then begin
      let t = Compile.compile ast in
      let w = Eval.eval_eml env t in
      Printf.eprintf "eml=%s error=%.3g size=%d\n"
        (Cnum.to_string w) (Eval.error v w) (Eml.size t)
    end;
    if o.stats then begin
      let t = Compile.compile ast in
      stats_line t
    end
  end

let cmd_verify o =
  let results = Verify.run ~samples:o.samples ~seed:o.seed () in
  Verify.print results;
  let bad = List.filter (fun r -> not r.Verify.ok) results in
  if bad <> [] then begin
    Printf.eprintf "tex2eml: %d rule(s) failed numerical verification\n"
      (List.length bad);
    exit 1
  end

let cmd_search o =
  let target_src =
    match o.target with
    | Some t -> t
    | None -> die "search needs --target EXPR"
  in
  let ast = Latex_parser.parse target_src in
  let target i =
    let x, y = Search.samples.(i) in
    Eval.eval_ast [ ("x", x); ("y", y) ] ast
  in
  let k_compiled = Eml.size (Compile.compile ast) in
  Printf.printf "target: %s (compiler K=%d)\n" target_src k_compiled;
  let sols = Search.search ~kmax:o.kmax ~target in
  if sols = [] then
    Printf.printf "no expression of RPN length <= %d found\n" o.kmax
  else
    List.iter
      (fun s ->
        let err =
          let m = ref 0.0 in
          Array.iteri
            (fun _ (x, y) ->
              let expected = Eval.eval_ast [ ("x", x); ("y", y) ] ast in
              let got = Eval.eval_eml [ ("x", x); ("y", y) ] s.Search.term in
              let e = Eval.error expected got in
              if e > !m then m := e)
            Search.samples;
          !m
        in
        Printf.printf "K=%d error=%.3g  %s\n" s.Search.k err
          (Eml.to_string s.term))
      sols

let cmd_rules () =
  Printf.printf "%-10s %8s  %s\n" "rule" "K" "pattern";
  List.iter
    (fun (r : Rules.rule) ->
      let n =
        let rec max_hole acc = function
          | Rules.PHole i -> max acc i
          | Rules.PNum _ | Rules.PConst _ | Rules.PVar _ -> acc
          | Rules.PNeg a -> max_hole acc a
          | Rules.PAdd (a, b) | Rules.PSub (a, b) | Rules.PMul (a, b)
          | Rules.PDiv (a, b) | Rules.PPow (a, b) | Rules.PEml (a, b) ->
              max_hole (max_hole acc a) b
          | Rules.PSqrt a -> max_hole acc a
          | Rules.PRoot (_, a) -> max_hole acc a
          | Rules.PFun (_, ps) -> List.fold_left max_hole acc ps
        in
        max_hole (-1) r.pat + 1
      in
      let ast =
        Rules.ast_of_pattern
          ~hole:(fun i -> Ast.Var (Printf.sprintf "x%d" i)) r.pat
      in
      let k =
        Eml.size
          (Rules.instantiate
             (List.init n (fun i -> (i, Eml.Var (Printf.sprintf "x%d" i))))
             r.tmpl)
      in
      Printf.printf "%-10s %8d  %s\n" r.name k (Ast.latex ast))
    Rules.all

let main () =
  let argv = Sys.argv in
  if Array.length argv < 2 then (print_string usage; exit 0);
  match argv.(1) with
  | "help" | "-h" | "--help" -> print_string usage
  | "--version" -> print_endline version
  | _ ->
      let o = parse_args argv in
      (try
         match o.command with
         | "to-eml" | "compile" -> cmd_to_eml o
         | "to-tex" | "decompile" -> cmd_to_tex o
         | "extract" -> cmd_extract o
         | "eval" -> cmd_eval o
         | "verify" -> cmd_verify o
         | "search" -> cmd_search o
         | "rules" -> cmd_rules ()
         | c -> die "unknown command %s (try `tex2eml help`)" c
       with
       | Latex_parser.Error m -> die "%s" m
       | Compile.Unsupported m -> die "unsupported expression: %s" m
       | Rat.Overflow -> die "numeric literal out of range"
       | Eval.Unbound v -> die "unbound variable %s (use --set %s=...)" v v
       | Sys_error m -> die "%s" m
       | Failure m -> die "%s" m
       | Invalid_argument m -> die "%s" m)
