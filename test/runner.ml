(* Self-contained test suite.  Run with `make test`. *)

let total = ref 0
let failures = ref 0

let check name ok =
  incr total;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL  %s\n" name
  end

let check_str name expected got =
  incr total;
  if expected <> got then begin
    incr failures;
    Printf.printf "FAIL  %s\n      expected: %s\n      got:      %s\n"
      name expected got
  end

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let parse s = Ast.fold (Latex_parser.parse s)
let eml_of s = Compile.compile (parse s)
let k s = Eml.size (eml_of s)

(* ------------------------------------------------------------------ *)
(* Exact arithmetic                                                    *)
(* ------------------------------------------------------------------ *)

let () =
  let open Rat in
  check "rat 1/3+1/6" (equal (add (of_ints 1 3) (of_ints 1 6)) half);
  check "rat 0.1+0.2" (equal (add (of_string "0.1") (of_string "0.2"))
                        (of_ints 3 10));
  check "rat 2/4 reduce" (equal (of_ints 2 4) half);
  check "rat pow" (equal (pow_int (of_ints 2 3) 3) (of_ints 8 27));
  check "rat decimal exponent" (equal (of_string "2.5e-3") (of_ints 1 400))

(* ------------------------------------------------------------------ *)
(* Parser                                                              *)
(* ------------------------------------------------------------------ *)

let () =
  check "parse precedence"
    (Ast.to_string (parse "x+y*z") = "(x+(y*z))");
  check "parse precedence 2"
    (Ast.to_string (parse "x*y+z") = "((x*y)+z)");
  check "parse implicit product"
    (Ast.to_string (parse "2\\pi r") = "((2*pi)*r)");
  check "parse function product"
    (Ast.to_string (parse "\\sin x \\cos y") = "(sin(x)*cos(y))");
  check "parse function argument"
    (Ast.to_string (parse "\\sin 2x") = "sin((2*x))");
  check "parse right associative power"
    (Ast.to_string (parse "x^{a^{b}}") = "(x^(a^b))");
  check "parse unary minus binds after power"
    (Ast.to_string (parse "-x^2") = "neg((x^2))");
  check "parse sqrt index" (Ast.to_string (parse "\\sqrt[3]{x}") = "root3(x)");
  check "parse log base" (Ast.to_string (parse "\\log_2 x") = "log(2,x)");
  check "parse inverse trig"
    (Ast.to_string (parse "\\sin^{-1} x") = "asin(x)");
  check "parse abs" (Ast.to_string (parse "|x|") = "abs(x)");
  check "parse subscript"
    (Ast.to_string (parse "a_{i+1}^2") = "(a_i+1^2)");
  check "parse relation"
    (let s = Latex_parser.parse_sentence "x = y" in
     s.rel = Some "=" && s.rhs <> None)

(* ------------------------------------------------------------------ *)
(* Compiler sizes (RPN length K)                                       *)
(* ------------------------------------------------------------------ *)

let () =
  let table =
    [ "e", 3; "0", 7; "1", 1; "2", 27; "-1", 17; "1/2", 43;
      "\\exp x", 3; "\\ln x", 7; "-x", 17; "x+y", 27; "x-y", 11;
      "x*y", 41; "x/y", 17; "x^y", 49; "\\sqrt{x}", 91;
      "i", 107; "\\pi", 185; "\\sin x", 511; "\\cos x", 381 ]
  in
  List.iter
    (fun (e, expected) ->
      let got = k e in
      incr total;
      if got <> expected then begin
        incr failures;
        Printf.printf "FAIL  size %s: expected %d, got %d\n" e expected got
      end)
    table

(* ------------------------------------------------------------------ *)
(* Numerical equivalence between LaTeX and EML                         *)
(* ------------------------------------------------------------------ *)

let numeric name latex x y =
  let ast = parse latex in
  let t = Compile.compile ast in
  let env = [ ("x", x); ("y", y) ] in
  let a = Eval.eval_ast env ast and b = Eval.eval_eml env t in
  incr total;
  let e = Eval.error a b in
  if not (e < 1e-9) then begin
    incr failures;
    Printf.printf "FAIL  numeric %s: error %.3g\n" name e
  end

let () =
  List.iter
    (fun (name, latex, x, y) -> numeric name latex x y)
    [ "add", "x+y", Cnum.make 0.7 0.31, Cnum.make 1.3 (-0.2);
      "sub", "x-y", Cnum.make 1.3 0.2, Cnum.make 0.6 0.4;
      "mul", "x*y", Cnum.make 0.9 (-0.4), Cnum.make 1.1 0.3;
      "div", "x/y", Cnum.make 0.8 0.6, Cnum.make 1.4 (-0.3);
      "pow", "x^y", Cnum.make 1.2 0.5, Cnum.make 0.7 (-0.4);
      "neg", "-x", Cnum.make 0.4 0.8, Cnum.of_float 0.;
      "exp", "\\exp x", Cnum.make 0.3 (-0.6), Cnum.of_float 0.;
      "ln", "\\ln x", Cnum.make 1.7 0.4, Cnum.of_float 0.;
      "log2", "\\log_2 x", Cnum.make 1.9 0.2, Cnum.of_float 0.;
      "sqrt", "\\sqrt{x}", Cnum.make 1.4 0.7, Cnum.of_float 0.;
      "sin", "\\sin x", Cnum.make 0.6 0.8, Cnum.of_float 0.;
      "cos", "\\cos x", Cnum.make 0.6 0.8, Cnum.of_float 0.;
      "tan", "\\tan x", Cnum.make 0.4 0.3, Cnum.of_float 0.;
      "asin", "\\arcsin x", Cnum.make 0.4 0.2, Cnum.of_float 0.;
      "acos", "\\arccos x", Cnum.make 0.4 0.2, Cnum.of_float 0.;
      "atan", "\\arctan x", Cnum.make 0.5 0.6, Cnum.of_float 0.;
      "sinh", "\\sinh x", Cnum.make 0.6 (-0.4), Cnum.of_float 0.;
      "cosh", "\\cosh x", Cnum.make 0.6 (-0.4), Cnum.of_float 0.;
      "tanh", "\\tanh x", Cnum.make 0.6 (-0.4), Cnum.of_float 0.;
      "asinh", "\\operatorname{arsinh}(x)", Cnum.make 0.6 0.5, Cnum.of_float 0.;
      "acosh", "\\operatorname{arcosh}(x)", Cnum.make 1.8 0., Cnum.of_float 0.;
      "atanh", "\\operatorname{artanh}(x)", Cnum.make 0.4 0.2, Cnum.of_float 0.;
      "sigmoid", "\\operatorname{sigmoid}(x)", Cnum.make 0.6 0.4, Cnum.of_float 0.;
      "abs", "|x|", Cnum.of_float (-1.7), Cnum.of_float 0.;
      "euler", "e^{i\\pi}", Cnum.of_float 0., Cnum.of_float 0.;
      "pi", "\\pi", Cnum.of_float 0., Cnum.of_float 0.;
      "i", "i", Cnum.of_float 0., Cnum.of_float 0.;
      "fraction", "\\frac{x+1}{2y}", Cnum.make 0.4 0.1, Cnum.make 1.2 (-0.3) ]

(* ------------------------------------------------------------------ *)
(* Round trip                                                          *)
(* ------------------------------------------------------------------ *)

let roundtrip latex =
  let t = eml_of latex in
  let tex = Decompile.to_latex t in
  let t2 = Compile.compile (parse tex) in
  incr total;
  if not (Eml.equal t t2) then begin
    incr failures;
    Printf.printf "FAIL  round trip %s -> %s\n" latex tex
  end

let () =
  List.iter roundtrip
    [ "x"; "0"; "2"; "-x"; "x+y"; "x-y"; "x*y"; "x/y"; "x^y";
      "\\sqrt{x}"; "\\exp x"; "\\ln x"; "\\log_2 x"; "\\sin x";
      "\\cos x"; "\\tan x"; "\\arcsin x"; "\\sinh x"; "\\cosh x";
      "\\tanh x"; "\\frac{x+1}{2y}"; "x^2+2x+1"; "\\pi"; "i"; "e";
      "\\sin x \\cos y"; "2\\pi r"; "\\left(\\frac{a}{b}\\right)^2" ]

(* ------------------------------------------------------------------ *)
(* EML readers                                                         *)
(* ------------------------------------------------------------------ *)

let () =
  let t = Eml.Eml (Eml.One, Eml.Var "x") in
  check "eml prefix" (Eml.equal (Eml_parse.parse "eml(1, x)") t);
  check "eml sexp" (Eml.equal (Eml_parse.parse "(eml 1 x)") t);
  check "eml rpn spaced" (Eml.equal (Eml_parse.parse "1 x E") t);
  check "eml rpn compact" (Eml.equal (Eml_parse.parse "1xE") t);
  check_str "eml rpn to tex" "\\ln\\left(x\\right)"
    (Decompile.to_latex (Eml_parse.parse "1 1 x E 1 E E"));
  check "eml errors" (try ignore (Eml_parse.parse "1 1"); false
                     with Eml_parse.Error _ -> true)

(* ------------------------------------------------------------------ *)
(* DAG rendering is topological                                        *)
(* ------------------------------------------------------------------ *)

let () =
  let dag = Eml.to_dag (eml_of "\\sin x + \\cos x") in
  let lines = String.split_on_char '\n' dag in
  let defined = Hashtbl.create 64 in
  let ok = ref true in
  List.iter
    (fun line ->
      let line = String.trim line in
      if line <> "" then begin
        match String.index_opt line '=' with
        | None -> ()
        | Some i ->
            let name = String.trim (String.sub line 0 i) in
            let rhs = String.sub line (i + 1) (String.length line - i - 1) in
            let refs = ref [] in
            String.iteri
              (fun j c ->
                if c = '%' then begin
                  let k = ref (j + 1) in
                  while !k < String.length rhs
                        && rhs.[!k] >= '0' && rhs.[!k] <= '9' do incr k done;
                  refs := String.sub rhs j (!k - j) :: !refs
                end)
              rhs;
            List.iter
              (fun r -> if not (Hashtbl.mem defined r) then ok := false)
              !refs;
            Hashtbl.replace defined name ()
      end)
    lines;
  check "dag topological" !ok

(* ------------------------------------------------------------------ *)
(* Identity table verification                                         *)
(* ------------------------------------------------------------------ *)

let () =
  let results = Verify.run ~samples:16 () in
  check "verify all rules"
    (List.for_all (fun (r : Verify.result) -> r.ok) results)

(* ------------------------------------------------------------------ *)
(* Document extraction                                                 *)
(* ------------------------------------------------------------------ *)

let () =
  let r = Extract.items (read_file "examples/basic.tex") in
  check "extract count" (List.length r.items = 7);
  check "extract no errors" (r.errors = []);
  let r = Extract.items (read_file "examples/document.tex") in
  check "extract reports the integral" (r.errors <> []);
  check "extract keeps the algebra" (List.length r.items >= 3)

(* ------------------------------------------------------------------ *)
(* Rejected inputs                                                     *)
(* ------------------------------------------------------------------ *)

let () =
  check "reject sum"
    (try ignore (parse "\\sum_{i=1}^{n} x_i"); false
     with Latex_parser.Error _ -> true);
  check "reject derivative"
    (try ignore (parse "\\frac{\\partial f}{\\partial x}"); false
     with Latex_parser.Error _ -> true);
  check "reject unknown command"
    (try ignore (parse "\\foo{x}"); false
     with Latex_parser.Error _ -> true);
  check "reject inf compile"
    (try ignore (eml_of "\\infty"); false
     with Compile.Unsupported _ -> true)

(* ------------------------------------------------------------------ *)

let () =
  Printf.printf "%d/%d checks passed\n" (!total - !failures) !total;
  if !failures > 0 then exit 1
