(* Numerical validation of the identity table.

   Every rule is instantiated twice: once as a surface AST (its pattern,
   with holes as variables), once as an EML tree (its template).  Both
   are evaluated on pseudo-random points of a domain adapted to the
   rule, and the maximum discrepancy is reported.  This is the same
   sampling argument used in the paper to sieve candidate identities. *)

type result = {
  name : string;
  k : int;
  samples : int;
  skipped : int;
  max_error : float;
  ok : bool;
}

let max_hole_of_pattern p =
  let rec go acc = function
    | Rules.PHole i -> max acc i
    | Rules.PNum _ | Rules.PConst _ | Rules.PVar _ -> acc
    | Rules.PNeg a -> go acc a
    | Rules.PAdd (a, b) | Rules.PSub (a, b) | Rules.PMul (a, b)
    | Rules.PDiv (a, b) | Rules.PPow (a, b) | Rules.PEml (a, b) ->
        go (go acc a) b
    | Rules.PSqrt a -> go acc a
    | Rules.PRoot (_, a) -> go acc a
    | Rules.PFun (_, ps) -> List.fold_left go acc ps
  in
  go (-1) p

(* Real intervals for rules whose complex form is branch-sensitive. *)
let real_interval name =
  match name with
  | "asin" | "acos" | "atanh" -> Some (-0.85, 0.85)
  | "acosh" -> Some (1.15, 3.0)
  | "atan" | "asinh" | "abs" -> Some (-2.0, 2.0)
  | "ln" | "log" | "sqrt" | "div" | "pow" -> Some (0.2, 2.0)
  | "tan" | "cot" -> Some (-1.2, 1.2)
  | _ -> None

let run ?(samples = 24) ?(seed = 20260323) () =
  let rng = Random.State.make [| seed |] in
  let fmin = 0.2 and fmax = 2.0 and imax = 0.7 in
  List.map
    (fun (r : Rules.rule) ->
      let n = max_hole_of_pattern r.pat + 1 in
      let ast =
        Rules.ast_of_pattern
          ~hole:(fun i -> Ast.Var (Printf.sprintf "h%d" i))
          r.pat
      in
      let eml =
        Rules.instantiate
          (List.init n (fun i -> (i, Eml.Var (Printf.sprintf "h%d" i))))
          r.tmpl
      in
      let count = if n = 0 then 1 else samples in
      let tested = ref 0 and skipped = ref 0 and worst = ref 0.0 in
      for _ = 1 to count do
        let env =
          List.init n (fun i ->
              let v =
                match real_interval r.name with
                | Some (a, b) ->
                    let x = a +. (Random.State.float rng 1.0 *. (b -. a)) in
                    Cnum.make x 0.
                | None ->
                    let re = fmin +. (Random.State.float rng 1.0 *. (fmax -. fmin)) in
                    let im = -.imax +. (Random.State.float rng 1.0 *. (2. *. imax)) in
                    Cnum.make re im
              in
              (Printf.sprintf "h%d" i, v))
        in
        let expected = Eval.eval_ast env ast in
        let got = Eval.eval_eml env eml in
        if not (Cnum.is_finite expected && Cnum.is_finite got) then
          incr skipped
        else begin
          incr tested;
          let e = Eval.error expected got in
          if e > !worst then worst := e
        end
      done;
      { name = r.name;
        k = Eml.size
              (Rules.instantiate
                 (List.init n (fun i -> (i, Eml.Var "x")))
                 r.tmpl);
        samples = !tested;
        skipped = !skipped;
        max_error = !worst;
        ok = !tested > 0 && !worst < 1e-8 })
    Rules.all

let print results =
  Printf.printf "%-10s %8s %8s %8s %12s  %s\n"
    "rule" "K" "points" "skipped" "max error" "status";
  List.iter
    (fun r ->
      Printf.printf "%-10s %8d %8d %8d %12.3g  %s\n"
        r.name r.k r.samples r.skipped r.max_error
        (if r.ok then "ok" else "FAIL"))
    results
