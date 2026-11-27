(* Exhaustive RPN search for short EML expressions.

   The procedure mirrors the discovery step of the paper on a small
   scale: all postfix programs of length K over the terminals {1, x, y}
   and the binary operator E are enumerated, evaluated on a handful of
   complex points, and compared with a target function.  A match on
   several algebraically independent points is strong numerical evidence
   (under the Schanuel conjecture, as argued in the paper) that the two
   expressions are identical.

   The search is a discovery tool, not part of the compiler: every
   identity used by tex2eml is checked independently by `verify`.
   Complexity grows like Catalan(n) * 3^n, so the default bound is small;
   K = 15 takes seconds, K = 17 minutes. *)

type solution = { term : Eml.t; k : int }

let samples =
  [| (Cnum.make 0.71 0.29, Cnum.make 1.23 (-0.37));
     (Cnum.make 1.31 0.19, Cnum.make 0.61 0.53);
     (Cnum.make 0.43 (-0.62), Cnum.make 1.71 0.11);
     (Cnum.make 0.88 0.87, Cnum.make 0.77 (-0.24)) |]

let tolerance = 1e-9

(* Values outside this window make a candidate numerically fragile:
   huge constants can cancel and tiny ones can underflow, producing
   spurious matches that are not identities.  Rejecting such programs
   removed, for instance, the "K = 15" negations whose leading term is
   exp(e - exp(exp(e))) = 0 in double precision. *)
let magnitude_limit = 1e6

let guard v =
  let m = Cnum.abs v in
  if m > magnitude_limit || (m <> 0. && m < 1. /. magnitude_limit)
  then Cnum.make Float.nan 0.
  else v

let build_term prog len =
  let stack = ref [] in
  for i = 0 to len - 1 do
    match prog.(i) with
    | 3 ->
        (match !stack with
         | b :: a :: rest -> stack := Eml.Eml (a, b) :: rest
         | _ -> invalid_arg "build_term")
    | 0 -> stack := Eml.One :: !stack
    | 1 -> stack := Eml.Var "x" :: !stack
    | 2 -> stack := Eml.Var "y" :: !stack
    | _ -> invalid_arg "build_term"
  done;
  match !stack with [ t ] -> t | _ -> invalid_arg "build_term"

let terminal i tok =
  match tok with
  | 0 -> Cnum.one
  | 1 -> fst samples.(i)
  | _ -> snd samples.(i)

(* [search ~kmax ~target] returns the shortest programs, if any, whose
   value equals [target] on all sample points. *)
let search ~kmax ~target =
  let ns = Array.length samples in
  let target_values = Array.init ns (fun i -> target i) in
  let prog = Array.make (max kmax 3) 0 in
  let run len =
    let found = ref [] in
    let check stacks =
      let ok = ref true in
      for i = 0 to ns - 1 do
        match stacks.(i) with
        | [ v ] ->
            if not (Cnum.is_finite v) then ok := false
            else if Eval.error target_values.(i) v > tolerance then ok := false
        | _ -> ok := false
      done;
      if !ok then begin
        let t = build_term prog len in
        if not (List.exists (fun s -> Eml.equal s.term t) !found) then
          found := { term = t; k = len } :: !found
      end
    in
    (* The stack is a persistent list per sample: branches never corrupt
       each other's values, which a single mutable array would. *)
    let rec go pos stacks =
      let sp = List.length stacks.(0) in
      if pos = len then (if sp = 1 then check stacks)
      else if sp > (len - pos) + 1 then ()
      else begin
        if sp >= 2 then begin
          prog.(pos) <- 3;
          let stacks' =
            Array.map
              (function
                | b :: a :: rest ->
                    guard (Cnum.sub (Cnum.exp a) (Cnum.log b)) :: rest
                | _ -> [])
              stacks
          in
          go (pos + 1) stacks'
        end;
        if List.length !found < 8 then
          for tok = 0 to 2 do
            prog.(pos) <- tok;
            let stacks' = Array.mapi (fun i s -> terminal i tok :: s) stacks in
            go (pos + 1) stacks'
          done
      end
    in
    go 0 (Array.make ns []);
    List.rev !found
  in
  let rec loop len =
    if len > kmax then []
    else
      match run len with
      | [] -> loop (len + 2)
      | sols -> sols
  in
  loop 3
