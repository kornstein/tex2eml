(* Reader for EML text.

   Three accepted syntaxes:

     eml(eml(x, 1), 1)        prefix / functional
     (eml (eml x 1) 1)        s-expression
     1 1 x E 1 E E            postfix (RPN), spaced or compact

   Compact RPN is the notation used in the paper ("11xE1EE"). *)

exception Error of string

type tok = Lparen | Rparen | Comma | Ident of string

let tokenize s =
  let n = String.length s in
  let toks = ref [] in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then incr i
    else if c = '(' then (toks := Lparen :: !toks; incr i)
    else if c = ')' then (toks := Rparen :: !toks; incr i)
    else if c = ',' then (toks := Comma :: !toks; incr i)
    else begin
      let j = ref !i in
      while !j < n
            && (match s.[!j] with
                | ' ' | '\t' | '\n' | '\r' | '(' | ')' | ',' -> false
                | _ -> true)
      do incr j done;
      toks := Ident (String.sub s !i (!j - !i)) :: !toks;
      i := !j
    end
  done;
  Array.of_list (List.rev !toks)

let parse_prefix s =
  let toks = tokenize s in
  let pos = ref 0 in
  let peek () = if !pos < Array.length toks then Some toks.(!pos) else None in
  let advance () = incr pos in
  let rec expr () =
    match peek () with
    | Some (Ident "1") -> advance (); Eml.One
    | Some (Ident name)
      when String.lowercase_ascii name = "eml" || name = "E" ->
        advance ();
        (match peek () with
         | Some Lparen -> advance ()
         | _ -> ());
        let a = expr () in
        (match peek () with Some Comma -> advance () | _ -> ());
        let b = expr () in
        (match peek () with Some Rparen -> advance () | _ -> ());
        Eml.Eml (a, b)
    | Some Lparen ->
        advance ();
        let e = expr () in
        (match peek () with Some Rparen -> advance () | _ -> ());
        e
    | Some (Ident name) -> advance (); Eml.Var name
    | _ -> raise (Error "expected an EML expression")
  in
  let e = expr () in
  if !pos <> Array.length toks then raise (Error "trailing input");
  e

let parse_rpn s =
  let parts =
    let spaced =
      String.exists (fun c -> c = ' ' || c = '\t' || c = '\n') s
    in
    if spaced then
      String.split_on_char ' ' s
      |> List.concat_map (String.split_on_char '\t')
      |> List.filter (fun x -> x <> "")
    else
      List.init (String.length s) (fun i -> String.make 1 s.[i])
  in
  let stack = ref [] in
  let pop () =
    match !stack with
    | x :: rest -> stack := rest; x
    | [] -> raise (Error "RPN stack underflow")
  in
  List.iter
    (fun p ->
      if p = "E" || String.lowercase_ascii p = "eml" then begin
        let b = pop () in
        let a = pop () in
        stack := Eml.Eml (a, b) :: !stack
      end else if p = "1" then stack := Eml.One :: !stack
      else stack := Eml.Var p :: !stack)
    parts;
  match !stack with
  | [ e ] -> e
  | _ -> raise (Error "RPN program does not reduce to a single expression")

let parse s =
  let s = String.trim s in
  if s = "" then raise (Error "empty EML input")
  else if String.exists (fun c -> c = '(') s then parse_prefix s
  else parse_rpn s
