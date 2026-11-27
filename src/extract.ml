(* Extraction of mathematical segments from a LaTeX document.

   Supported delimiters: $...$, $$...$$, \(...\), \[...\], and the
   numbered/unnumbered display environments of the amsmath family.
   Equations are split at relations; alignment tabs are ignored. *)

type item = {
  line : int;
  env : string;
  relation : string option;
  left : string;          (* EML *)
  right : string option;  (* EML, when a relation is present *)
}

type result = { items : item list; errors : (int * string) list }

let math_environments =
  [ "equation"; "equation*"; "displaymath"; "math";
    "align"; "align*"; "gather"; "gather*"; "multline"; "multline*";
    "eqnarray"; "eqnarray*"; "split"; "aligned"; "cases"; "array" ]

let line_of s pos =
  let n = min pos (String.length s) in
  let line = ref 1 in
  for i = 0 to n - 1 do
    if s.[i] = '\n' then incr line
  done;
  !line

let find_from s pat start =
  let n = String.length s and m = String.length pat in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = pat then Some i
    else go (i + 1)
  in
  go start

let strip_comments s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    if s.[!i] = '\\' && !i + 1 < n then begin
      Buffer.add_char b s.[!i];
      Buffer.add_char b s.[!i + 1];
      i := !i + 2
    end else if s.[!i] = '%' then begin
      while !i < n && s.[!i] <> '\n' do incr i done
    end else begin
      Buffer.add_char b s.[!i];
      incr i
    end
  done;
  Buffer.contents b

(* Remove presentation commands that make no sense in an expression. *)
let clean s =
  let strip_cmd name s =
    let rec go s =
      match find_from s ("\\" ^ name) 0 with
      | None -> s
      | Some i ->
          let j = i + 1 + String.length name in
          if j < String.length s && s.[j] = '{' then begin
            let k =
              match find_from s "}" (j + 1) with
              | Some k -> k + 1
              | None -> String.length s
            in
            go (String.sub s 0 i ^ String.sub s k (String.length s - k))
          end else if j + 1 < String.length s && s.[j] = '*' then
            go (String.sub s 0 i ^ String.sub s (j + 1) (String.length s - j - 1))
          else go (String.sub s 0 i ^ String.sub s j (String.length s - j))
    in
    go s
  in
  let s = strip_cmd "label" s in
  let s = strip_cmd "tag" s in
  let s = strip_cmd "nonumber" s in
  let s = strip_cmd "notag" s in
  s

(* Split at the first top-level relation.  Token positions index the
   original string, and the canonical relation text has the same length
   as the source command, so the right-hand side can be cut exactly. *)
let split_relation s =
  let toks = Latex_lexer.tokenize s in
  let depth = ref 0 in
  let found = ref None in
  Array.iter
    (fun (t : Latex_lexer.token) ->
      match t.k with
      | Latex_lexer.Brace_l -> incr depth
      | Latex_lexer.Brace_r -> decr depth
      | Latex_lexer.Rel r when !depth = 0 && !found = None ->
          found := Some (t.pos, r)
      | _ -> ())
    toks;
  match !found with
  | None -> None
  | Some (pos, rel) ->
      let left = String.sub s 0 pos in
      let right =
        String.sub s (pos + String.length rel)
          (String.length s - pos - String.length rel)
      in
      Some (left, rel, right)

let compile_cell line env cell errors =
  let cell = String.trim cell in
  if cell = "" then None
  else
    let parse_side side =
      try
        let ast = Latex_parser.parse ~source:side side in
        Some (Eml.to_string (Compile.compile ast))
      with
      | Latex_parser.Error msg ->
          errors := (line, msg) :: !errors;
          None
      | Compile.Unsupported msg ->
          errors := (line, "unsupported expression: " ^ msg) :: !errors;
          None
      | Rat.Overflow ->
          errors := (line, "numeric literal out of range") :: !errors;
          None
    in
    try
      let s = Latex_parser.parse_sentence ~source:cell cell in
      let left = Eml.to_string (Compile.compile s.lhs) in
      let right = Option.map (fun r -> Eml.to_string (Compile.compile r)) s.rhs in
      Some { line; env; relation = s.rel; left; right }
    with
    | Latex_parser.Error _ | Compile.Unsupported _ | Rat.Overflow ->
        (* A side may be outside the subset while the other side is
           elementary (an integral equal to a closed form, typically).
           Split at the relation and keep whatever compiles. *)
        match split_relation cell with
        | Some (l, rel, r) ->
            let pl = parse_side l and pr = parse_side r in
            (match pl, pr with
             | Some left, Some right ->
                 Some { line; env; relation = Some rel; left; right = Some right }
             | Some left, None ->
                 Some { line; env; relation = None; left; right = None }
             | None, Some right ->
                 Some { line; env; relation = None; left = right; right = None }
             | None, None -> None)
        | None ->
            (match parse_side cell with
             | Some left -> Some { line; env; relation = None; left; right = None }
             | None -> None)

let split_rows text =
  let n = String.length text in
  let rows = ref [] in
  let start = ref 0 in
  let i = ref 0 in
  while !i < n do
    if !i + 1 < n && text.[!i] = '\\' && text.[!i + 1] = '\\' then begin
      rows := (String.sub text !start (!i - !start), !start) :: !rows;
      i := !i + 2;
      start := !i
    end else incr i
  done;
  rows := (String.sub text !start (n - !start), !start) :: !rows;
  List.rev !rows

let process_math base_line env content errors =
  let content = clean (strip_comments content) in
  List.filter_map
    (fun (row, offset) ->
      let row = String.map (fun c -> if c = '&' then ' ' else c) row in
      compile_cell (base_line + line_of content offset - 1) env row errors)
    (split_rows content)

let items source =
  let src = strip_comments source in
  let n = String.length src in
  let out = ref [] and errors = ref [] in
  let add it = out := it :: !out in
  let process start len env =
    let content = String.sub src start len in
    let base = line_of src start in
    List.iter add (process_math base env content errors)
  in
  let i = ref 0 in
  while !i < n do
    if src.[!i] = '\\' && !i + 1 < n then begin
      match src.[!i + 1] with
      | '(' ->
          (match find_from src "\\)" (!i + 2) with
           | Some j ->
               process (!i + 2) (j - !i - 2) "inline";
               i := j + 2
           | None -> incr i)
      | '[' ->
          (match find_from src "\\]" (!i + 2) with
           | Some j ->
               process (!i + 2) (j - !i - 2) "display";
               i := j + 2
           | None -> incr i)
      | 'b' when String.length src > !i + 7
                 && String.sub src !i 7 = "\\begin{" ->
          (match find_from src "}" (!i + 7) with
           | Some j ->
               let name = String.sub src (!i + 7) (j - !i - 7) in
               if List.mem name math_environments then
                 (match find_from src ("\\end{" ^ name ^ "}") (j + 1) with
                  | Some k ->
                      let start = j + 1 in
                      process start (k - start) name;
                      i := k + String.length name + 6
                  | None -> i := j + 1)
               else i := j + 1
           | None -> incr i)
      | _ -> i := !i + 2
    end
    else if src.[!i] = '$' then begin
      if !i + 1 < n && src.[!i + 1] = '$' then begin
        match find_from src "$$" (!i + 2) with
        | Some j ->
            process (!i + 2) (j - !i - 2) "display";
            i := j + 2
        | None -> i := !i + 2
      end else begin
        match find_from src "$" (!i + 1) with
        | Some j ->
            process (!i + 1) (j - !i - 1) "inline";
            i := j + 1
        | None -> i := !i + 1
      end
    end
    else incr i
  done;
  { items = List.rev !out; errors = List.rev !errors }
