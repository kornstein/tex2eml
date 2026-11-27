(* Tokenizer for the LaTeX subset documented in docs/LATEX-SUBSET.md.

   The lexer is deliberately tolerant about spacing and presentation
   commands (\, \; \quad, \left, \right, ...) and strict about
   mathematical structure.  Every token carries its byte offset so the
   parser can report line and column. *)

type kind =
  | Num of string
  | Letter of char
  | Cmd of string
  | Brace_l | Brace_r
  | Paren_l | Paren_r
  | Bracket_l | Bracket_r
  | Caret | Underscore
  | Plus | Minus | Star | Slash
  | Rel of string
  | Comma | Bang | Pipe | Amp | Colon | Semicolon | Prime
  | Eof

type token = { k : kind; pos : int }

let describe = function
  | Num s -> "number " ^ s
  | Letter c -> Printf.sprintf "letter %c" c
  | Cmd c -> "\\" ^ c
  | Brace_l -> "{"
  | Brace_r -> "}"
  | Paren_l -> "("
  | Paren_r -> ")"
  | Bracket_l -> "["
  | Bracket_r -> "]"
  | Caret -> "^"
  | Underscore -> "_"
  | Plus -> "+"
  | Minus -> "-"
  | Star -> "*"
  | Slash -> "/"
  | Rel r -> r
  | Comma -> ","
  | Bang -> "!"
  | Pipe -> "|"
  | Amp -> "&"
  | Colon -> ":"
  | Semicolon -> ";"
  | Prime -> "'"
  | Eof -> "end of input"

let is_letter = function
  | 'a' .. 'z' | 'A' .. 'Z' -> true
  | _ -> false

let is_digit = function '0' .. '9' -> true | _ -> false

let relation_commands =
  [ "le", "\\le"; "leq", "\\le"; "ge", "\\ge"; "geq", "\\ge";
    "ne", "\\ne"; "neq", "\\ne"; "lt", "<"; "gt", ">";
    "approx", "\\approx"; "sim", "\\sim"; "simeq", "\\simeq";
    "equiv", "\\equiv"; "to", "\\to"; "rightarrow", "\\to";
    "Rightarrow", "\\Rightarrow"; "implies", "\\implies";
    "in", "\\in"; "subset", "\\subset"; "propto", "\\propto" ]

let skipped_commands =
  [ "quad"; "qquad"; "enspace"; "thinspace"; "medspace"; "thickspace";
    "negthinspace"; "!"; ","; ";"; ":"; " " ]

(* A backslash command that only changes spacing is not emitted. *)
let is_skipped_symbol c =
  c = ',' || c = ';' || c = ':' || c = '!' || c = ' ' || c = '~'

let tokenize src =
  let n = String.length src in
  let toks = ref [] in
  let add k pos = toks := { k; pos } :: !toks in
  let i = ref 0 in
  let skip_comment () =
    while !i < n && src.[!i] <> '\n' do incr i done
  in
  while !i < n do
    let c = src.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then incr i
    else if c = '%' then skip_comment ()
    else if c = '\\' then begin
      let start = !i in
      incr i;
      if !i >= n then add Eof start
      else if is_letter src.[!i] then begin
        let j = ref !i in
        while !j < n && is_letter src.[!j] do incr j done;
        let name = String.sub src !i (!j - !i) in
        i := !j;
        if List.mem name skipped_commands then ()
        else
          match List.assoc_opt name relation_commands with
          | Some r -> add (Rel r) start
          | None ->
              (match name with
               | "cdot" | "times" | "ast" -> add Star start
               | "div" -> add Slash start
               | _ -> add (Cmd name) start)
      end else begin
        let c = src.[!i] in
        incr i;
        if is_skipped_symbol c then ()
        else match c with
          | '{' -> add Brace_l start
          | '}' -> add Brace_r start
          | '|' -> add Pipe start
          | '%' -> ()
          | '\\' -> add (Cmd "\\\\") start
          | '&' -> add Amp start
          | _ -> add (Cmd (String.make 1 c)) start
      end
    end
    else begin
      let start = !i in
      if is_digit c || (c = '.' && !i + 1 < n && is_digit src.[!i + 1]) then begin
        let j = ref !i in
        while !j < n && is_digit src.[!j] do incr j done;
        if !j < n && src.[!j] = '.' then begin
          incr j;
          while !j < n && is_digit src.[!j] do incr j done
        end;
        let s = String.sub src !i (!j - !i) in
        i := !j;
        add (Num s) start
      end else begin
        incr i;
        match c with
        | '{' -> add Brace_l start
        | '}' -> add Brace_r start
        | '(' -> add Paren_l start
        | ')' -> add Paren_r start
        | '[' -> add Bracket_l start
        | ']' -> add Bracket_r start
        | '^' -> add Caret start
        | '_' -> add Underscore start
        | '+' -> add Plus start
        | '-' -> add Minus start
        | '*' -> add Star start
        | '/' -> add Slash start
        | '=' -> add (Rel "=") start
        | '<' -> add (Rel "<") start
        | '>' -> add (Rel ">") start
        | ',' -> add Comma start
        | '!' -> add Bang start
        | '|' -> add Pipe start
        | '&' -> add Amp start
        | ':' -> add Colon start
        | ';' -> add Semicolon start
        | '\'' -> add Prime start
        | '~' -> ()
        | _ ->
            if is_letter c then add (Letter c) start
            else add (Cmd (String.make 1 c)) start
      end
    end
  done;
  add Eof n;
  Array.of_list (List.rev !toks)
