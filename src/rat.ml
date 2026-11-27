(* Exact rational arithmetic on 64-bit integers.

   The converter needs exact rational exponents and exact rational
   constants (1/2, 2/3, ...).  Floating point would make the emitted
   EML trees depend on rounding, so all literals are kept as reduced
   fractions.  Arithmetic raises [Overflow] instead of silently
   wrapping; the CLI turns that into a diagnostic. *)

exception Overflow

type t = { num : int64; den : int64 }

let zero = { num = 0L; den = 1L }
let one = { num = 1L; den = 1L }
let two = { num = 2L; den = 1L }
let half = { num = 1L; den = 2L }

(* ------------------------------------------------------------------ *)
(* Checked integer operations                                          *)
(* ------------------------------------------------------------------ *)

let checked_add a b =
  let r = Int64.add a b in
  if (b > 0L && r < a) || (b < 0L && r > a) then raise Overflow else r

let checked_mul a b =
  if a = 0L || b = 0L then 0L
  else
    let r = Int64.mul a b in
    if Int64.div r b <> a then raise Overflow else r

let checked_neg a =
  if a = Int64.min_int then raise Overflow else Int64.neg a

let gcd64 a b =
  let rec loop a b = if b = 0L then a else loop b (Int64.rem a b) in
  loop (Int64.abs a) (Int64.abs b)

let normalize n d =
  if d = 0L then invalid_arg "Rat.normalize: zero denominator";
  let n, d = if d < 0L then (checked_neg n, checked_neg d) else (n, d) in
  let g = gcd64 n d in
  if g = 0L then zero
  else { num = Int64.div n g; den = Int64.div d g }

(* ------------------------------------------------------------------ *)
(* Constructors and tests                                              *)
(* ------------------------------------------------------------------ *)

let of_int64 n = { num = n; den = 1L }
let of_int n = { num = Int64.of_int n; den = 1L }
let of_ints n d = normalize (Int64.of_int n) (Int64.of_int d)
let is_zero x = x.num = 0L
let is_one x = x.num = 1L && x.den = 1L
let is_integer x = x.den = 1L
let sign x = if x.num = 0L then 0 else if x.num > 0L then 1 else -1
let equal x y = x.num = y.num && x.den = y.den
let numerator x = x.num
let denominator x = x.den
let compare x y =
  Int64.compare (checked_mul x.num y.den) (checked_mul y.num x.den)
let abs x = if x.num < 0L then { x with num = checked_neg x.num } else x

(* ------------------------------------------------------------------ *)
(* Arithmetic                                                          *)
(* ------------------------------------------------------------------ *)

let neg x = { x with num = checked_neg x.num }

let add x y =
  let g = gcd64 x.den y.den in
  let xd = Int64.div x.den g and yd = Int64.div y.den g in
  let n = checked_add (checked_mul x.num yd) (checked_mul y.num xd) in
  normalize n (checked_mul x.den yd)

let sub x y = add x (neg y)

let mul x y =
  if is_zero x || is_zero y then zero
  else begin
    let g1 = gcd64 x.num y.den and g2 = gcd64 y.num x.den in
    let a = Int64.div x.num g1 and b = Int64.div y.den g1 in
    let c = Int64.div y.num g2 and d = Int64.div x.den g2 in
    normalize (checked_mul a c) (checked_mul b d)
  end

let inv x =
  if is_zero x then invalid_arg "Rat.inv: zero";
  if x.num < 0L then { num = checked_neg x.den; den = checked_neg x.num }
  else { num = x.den; den = x.num }

let div x y =
  if is_zero y then invalid_arg "Rat.div: zero divisor";
  mul x (inv y)

let rec pow_int x n =
  if n = 0 then one
  else if n < 0 then pow_int (inv x) (-n)
  else
    let rec loop acc base n =
      if n = 0 then acc
      else
        let acc = if n land 1 = 1 then mul acc base else acc in
        loop acc (mul base base) (n lsr 1)
    in
    loop one x n

(* ------------------------------------------------------------------ *)
(* Conversions                                                         *)
(* ------------------------------------------------------------------ *)

let to_float x = Int64.to_float x.num /. Int64.to_float x.den

let to_int x =
  if x.den <> 1L then invalid_arg "Rat.to_int: not an integer";
  Int64.to_int x.num

let to_string x =
  if x.den = 1L then Int64.to_string x.num
  else Int64.to_string x.num ^ "/" ^ Int64.to_string x.den

(* Parse a decimal literal such as "12", "-3.25", "2.5e-3".
   Only exact decimal values are accepted (binary floats are not). *)
let of_string s =
  let n = String.length s in
  if n = 0 then invalid_arg "Rat.of_string: empty";
  let i = ref 0 in
  let sign = ref 1 in
  if s.[!i] = '+' then incr i
  else if s.[!i] = '-' then (sign := -1; incr i);
  let digits = Buffer.create 16 in
  let scale = ref 0 in
  let exp10 = ref 0 in
  let seen_dot = ref false in
  while !i < n && (s.[!i] >= '0' && s.[!i] <= '9') do
    Buffer.add_char digits s.[!i];
    if !seen_dot then incr scale;
    incr i
  done;
  if !i < n && s.[!i] = '.' then begin
    seen_dot := true;
    incr i;
    while !i < n && (s.[!i] >= '0' && s.[!i] <= '9') do
      Buffer.add_char digits s.[!i];
      incr scale;
      incr i
    done
  end;
  if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then begin
    incr i;
    let esign = ref 1 in
    if !i < n && s.[!i] = '+' then incr i
    else if !i < n && s.[!i] = '-' then (esign := -1; incr i);
    let e = ref 0 in
    while !i < n && (s.[!i] >= '0' && s.[!i] <= '9') do
      e := (!e * 10) + (Char.code s.[!i] - Char.code '0');
      incr i
    done;
    exp10 := !esign * !e
  end;
  if !i <> n then invalid_arg ("Rat.of_string: " ^ s);
  let digits = Buffer.contents digits in
  if digits = "" then invalid_arg ("Rat.of_string: " ^ s);
  let num = Int64.of_string digits in
  let num = if !sign < 0 then checked_neg num else num in
  let e = !exp10 - !scale in
  if e >= 0 then
    let rec p10 acc k = if k = 0 then acc else p10 (checked_mul acc 10L) (k - 1) in
    normalize (checked_mul num (p10 1L e)) 1L
  else
    let rec p10 acc k = if k = 0 then acc else p10 (checked_mul acc 10L) (k - 1) in
    normalize num (p10 1L (-e))
