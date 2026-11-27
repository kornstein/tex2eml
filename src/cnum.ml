(* Complex numbers on OCaml floats, with the principal branch of the
   logarithm.  EML is defined as eml(x,y) = exp(x) - ln(y); the paper
   notes that internal computations must be done over C (Euler's
   formula, ln(-1) = i*pi).  This module implements exactly that.

   Extended-real conventions used by the paper are kept: log 0 = -inf
   (real part) and exp(-inf) = 0, which IEEE 754 floating point already
   provides. *)

type t = { re : float; im : float }

let make re im = { re; im }
let of_float x = { re = x; im = 0. }
let of_rat r = of_float (Rat.to_float r)
let zero = of_float 0.
let one = of_float 1.
let i = make 0. 1.
let add a b = { re = a.re +. b.re; im = a.im +. b.im }
let sub a b = { re = a.re -. b.re; im = a.im -. b.im }
let neg a = { re = -.a.re; im = -.a.im }
let conj a = { re = a.re; im = -.a.im }

let mul a b =
  if a.im = 0. && b.im = 0. then { re = a.re *. b.re; im = 0. }
  else if a.im = 0. then { re = a.re *. b.re; im = a.re *. b.im }
  else if b.im = 0. then { re = a.re *. b.re; im = a.im *. b.re }
  else
    { re = (a.re *. b.re) -. (a.im *. b.im);
      im = (a.re *. b.im) +. (a.im *. b.re) }

let div a b =
  (* Smith's algorithm, numerically stable enough for validation. *)
  if Float.abs b.re >= Float.abs b.im then begin
    let r = b.im /. b.re in
    let d = b.re +. (b.im *. r) in
    { re = (a.re +. (a.im *. r)) /. d;
      im = (a.im -. (a.re *. r)) /. d }
  end else begin
    let r = b.re /. b.im in
    let d = (b.re *. r) +. b.im in
    { re = ((a.re *. r) +. a.im) /. d;
      im = ((a.im *. r) -. a.re) /. d }
  end

let norm2 a = (a.re *. a.re) +. (a.im *. a.im)
let abs a = Float.sqrt (norm2 a)
let arg a = Float.atan2 a.im a.re

let exp a =
  if a.im = 0. then { re = Float.exp a.re; im = 0. }
  else
    let e = Float.exp a.re in
    { re = e *. Float.cos a.im; im = e *. Float.sin a.im }

let log a =
  if a.re = 0. && a.im = 0. then { re = Float.neg_infinity; im = 0. }
  else
    let m = abs a in
    let l = if m = 0. then Float.neg_infinity else Float.log m in
    { re = l; im = arg a }

(* Principal power: a^b = exp(b log a). *)
let pow a b = exp (mul b (log a))

let is_finite a = Float.is_finite a.re && Float.is_finite a.im

let is_real ?(eps = 1e-9) a =
  Float.abs a.im <= eps *. (1. +. Float.abs a.re)

let equal a b = a.re = b.re && a.im = b.im

let to_string ?(digits = 12) a =
  let fmt x =
    if Float.is_nan x then "nan"
    else if x = Float.infinity then "inf"
    else if x = Float.neg_infinity then "-inf"
    else
      let s = Printf.sprintf "%.*g" digits x in
      if s = "-0" then "0" else s
  in
  if a.im = 0. then fmt a.re
  else if a.re = 0. then fmt a.im ^ "i"
  else if a.im < 0. then fmt a.re ^ " - " ^ fmt (-.a.im) ^ "i"
  else fmt a.re ^ " + " ^ fmt a.im ^ "i"
