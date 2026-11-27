# Derivations of the identity table

This document records the algebraic derivation of every rule used by
the compiler. The notation is

```
EML(a, b) = exp(a) - ln(b)
```

and `K` is the RPN length of the resulting tree, equivalently its
number of nodes. All logarithms are the principal branch over the
complex numbers; the extended-real conventions `ln 0 = -inf` and
`exp(-inf) = 0` are used, as in the paper.

## 1. Bricks

| identity | derivation | K |
|---|---|---:|
| `e = EML(1,1)` | `e^1 - ln 1 = e` | 3 |
| `0 = ln 1` | `EML(1, EML(EML(1,1),1))` | 7 |
| `exp x = EML(x,1)` | `e^x - ln 1 = e^x` | 3 |
| `ln x = EML(1, EML(EML(1,x),1))` | below | 7 |

For the logarithm, set `u = EML(1,x) = e - ln x`. Then

```
EML(u, 1) = exp(e - ln x) - 0 = e^e / x
EML(1, e^e/x) = e - ln(e^e/x) = e - (e - ln x) = ln x
```

so `ln x = EML(1, EML(EML(1,x),1))`, which is the identity of the
paper.

The zero is simply `ln 1`; written out, its tree is
`EML(1, EML(EML(1,1),1))`. The constant `e` and the operator give the
whole basis, so no numeric terminal other than `1` is ever emitted.

## 2. Arithmetic

### Negation

```
-x = 0 - x = EML(ln 0, exp x)
```

because `EML(ln 0, e^x) = exp(ln 0) - ln(e^x) = 0 - x`. With `ln 0`
interpreted as `-inf`, `exp(-inf) = 0` and the term is finite. The tree
has `K = 17` for a leaf argument; the paper's prototype compiler uses
`K = 57` for negation, and its exhaustive search finds `K = 15`.

### Subtraction

```
a - b = EML(ln a, exp b)
```

since `exp(ln a) = a` and `ln(exp b) = b`. In RPN terms this adds one
node to the two conversions: `K = K(a) + K(b) + 9`, hence `K = 11` for
two leaves. This is the optimum reported by the paper's exhaustive
search, and a substantial improvement over its prototype compiler
(`K = 83`).

### Addition

```
a + b = a - (-b)
```

which uses negation followed by subtraction: `K = K(a) + K(b) + 25`,
hence `K = 27` for leaves, the same value as the paper's prototype
compiler. The exhaustive search of the paper finds `K = 19`; that form
is not used here because it was not reproduced by `tex2eml search`
within its default bound.

### Multiplication

```
a * b = exp(ln a + ln b)
```

`K = K(a) + K(b) + 39`, hence `K = 41` for leaves (paper's prototype
compiler: 41; exhaustive search: 17).

### Division

```
a / b = exp(ln a - ln b) = exp(EML(ln ln a, b))
```

The second equality uses `ln(exp b) = b` to remove one logarithm:

```
EML(ln ln a, b) = exp(ln ln a) - ln b = ln a - ln b
```

so `K = K(a) + K(b) + 15`, hence `K = 17` for leaves. This equals the
optimum reported by the paper's exhaustive search and improves on its
prototype compiler (`K = 105`).

### Powers and roots

```
a ^ b = exp(b * ln a)
```

`K = K(a) + K(b) + 47`, hence `K = 49` for leaves (paper: 49).
Square roots and n-th roots are powers:

```
sqrt(a) = a ^ (1/2)
root_n(a) = a ^ (1/n)
```

## 3. Constants

| constant | definition | K |
|---|---|---:|
| `i` | `(-1)^(1/2) = exp(ln(-1)/2) = exp(i pi/2)` | 107 |
| `pi` | `-i ln(-1) = -i (i pi)` | 185 |
| `1/2` | `1 / 2` by the division rule | 43 |

The paper's prototype compiler reports `K = 131` for `i` and `K = 193`
for `pi`; the shorter forms here come from using the improved division
rule to build `1/2` and from a leaner negation. The imaginary unit is
built before pi, so the two definitions are not circular:

```
half  = div(1, 2)
i     = pow(-1, half)
pi    = mul(neg i, ln(-1))
```

Numerically, `exp(ln(-1)) = exp(i pi) = -1`, so `pow(-1,1/2)` is the
principal square root of `-1`, and `-i ln(-1) = -i * i pi = pi`.

## 4. Trigonometric functions

With `i` and the exponential at hand, Euler's formula gives

```
sin z = (e^{iz} - e^{-iz}) / (2i)
cos z = (e^{iz} + e^{-iz}) / 2
tan z = sin z / cos z
cot z = cos z / sin z
sec z = 1 / cos z
csc z = 1 / sin z
```

Sizes for a leaf argument: `sin` K = 511, `cos` K = 381, `tan` K = 907.
The trees are large, as noted in the paper; the shared DAG is much
smaller (`sin x` has 72 distinct nodes).

## 5. Inverse trigonometric functions

```
arcsin z = -i ln(iz + sqrt(1 - z^2))
arccos z = pi/2 - arcsin z
arctan z = (i/2) ln((1 - iz) / (1 + iz))
```

## 6. Hyperbolic functions and inverses

```
sinh z = (e^z - e^{-z}) / 2
cosh z = (e^z + e^{-z}) / 2
tanh z = sinh z / cosh z
coth z = cosh z / sinh z
asinh z = ln(z + sqrt(z^2 + 1))
acosh z = ln(z + sqrt(z^2 - 1))
atanh z = (1/2) ln((1 + z) / (1 - z))
sigmoid z = 1 / (1 + e^{-z})
```

The absolute value is translated by the real identity
`|x| = sqrt(x^2)`; see the limitations in the README.

## 7. Sizes

| rule | K (leaf arguments) |
|---|---:|
| `1` | 1 |
| `x` | 1 |
| `0` | 7 |
| `e` | 3 |
| `exp` | 3 |
| `ln` | 7 |
| `-x` | 17 |
| `x - y` | 11 |
| `x + y` | 27 |
| `x * y` | 41 |
| `x / y` | 17 |
| `x ^ y` | 49 |
| `sqrt x` | 91 |
| `-1` | 17 |
| `2` | 27 |
| `1/2` | 43 |
| `i` | 107 |
| `pi` | 185 |
| `sin x` | 511 |
| `cos x` | 381 |
| `tan x` | 907 |
| `arcsin x` | 515 |
| `arccos x` | 751 |
| `arctan x` | 539 |
| `sinh x` | 73 |
| `cosh x` | 89 |
| `tanh x` | 177 |
| `asinh x` | 223 |
| `acosh x` | 207 |
| `atanh x` | 141 |
| `sigmoid x` | 61 |

## 8. Branch cuts and exceptional points

Every rule is an identity of analytic functions on the principal sheet.
Two remarks are needed for numerical use.

1. The logarithm is defined with a cut on the negative real axis. An
   expression such as `ln(-1)` is `i pi`, not `-i pi`.
2. Some rules contain `ln` applied to a value that can vanish, or a
   division whose numerator can vanish. At such isolated points the
   evaluation of the EML tree can produce `NaN` or an infinity even
   though the original expression is finite. The canonical example is
   `x * y = exp(ln x + ln y)` at `x = 0`. This is a property of the
   compiler chain, reported for the compiler of the paper as well; the
   `verify` command samples away from these points.

## 9. Numerical verification

`tex2eml verify` evaluates each rule's pattern and template on
pseudo-random points (24 per rule by default) and prints the maximum
discrepancy. Typical values are of the order of the machine epsilon
(`1e-16` to `1e-15`). The domains are chosen per rule: real intervals
for the branch-sensitive inverse functions, positive reals for the
logarithmic and power rules, the complex plane elsewhere.

The identities are also checked structurally, not only numerically:

* the compiler and the decompiler share the same table, so the round
  trip `LaTeX -> EML -> LaTeX -> EML` is exact for the supported
  subset;
* the test suite fixes the K values of Section 7;
* the evaluation of the LaTeX side and of the EML side is compared on
  complex points for every primitive.
