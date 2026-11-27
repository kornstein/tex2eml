# The LaTeX subset

`tex2eml` does not implement TeX. It parses a single mathematical
expression written in a documented subset of LaTeX, chosen so that the
result is an elementary expression in the sense of the paper. Anything
outside the subset is rejected with a message giving the line and
column.

## 1. Grammar

```
expr    ::= term (('+' | '-') term)*
term    ::= unary (('*' | '/') unary | unary)*        juxtaposition
unary   ::= ('-' | '+') unary | postfix
postfix ::= atom ('_' subscript | '^' script)*
atom    ::= number | letter | constant
          | '(' expr ')' | '[' expr ']' | '{' expr '}'
          | '|' expr '|' | command
script  ::= '{' expr '}' | postfix
```

Precedence, from loosest to tightest:

| level | operators |
|---|---|
| 1 | `+` `-` |
| 2 | juxtaposition, `*` `/` `\cdot` `\times` `\ast` `\div` |
| 3 | unary `-` `+` |
| 4 | `^` (right associative) |
| 5 | atoms, function application |

Consequences worth noting:

* `-x^2` is `-(x^2)`;
* `x^{a^{b}}` is `x^(a^b)`;
* `2\pi r` is `(2*pi)*r`;
* `\frac{1}{2}x` is `(1/2)*x`.

Juxtaposition is multiplication. A function command consumes a
juxtaposition product as its argument, stopping before an explicit
operator and before another function application:

| input | reading |
|---|---|
| `\sin 2x` | `sin(2*x)` |
| `\sin x \cos y` | `sin(x)*cos(y)` |
| `\sin x \cdot \cos y` | `sin(x)*cos(y)` |
| `\sin(x) \cos(x)` | `sin(x)*cos(x)` |
| `\sin x y` | `sin(x*y)` |

## 2. Constants and variables

| notation | meaning |
|---|---|
| `e`, `\mathrm{e}` | Euler's number |
| `i`, `\mathrm{i}` | imaginary unit |
| `\pi` | pi |
| single letter | variable |
| Greek command, e.g. `\alpha` | variable named `alpha` |
| `\mathrm{foo}` | variable named `foo` |
| `x_i`, `x_{i+1}`, `x_1` | variable whose name is `x_i`, `x_{i+1}`, ... |

`\infty` is recognised by the parser but rejected by the compiler,
because the EML basis uses only finite constants and `1`.

Subscripts are labels, not arithmetic: `x_i` is one variable, and
`x_{i+1}` prints back as `x_{i+1}`. A letter followed by a
parenthesised group is a product: `\sigma(x)` means `sigma * x`; the
logistic function is written `\operatorname{sigmoid}(x)`.

## 3. Commands

### Structure

`\frac{a}{b}`, `\dfrac{a}{b}`, `\tfrac{a}{b}`, `\sqrt{a}`,
`\sqrt[n]{a}`, `\left(...\right)`, `\left[...\right]`,
`\left|...\right|`, `|...|`, `{...}`, `\operatorname{...}`,
`\mathrm{...}`.

`\left` and `\right` accept `(`, `[`, `|` and `.`. Spacing commands
(`\,`, `\;`, `\:`, `\!`, `\quad`, `\qquad`) and `%` comments are
ignored.

### Functions

`\exp`, `\ln`, `\log`, `\log_b`, `\lg`,
`\sin`, `\cos`, `\tan`, `\cot`, `\sec`, `\csc`,
`\arcsin`, `\arccos`, `\arctan`,
`\sinh`, `\cosh`, `\tanh`, `\coth`,
`\arsinh`, `\arcosh`, `\artanh`,
and the equivalent `\asin`, `\acos`, `\atan`, `\asinh`, `\acosh`,
`\atanh` spellings.

Conventions:

* `\log x` is the natural logarithm, as is `\ln x`; `\log_{10} x`
  and `\lg x` have base 10;
* `\sin^2 x` is `(sin x)^2`;
* `\sin^{-1} x` is `arcsin x`, and similarly for the other
  trigonometric and hyperbolic functions;
* `\operatorname{sigmoid}(x)` is the logistic function
  `1/(1+exp(-x))`.

### Relations

`=`, `<`, `>`, `\le`, `\ge`, `\ne`, `\approx`, `\sim`, `\simeq`,
`\equiv`, `\to`, `\Rightarrow`, `\in`, `\subset`, `\propto`.

A relation is not part of an expression. `to-eml` rejects it; `extract`
splits the two sides and translates each one independently.

## 4. Exact numbers

Numbers are decimal literals turned into reduced rationals:
`3.25` becomes `13/4`, `0.1` becomes `1/10`. There is no rounding.
Rationals whose numerator or denominator exceeds 10000 are rejected:
the unary EML encoding of an integer `n` has size proportional to `n`,
so a large literal would produce a tree far larger than the expression
it denotes.

## 5. Rejected constructs

The parser or the compiler reports, with a position:

* `\sum`, `\prod`, `\int`, `\iint`, `\iiint`, `\oint`, `\lim`, `\sup`,
  `\inf`, `\max`, `\min`;
* derivatives: `\partial`, primes;
* `\text{...}` and other text-mode commands;
* matrices, `cases`, `array`, aligned environments inside an
  expression;
* factorials, binomial coefficients, set notation;
* user macros and `\newcommand`;
* `\infty`;
* unknown commands.

## 6. Document extraction

`tex2eml extract` scans a document for:

* `$...$`, `$$...$$`, `\(...\)`, `\[...\]`;
* `equation`, `equation*`, `displaymath`, `math`, `align`, `align*`,
  `gather`, `gather*`, `multline`, `multline*`, `eqnarray`, `eqnarray*`,
  `split`, `aligned`, `cases`, `array`.

Inside an environment, `\label`, `\tag`, `\nonumber` and `\notag` are
removed, rows are split at `\\`, and alignment tabs are ignored. Each
row is parsed as a sentence, so a relation yields two EML expressions.

Segments that fall outside the subset are reported on standard error
and skipped; the remaining segments are still translated. When only one
side of a relation is elementary (an integral equal to a closed form,
for instance), that side is emitted alone and the other side is
reported.

## 7. Examples

| LaTeX | parsed as | K |
|---|---|---:|
| `\frac{x+1}{2y}` | `(x+1)/(2*y)` | 109 |
| `\sqrt{x^2+1}` | `sqrt(x^2+1)` | 191 |
| `\sin^2 x` | `sin(x)^2` | 585 |
| `\log_2 x` | `log(2,x)` | 55 |
| `-x^2` | `neg(x^2)` | 91 |
| `e^{i\pi}` | `e^(i*pi)` | 381 |
| `\sin^{-1} x` | `asin(x)` | 515 |

The column K is the RPN length of the compiled tree with the current
identity table; it is given for orientation, since trees of
trigonometric functions are large.
