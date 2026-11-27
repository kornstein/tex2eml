# tex2eml

A compiler and decompiler between LaTeX mathematics and pure EML, the
one-operator language

```
eml(x, y) = exp(x) - ln(y)
```

with the single terminal constant `1`. The project is written in OCaml
with no external dependency: the standard library and `ocamlopt` are
enough to build and test it.

The EML basis and the identities used here follow A. Odrzywołek,
*All elementary functions from a single binary operator*,
arXiv:2603.21852 (2026).

![Functional diagram of tex2eml: LaTeX input, lexer, parser, AST, compiler with the identity table, EML tree and printers, then the reverse decompilation path, with a numerical checker on the table.](docs/figures/pipeline.png)

*Figure 1. Compilation and decompilation pipeline. The identity table is
shared by both directions, and every rule is checked numerically. The
source of the diagram is `docs/figures/pipeline.tex`.*

## 1. Summary

EML is a Sheffer-type basis for elementary functions: every primitive of
a scientific calculator (arithmetic, powers and roots, exponentials and
logarithms, trigonometric and hyperbolic functions together with their
inverses, the constants `e`, `pi`, `i`) is definable from `eml` and `1`.
The resulting expressions are binary trees whose internal nodes are all
identical:

```
S ::= 1 | x | y | ... | eml(S, S)
```

`tex2eml` provides four things:

1. a parser for a documented subset of LaTeX mathematics;
2. a compiler from that subset to pure EML, with a cost model that
   selects the shortest applicable identity;
3. a decompiler from EML back to readable LaTeX, by matching the same
   identity table in the reverse direction;
4. a numerical verifier that checks every identity of the table over
   complex sample points, mirroring the validation strategy of the
   paper.

## 2. Identities and cost

`K` denotes the length of the postfix (RPN) program, equivalently the
number of nodes of the tree, which is the `LeafCount` of the paper. A
rule is applied only when its pattern matches; the compiler keeps the
smallest resulting tree.

| primitive | EML form | K | paper, prototype compiler | paper, exhaustive search |
|---|---|---:|---:|---:|
| `1` | `1` | 1 | 1 | 1 |
| `0` | `ln(1)` | 7 | 7 | 7 |
| `e` | `eml(1,1)` | 3 | 3 | 3 |
| `exp x` | `eml(x,1)` | 3 | 3 | 3 |
| `ln x` | `eml(1, eml(eml(1,x),1))` | 7 | 7 | 7 |
| `-x` | `eml(ln 0, e^x)` | 17 | 57 | 15 |
| `x-y` | `eml(ln x, e^y)` | 11 | 83 | 11 |
| `x+y` | `x - (-y)` | 27 | 27 | 19 |
| `x*y` | `exp(ln x + ln y)` | 41 | 41 | 17 |
| `x/y` | `exp(eml(ln ln x, y))` | 17 | 105 | 17 |
| `x^y` | `exp(y ln x)` | 49 | 49 | 25 |
| `sqrt x` | `x^(1/2)` | 91 | 139 | 35 |
| `-1` | `-(1)` | 17 | 17 | 15 |
| `2` | `1+1` | 27 | 27 | 19 |
| `1/2` | `1/2` by division | 43 | 91 | 29 |
| `i` | `(-1)^(1/2)` | 107 | 131 | > 55 |
| `pi` | `-i ln(-1)` | 185 | 193 | > 53 |

Two of the gains are worth explaining, since they come from choosing a
better identity rather than from a search:

* subtraction is `a - b = exp(ln a) - ln(exp b)`, one `eml` node around
  the two unary conversions, instead of routing through addition and
  negation;
* division is `a/b = exp(ln a - ln b)` with `ln a - ln b` written as
  `eml(ln ln a, b)`, using `exp(ln b) = b` to eliminate one logarithm.
  This reaches the optimum reported by the paper's exhaustive search
  (K = 17) for leaves.

The table is not claimed to be minimal for every primitive. For addition
and multiplication the paper's exhaustive search finds shorter forms
(K = 19 and K = 17) that are not reproduced here; `tex2eml search` is
the tool that would recover them, at a cost that grows like
`Catalan(n) * 3^n`.

## 3. Trees and circuits

The textual output is a tree. Because the same subexpression occurs many
times, the tree can be much larger than its shared DAG:

```
$ tex2eml to-eml --stats -e '\sin x + \cos x'
size=917 eml_nodes=458 depth=47 shared=90 vars=x
```

`--format dag` prints the hash-consed circuit in SSA form, in
topological order:

```
$ tex2eml to-eml --format dag -e 'x+y'
%0 = 1
%1 = x
%2 = eml(%0, %1)
...
%15 = eml(%4, %14)
result = %15
```

The `dag` form is the practical representation for functions with large
trees (trigonometric functions, in particular); the `eml` form is the
canonical one and can be evaluated by any language that implements
`exp` and `ln` on complex numbers.

## 4. Usage

Build (`ocamlopt` only, no opam package, no dune):

```
make
```

Translate a LaTeX expression:

```
$ tex2eml to-eml -e 'x-y'
eml(eml(1, eml(eml(1, x), 1)), eml(y, 1))
```

Translate back:

```
$ tex2eml to-tex -e 'eml(eml(1, eml(eml(1, x), 1)), eml(y, 1))'
x - y
```

Inspect the identity table:

```
$ tex2eml rules
```

Check every rule numerically (24 complex points per rule by default):

```
$ tex2eml verify
```

Translate every mathematical segment of a document:

```
$ tex2eml extract examples/basic.tex
```

Evaluate a LaTeX expression, optionally comparing it with its EML
translation:

```
$ tex2eml eval -e '\sin(\pi/2)' --compare
1
eml=1 + 6.7e-16i error=4.3e-16 size=963
```

Variable bindings accept real or complex values:

```
$ tex2eml eval -e 'x^2+1' --set x=1+2i
-2 + 4i
```

Search for a short EML expression equal to a target (exhaustive over
postfix programs up to `--max-rpn`; the default of 15 takes seconds,
17 takes minutes):

```
$ tex2eml search --target 'x-y' --max-rpn 11
target: x-y (compiler K=11)
K=11 error=1.9e-16  eml(eml(1, eml(eml(1, x), 1)), eml(y, 1))
```

Candidates whose intermediate values leave a fixed magnitude window are
rejected: without that guard, a tree containing the constant
`exp(e - exp(exp(e)))` matches `-x` in double precision only because the
term underflows to zero.

Formats: `eml` (default), `sexp`, `rpn`, `rpn-long`, `dag`, `tex`.
See `tex2eml help` for the complete option list.

## 5. Supported LaTeX

The input language is a documented subset, not a general TeX engine.
It covers:

* integers, decimals, `\frac`, `\dfrac`, `\tfrac`, `\sqrt[n]{}`, powers
  and subscripts;
* `+ - * /`, `\cdot`, `\times`, `\div`, juxtaposition, unary minus;
* parentheses, brackets, `\left...\right`, and `|...|`;
* `\exp`, `\ln`, `\log`, `\log_b`, `\lg`, the trigonometric and
  hyperbolic functions and their inverses, `\operatorname{...}`;
* the constants `e`, `i`, `\pi`, and Greek letters as variables.

Conventions are fixed and documented in `docs/LATEX-SUBSET.md`: `e` and
`i` are constants (`\mathrm{e}` and `\mathrm{i}` are accepted as well),
`\log` without a base is the natural logarithm, and juxtaposition is
multiplication.

Everything outside the elementary basis is rejected with a diagnostic
rather than approximated: integrals, sums, products, limits,
derivatives, matrices, piecewise definitions, factorials, macros and
text mode. Document extraction reports such segments and keeps going;
when a relation has one elementary side and one side outside the
subset, the elementary side is kept.

## 6. Verification

`tex2eml verify` instantiates each of the 53 rules twice, once as a
surface expression and once as an EML tree, evaluates both on
pseudo-random points, and reports the maximum discrepancy. Typical
values are between `1e-16` and `1e-15` for the arithmetic and
exponential rules. Functions with branch cuts (`arcsin`, `arccosh`,
`arctanh`, ...) are sampled on real intervals where the principal
branches agree; the logarithms and powers are sampled in the complex
plane. This is numerical evidence, not a proof: it is the same
sampling argument the paper uses to sieve candidate identities, and it
is complemented here by exact structural identities and by the test
suite (`make test`, 109 checks).

The test suite also checks:

* exact rational arithmetic;
* parsing precedence and implicit multiplication;
* the K values of the table above;
* numerical agreement between LaTeX and EML on complex points;
* round trips LaTeX -> EML -> LaTeX -> EML;
* the three EML input syntaxes and DAG topological order;
* rejection of unsupported constructs;
* extraction from the example documents.

## 7. Semantics and limitations

The identities are exact over the complex numbers with the principal
branch of the logarithm, as in the paper. A real-valued input can
therefore produce complex intermediate values (Euler's formula is used
to reach the trigonometric functions), and the final result is real
whenever the input expression is defined and real.

The translation is formal: it does not simplify the input beyond
constant folding. Two consequences follow.

* Isolated singularities of intermediate quantities remain. For
  instance `x*y` is compiled as `exp(ln x + ln y)`, which evaluates to
  `NaN` at `x = 0` even though the product is `0`; the paper reports the
  same behaviour for its compiler. Away from those measure-zero sets,
  evaluation agrees to machine precision.
* Absolute values are translated through the real identity
  `|x| = sqrt(x^2)`. For genuinely complex arguments, `sqrt(z^2)` is a
  branch of the modulus, not the modulus itself.

The decompiler is a best-effort inverse: it recognises the templates of
the table and keeps any other subterm as an explicit `eml` node. It is
exact for expressions produced by the compiler; for arbitrary EML it
produces a correct but not necessarily minimal LaTeX rendering.

## 8. Build and test

Requirements: OCaml 4.14 or later, `make`. No opam package, no external
library, no code generation.

```
make            # builds ./tex2eml
make test       # builds and runs ./test_runner
make figure     # regenerates the diagram PDF and PNG (tectonic, poppler)
make clean
```

`make figure` is optional and only concerns the documentation: it
compiles the TikZ source of Figure 1 into a PDF, then exports the PNG
used above. It needs `tectonic` and poppler's `pdftoppm`; neither is
needed to build, test or use the converter. The PDF is not versioned.

The Makefile compiles the modules in dependency order with `ocamlopt`.
The `_build` directory contains the intermediate `.cmi`, `.cmx` and
`.o` files.

### Editor setup

The project is built with `make`, not with dune, so the OCaml language
server (Merlin, `ocamllsp`, and the VS Code OCaml extensions built on
them) cannot infer the module search path by itself. Without help it
type-checks every file in isolation, and each reference to another
module of the project is reported as `Unbound module`, which is why the
editor disagrees with a successful `make`.

The `.merlin` file at the root supplies the missing information:

```
S src
B _build
```

`S src` adds the sources, `B _build` the compiled interfaces produced by
`make`. The language server ignores `.merlin` unless it is started with
`--fallback-read-dot-merlin`; the VS Code OCaml Platform extension
exposes that flag through `ocaml.server.args`, and the repository sets it
in `.vscode/settings.json`:

```
"ocaml.server.args": ["--fallback-read-dot-merlin"]
```

Build once before opening the editor, and after adding a module.
Because `_build` is not versioned, a fresh clone shows the same errors
until the first `make`; after `make clean` they return until the next
build. If the diagnostics are stale, restart the server with
`OCaml: Restart language server` in the command palette.

## 9. Repository layout

```
src/            OCaml sources
  rat.ml        exact rational arithmetic on 64-bit integers
  cnum.ml       complex numbers, principal logarithm, extended reals
  ast.ml        surface expressions, constant folding, LaTeX printer
  eml.ml        EML trees, metrics, RPN, S-expression and DAG printers
  latex_lexer.ml  latex_parser.ml   input subset
  rules.ml      the identity table (patterns and templates)
  compile.ml    cost-driven LaTeX -> EML
  decompile.ml  EML -> LaTeX by reverse matching
  eml_parse.ml  EML readers (prefix, S-expression, RPN)
  eval.ml       numerical semantics over C
  verify.ml     sampling-based validation of the table
  search.ml     exhaustive RPN search for short forms
  extract.ml    math segment extraction from documents
  cli.ml        main.ml
test/runner.ml  self-contained test suite
examples/       sample documents
.merlin         language-server configuration (source and build paths)
docs/           LaTeX subset, identity derivations, EML syntax
  figures/pipeline.tex   functional diagram, source
  figures/pipeline.png   its rendering, used by this README (200 dpi)
```

## 10. References

1. A. Odrzywołek. All elementary functions from a single binary
   operator. arXiv:2603.21852, 2026.
   DOI: 10.48550/arXiv.2603.21852.
2. H. M. Sheffer. A set of five independent postulates for Boolean
   algebras, with applications to logical constants. Transactions of
   the American Mathematical Society 14(4), 1913, 481-488.
3. J. Liouville. Mémoire sur l'intégration d'une classe de fonctions
   transcendantes. Journal für die reine und angewandte Mathematik 13,
   1835, 93-118.

## 11. License

MIT. See `LICENSE`.
