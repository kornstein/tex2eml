# The EML text format

## 1. Language

The only constructor is the binary operator `eml`; the only constant is
`1`; variables are free identifiers.

```
S ::= 1 | identifier | eml(S, S)
```

`eml(x, y)` denotes `exp(x) - ln(y)`. No other operator, literal or
parenthesis level is part of the language. Everything else (`+`,
`\sin`, `pi`, `2`, ...) is a notation obtained by decompilation, not a
primitive of the format.

Metrics used throughout the documentation:

| metric | meaning |
|---|---|
| K | number of tokens in postfix form; number of nodes of the tree |
| eml nodes | number of `eml` applications |
| depth | maximum number of `eml` applications on a root-to-leaf path |
| shared | number of distinct nodes of the hash-consed DAG |

## 2. Accepted syntaxes

### Functional (default)

Fully parenthesised prefix notation, with optional spaces and commas:

```
eml(eml(x, 1), 1)
```

This is the form printed by `tex2eml to-eml`.

### S-expression

```
(eml (eml x 1) 1)
```

### Postfix (RPN)

Tokens separated by spaces, or a compact string:

```
1 1 x E 1 E E
11xE1EE
```

`E` is the operator; `1` pushes the constant; any other token pushes a
variable. In the compact form, variables must be single characters.
This is the notation used in the paper (`eml -> E`), and `K` is its
length.

The three examples above denote the same tree, namely `ln x`.

## 3. Output formats of `to-eml`

| format | example (`x-y`) |
|---|---|
| `eml` | `eml(eml(1, eml(eml(1, x), 1)), eml(y, 1))` |
| `sexp` | `(eml (eml 1 (eml (eml 1 x) 1)) (eml y 1))` |
| `rpn` | `11xE1EEy1EE` |
| `rpn-long` | `1 1 x E 1 E E y 1 E E` |
| `dag` | below |
| `tex` | `x - y` (after decompilation) |

The `dag` format prints the shared circuit as a sequence of SSA
assignments, in topological order, followed by the name of the root:

```
%0 = 1
%1 = x
%2 = eml(%0, %1)
%3 = eml(%2, %0)
%4 = eml(%0, %3)
%5 = eml(%0, %0)
%6 = eml(%5, %0)
%7 = eml(%0, %6)
%8 = eml(%0, %7)
%9 = eml(%8, %0)
%10 = eml(%0, %9)
%11 = y
%12 = eml(%11, %0)
%13 = eml(%10, %12)
%14 = eml(%13, %0)
%15 = eml(%4, %14)
result = %15
```

Assignments only refer to earlier names, so the listing can be
executed with a single pass. `%0` is always the constant.

## 4. Semantics

A tree is evaluated over the complex numbers with the principal branch
of the logarithm:

```
eval(1) = 1
eval(x) = value of x
eval(eml(a,b)) = exp(eval a) - ln(eval b)
```

The extended-real conventions of the paper are used:

```
ln 0 = -infinity       exp(-infinity) = 0
```

In IEEE 754 double precision this is what the C library and the OCaml
`Float` module already do, so the output can be evaluated directly by
compiling it to an expression over complex numbers.

Real inputs may produce complex intermediate values: the constants
`i` and `pi`, and therefore every trigonometric function, are built
through `ln(-1) = i pi`. The final value is real whenever the input
expression is defined and real, but the evaluation path is complex.
This is a property of the EML basis, not of this implementation.

## 5. Value of K

For a tree with `n` internal nodes and `n+1` leaves, `K = 2n+1`. The
compiler's cost model compares trees by `K`; the table of identities in
`docs/IDENTITIES.md` lists the value obtained when the arguments are
single leaves.

The shared size can be dramatically smaller. For `sin x + cos x`:

```
$ tex2eml to-eml --stats -e '\sin x + \cos x'
size=917 eml_nodes=458 depth=47 shared=90 vars=x
```

The tree has 917 nodes while its DAG has 90.

## 6. Reading arbitrary EML

`tex2eml to-tex` accepts any of the three syntaxes. It matches the
templates of the identity table from the root down, preferring the most
specific template, and falls back to an explicit `\operatorname{eml}`
node for subterms it does not recognise.

```
$ tex2eml to-tex -e '11xE1EE'
\ln\left(x\right)
```

The result is always a faithful expression, since the fallback is the
operator itself; it is only as readable as the templates allow.
