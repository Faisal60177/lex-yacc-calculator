# Scientific Calculator using Lex and Yacc

A command-line scientific calculator written in C with Lex (Flex) and Yacc (Bison). The lexer turns input into tokens, the parser builds an abstract syntax tree (AST), and the tree is then evaluated.

Compiler course project (CSE-3527), International Islamic University Chittagong.

## Features

| Category | Supported |
|---|---|
| Arithmetic | `+ - * / % ^ !`, parentheses, implicit multiplication (`2pi`, `3(4+5)`) |
| Scientific | trigonometric (degree/radian), hyperbolic, logarithms, roots, powers |
| Complex numbers | `3+4i`, `sqrt(-4)`, `e^(i*pi)` |
| Matrices | `det`, `inv`, `transpose`, `rank`, `eig`, `linsolve`, `dot`, `cross` |
| Equations | `quad`, `cubic`, `roots`, `solve` |
| Calculus | `deriv`, `integral`, `sigma`, `prod` |
| Statistics | `mean`, `median`, `var`, `stdev`, `linreg`, `normcdf` |
| Programming | variables, user-defined functions, recursion with `if` |
| Number formats | hex, binary, octal, fraction, DMS, bitwise operations |
| Memory | `mplus`, `mminus`, `mr`, `mc` |

## Requirements

`gcc`, `make`, `flex`, `bison`

On Ubuntu or WSL:

```bash
sudo apt update
sudo apt install gcc make flex bison
```

## Build and Run

```bash
git clone https://github.com/Faisal60177/lex-yacc-calculator.git
cd lex-yacc-calculator
make
./calc
```

Type `help` to list all features and `quit` to exit.

## Examples

| Input | Output |
|---|---|
| `2^3^2` | `512` |
| `2pi` | `6.28318530718` |
| `sqrt(-4)` | `2i` |
| `A = [1,2;3,4]` | `A = [1, 2; 3, 4]` |
| `det(A)` | `-2` |
| `inv(A)` | `[-2, 1; 1.5, -0.5]` |
| `f(x) = x^2 + 1` | `f(x) defined` |
| `f(3)` | `10` |
| `deriv(x^2, x, 3)` | `6` |
| `integral(x^2, x, 0, 3)` | `9` |
| `solve(x^2-2, x, 1)` | `1.41421356237` |
| `sigma(k, k, 1, 100)` | `5050` |
| `hex(255)` | `0xFF` |
| `1/0` | `Error: division by zero` |

## Testing

```bash
make test
```

The suite has 464 test cases. Each line of `tests.txt` is checked against the same line of `expected.txt`.

## Project Structure

| File | Purpose |
|---|---|
| `calc.l` | Lexical analyzer |
| `calc.y` | Grammar, AST and evaluator |
| `Makefile` | Build rules |
| `run_tests.sh` | Test runner |
| `tests.txt` | Test inputs |
| `expected.txt` | Expected outputs |

Run `make clean` to remove generated files.

## Author

**Mohammad Faisal** - [Faisal60177](https://github.com/Faisal60177)
