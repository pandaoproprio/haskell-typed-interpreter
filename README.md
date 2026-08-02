# Haskell Typed Interpreter

A statically typed functional-language interpreter implemented in Haskell with
GADTs, DataKinds, type families, and De Bruijn indices.

## What this project does

The project defines a small programming language inside Haskell. Its type system
prevents invalid programs from being represented, such as adding a Boolean to an
integer or accessing a variable outside its scope.

The embedded language supports:

- Integers and Boolean values
- Addition, subtraction, and multiplication
- Equality and ordering comparisons
- Conditional expressions
- Lambda functions
- Higher-order functions
- Function application
- Recursive definitions through a fixed-point operator

Included examples:

- Factorial
- Fibonacci
- Applying a function twice

## Requirements

Install the Glasgow Haskell Compiler (GHC), or install GHCup and use it to install
GHC and Cabal.

## Run with GHC

```bash
ghc -O2 Main.hs
```

On Windows:

```bash
Main.exe
```

On Linux or macOS:

```bash
./Main
```

## Run with Cabal

```bash
cabal run
```

Expected output:

```text
Results from the embedded typed functional language:
10! = 3628800
Fibonacci(20) = 6765
Applying increment twice to 40 = 42
```

## Technical concepts

The expression type `Expr ctx t` records:

- `ctx`: the variables currently available
- `t`: the result type of the expression

Variables use De Bruijn indices:

- `VZ` refers to the most recently introduced variable
- `VS VZ` refers to the preceding variable

Because the syntax tree is indexed by types, many errors are rejected while the
Haskell source code is being compiled.

## Project status

Educational project developed with AI assistance and intended for study,
experimentation, and portfolio use.

## License

MIT
