# While Language Compiler

A compiler for the While programming language, implementing code generation targeting JVM bytecode via the Jasmin assembler. Parses While programs and emits `.j` files that assemble into runnable `.class` files.

## Features

- **Code Generation** — Compiles While programs to JVM bytecode (Jasmin assembly)
- **Arithmetic & Logic** — Full support for integer arithmetic, boolean expressions, and comparisons
- **Control Flow** — While loops, if/else branching, nested scoping
- **Test Programs** — Fibonacci, Collatz conjecture, prime factorisation, and more

## Tech Stack

| Component | Technology |
|-----------|-----------|
| Language | Scala 3 (Ammonite) |
| Target | JVM bytecode (Jasmin assembler) |
| Programs | While language (`.while` files) |

## Project Structure

```
cfl-compiler/
├── cw3/
│   ├── cw02.sc        # Parser (from CW2, extended)
│   ├── cw03.sc         # Code generator
│   ├── fib.while       # Fibonacci sequence
│   ├── collatz.while   # Collatz conjecture
│   ├── factors.while   # Prime factorisation
│   └── primes.while    # Prime number generator
└── cw4/
    ├── cw03.sc         # Extended compiler with optimisations
    ├── fib.while       # Recursive Fibonacci
    └── break.while     # Break statement support
```

## Usage

```bash
amm cw3/cw03.sc          # Run the compiler
java -jar jasmin.jar out.j  # Assemble to .class
java Out                     # Execute
```

## Context

Compilers and Formal Languages coursework at King's College London (6CCS3CFL). Part of a five-stage compiler pipeline: lexer → parser → AST → code generation → LLVM backend.
