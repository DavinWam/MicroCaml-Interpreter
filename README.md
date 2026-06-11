# MicroCaml Interpreter

A complete interpreter for MicroCaml, a small functional programming language inspired by OCaml.

This project was developed as part of a programming languages course and implements the core stages of language execution:

- Lexical Analysis (Lexer)
- Parsing (Recursive-Descent Parser)
- Abstract Syntax Tree Construction
- Expression Evaluation
- Closures and Environments
- Recursive Functions
- Runtime Type Checking
- Error Handling
  
## Features

### Supported Data Types

- Integers
- Booleans
- Strings
- Functions

### Supported Language Constructs

- Variable references
- Let bindings
- Recursive let bindings
- Anonymous functions
- Function calls
- Conditional expressions
- Boolean logic
- Arithmetic expressions
- String concatenation

## Dependencies

This project was completed as part of a programming languages course and depends on several course-provided modules that are not included in this repository.

These modules include:

- `MicroCamlTypes`
- `TokenTypes`
- `Utils`

The repository contains my implementations of the lexer, parser, and evaluator, which build upon the course-provided abstract syntax tree definitions, token definitions, and utility functions.

As a result, the project is not intended to be built independently outside of the original course environment.

### Example Program

```ocaml
let rec fact =
  fun n ->
    if n = 0 then
      1
    else
      n * fact (n - 1)
in
fact 5
```

Expected Result:

```text
120
```

