

A small programming language implemented in Haskell.
This project includes:

Lexer built with Alex

LALR(1) parser built with Happy

Abstract Syntax Tree (AST) construction

Static type checker

Operational semantics evaluator / interpreter

The system takes source code for the language, tokenizes it, parses it into an AST, verifies type correctness, and evaluates it according to the language’s formal semantics.