# Lambda Calculus Interpreter

Author: Gheorghe Mara, Politehnica University of Bucharest

This project implements a functional Lambda Calculus interpreter in Haskell. It includes support for evaluation strategies, parsing, macro definitions, and a basic standard library.

*All tests and testing logic, as well as the `main.hs` file was provided by the Programming Paradigms team at the University*

## Data Representation

The core of the interpreter is based on the following Abstract Data Type (ADT):

```haskell
data Lambda = Var String
            | App Lambda Lambda
            | Abs String Lambda
            | Macro String
```

*   **Variables** are represented as `String` (all lowercase letters).
*   **Macros** are represented as `String` (uppercase letters and digits).

---

## 1. Evaluation

Evaluation consists of performing **$\beta$-reductions** until an expression reaches **Normal Form**. This process is managed by handling redexes while avoiding "variable capture" through specific utility functions.

*   **Variable Management**: The functions `vars` and `freeVars` track all variables and those that are unbound. `newVars` generates fresh, unique variable names to resolve naming collisions during substitution.
*   **Redex Reduction**: The `reduce` function performs the substitution $e_1[x \leftarrow e_2]$, replacing occurrences of variable $x$ in $e_1$ with $e_2$.
*   **Strategies**: The interpreter supports two main strategies for choosing the next redex:
    *   **Normal Order**: Chooses the leftmost-outermost redex.
    *   **Applicative Order**: Chooses the leftmost-innermost redex.
*   **`simplify`**: This function applies a reduction step repeatedly until no redexes remain, returning the full list of intermediate expressions.

---

## 2. Parsing

The interpreter includes a custom parser to transform string-based expressions into the `Lambda` data structure. The grammar follows standard lambda calculus notation:

```text
<lambda>   ::= <variable> | '\' <variable> '.' <lambda> | '(' <lambda> <lambda> ')'
<variable> ::= [a-z]+
```

The parser is built using a functional approach where a `Parser a` attempts to process a `String` and returns a `Maybe (a, String)`, containing the parsed result and the remaining unparsed suffix.

---

## 3. Steps towards a programming language

To transition from pure calculus to a usable language, the project introduces Macros and Contexts.

*   **Macros**: Identifiers (uppercase letters and digits) that act as aliases for complex lambda expressions.
*   **Context**: A dictionary of macro definitions. The `simplifyCtx` function performs textual substitution of macros using this context before or during evaluation.
*   **Program Lines**: The interpreter handles input as either an expression to evaluate or a binding to create:
    ```haskell
    data Line = Eval Lambda           -- e.g., (\x.x y)
              | Binding String Lambda -- e.g., ID = \x.x
    ```

---

## 4. Default Library

The `Default.hs` file provides a standard set of pre-defined macros to enable common programming patterns:

*   **Booleans**: Includes `TRUE`, `FALSE`, and logic gates like `AND`, `OR`, `NOT`, and `XOR`.
*   **Data Structures**: Basic support for `PAIR` and accessor functions `FIRST` and `SECOND`.
*   **Arithmetic**: Church Numerals from `N0` to `N2`, alongside operations like `SUCC` (successor), `PRED` (predecessor), `ADD`, `SUB`, and `MULT`.

---

### How to Run

**REPL Commands:**
*   `:q` - Quit the REPL.
*   `:r` - Reset the context to default.
*   `:ctx` - Display the current macro context.

### Testing
To run the unit tests:
```bash
runhaskell test.hs [ lambda | parser | binding | default ]
```