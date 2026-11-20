# Assignment 8, CS3250

This repository contains Rustum and Shiloh's implementation of CatML, an ML variant used at UVM for CS3250. This type-safe implementation of CatML fully supports mutable references (and sequencing and unit types).

## Building this repository with `dune`

This repository can be built with [`dune`](https://github.com/ocaml/dune), a build system for OCaml projects. It helps manage linking when your project is made up of multiple `.ml` files.

### Install `dune`

Check if dune is already installed via the following terminal command:

```
$ dune --version
```

If the command is not found, you can install it via `opam` [(detailed instructions)](https://dune.readthedocs.io/en/latest/howto/install-dune.html).

```
$ opam install dune
$ eval $(opam config env)
$ dune --version
```

#### Install `ppx_inline_test`

Run in command-line:

```
$ opam install ppx_inline_test
```

To run our tests, run `dune runtest`. No output means all tests passed, but please do reference the [Testing](#Testing) section.

### Build the project

With `dune` installed, you can build the project by running `dune build` from the command line.

```
$ dune build
```

You can also access the project modules by running `dune utop`, which will build the project and then open the `utop` toplevel. Different files (such as `src/lang.ml`) correspond to OCaml modules, and data structures (such as the `Var` constructor in the CatML AST) can be accessed via `CatML.Lang.Bool`, where `CatML` is the overall name of the project.

### Structure of the repository

```
- <root>
  - dune-project
  - src
    - dune
    - lang.ml
    - lexer.mll
    - parser.mly
    - main.ml
  - examples
    - example.catml
    - factorial.catml
```

The `dune-project` plaintext file at the top level tells dune how to build your project. The file `src/dune` tells dune the name of the library (`CatML`) and the fact that we have a ocamllex file `lexer.mll` and a menhir parser specification file `parser.mly` in the `src` subdirectory.

```
(library (name CatML)
  (inline_tests(deps (glob_files ../examples/*)))
  (preprocess (pps ppx_inline_test)))

(menhir (modules parser) (explain true))



(ocamllex lexer)
```

The files in the `src` directory include:

- `lang.ml`: The main definition of the CatML language, including syntax, evaluation, and type checking
- `lexer.mll`: The specification of the lexer used by ocamllex
- `parser.mly`: The specification of the parser used by menhir
- `main.ml`: Demonstration of how to access the lexer and parser generated from the above files

In the `examples` directory I have included two sample CatML programs. You should write your own additional CatML programs to test your work.

## Other Resources

1. Parsing and lexing generators in OCaml, [OCaml Programming, Correct + Efficient + Beautiful](https://cs3110.github.io/textbook/chapters/interp/parsing.html)
2. Parsing with OCamllex and Menhir, [Real World OCaml](https://dev.realworldocaml.org/parsing-with-ocamllex-and-menhir.html)
3. [Dune build system reference](https://github.com/ocaml/dune)

## How to interact with a CatML program

### STEPS:

1. run `dune utop` in terminal
2. `open CatML.Main;;` in dune utop
3. `open CatML.Lang;;` in dune utop
4. To run:
  
   a. **FILE**: `run "<path>/<to>/<filename>";;` will read a `.catml` file and run it.

   b. **STRING**: `run_string "<string written in CatML>";;` will read a string and run it. (Note that `run` calls `run_string`)

   c. **INLINE TEST SUITE**: `dune runtest`



# Reflection Questions

1. If you worked as a group, list all the group members.

Rustum Zia, Shiloh Chiu

2. Did you use generative AI to assist you in implementing this project? If so, briefly explain how you used it and for which components.

No.

3. Did you make any design decisions that we should know about?

Fix and Fun require type annotations like follows:

```ocaml
Fun Int x -> x + x
```

```ocaml
Fix (Int -> Int) f.x -> x
```

Parser is case sensitive - when running strings, please make sure they are 
capitalized correctly (i.e., the parser will recognize `run_string "Let f=2 In 2+f";;` 
but not `run_string "Let f=2 in 2+f";;`).


## Extra Credit

### Mutable References

**MUTABLE REFERENCES!!!**: Type checking and evaluation, syntactic sugar where we don't need to implement the semicolon in the lexer.

This can be tested using: `run "examples/mut.catml";;` in `dune utop` (after calling `open CatML.Main;;` and `open CatML.Lang;;`)

Really cool unique location/memory address model, where `addr` is an int.

### Testing

- used `ppx_inline_test` to add inline test cases & modified `dune` file to support. run `opam install ppx_inline_test` in command line. The inline testcases are in `main.ml`. Tested `parser` and output of a new helper function that returns a string instead of prints them.
- to run the tests, you can call  `dune runtest`. If the functions behave as expected, there will be no output, but you can also do `dune runtest --verbose` to see tests running.
- Also documented tests

#### Parser tests
Many of these test functions are taken from written problems in class or on BrightSpace.

| Test name | Checks for | Input | Expected Output |
| :--- | :--- | :--- | :--- |
| **APP_ASSOC** | `Application` rule should be left associative | `"f 10 20 30 40"` | `App(App (App (App (Var "f", Int 10), Int 20), Int 30), Int 40)` |
| **APP_PREC1** | `Application` has higher precedence than `PLUS`, `LET`, `FUN` | `"Let f = (Fun Int y -> 1 + y) In (f 10) + (f 11)"` | `Let("f", Fun(INT, "y", Plus(Int(1), Var("y"))),Plus(App(Var "f",Int 10), App(Var "f", Int 11)))` |
| **APP_PREC2** | `Application` rule needs parentheses around  `Fix` exprs when application is being applied to the entire Fix, as precedence is higher for  `Application`. Parser should interpret two `App` exprs where `Plus(Var "x", Int 1)` is applied to `"m"` first | `"Fix Int->Int m.x -> m (x+1)1"` | `Fix(FUN(INT,INT),"m","x",App(App(Var"x",Int 1), Int 1))` |
| **APP_PAREN_PREC** | Adding parenthesis around exprs should change the precendence - so the parser will interpret `Int 1` as being applied to the entire `Fix` | `"(Fix Int->Int m.x -> m (x+1))1"` | `App(Fix(FUN(INT,INT),"m","x",App(Var "m", Plus(Var "x", Int 1))), Int 1)` |
| **APP_PAREN_ASSOC** | Test changing `App` from left to right associative | `"(f (f (f 2)))"` | `App(Var "f",App(Var "f",App(Var "f",Int 2)))` |
| **LET_VAR** | Let parses correctly w/o parentheses | `"Let f = 2 In f + 2"` | `Let("f",Int 2,Plus(Var "f", Int 2))` |



#### Evaluation tests

To test evaluation, we had to wrote a new statement that returns a string instead of simply printing it out. These tests also take the output of `parse` as a function argument. These take advantage of file i/o.

| Test name | Checks for | Input | Expected Output |
| :--- | :--- | :--- | :--- |
| **FACT** |  `fact` functionality defined in `examples/factorial.catml` is correct | `(parse (string_of_file "../examples/factorial.catml")) empty_store` | `"120"` |
| **PROL** | Checks that updating `int` vals in store works | `(parse (string_of_file "../examples/proliferate.catml")) empty_store` | `"256"` |
| **FLIP** | Checks that the `flip` function we defined in class works correctly *(mutable references!!!)* | `(parse (string_of_file "../examples/flip.catml")) empty_store` | `"False"` |
| **ADDI** | Simulates `addi` operation in RISCV - add int values in two registers and store to a third register (just for fun) | `(parse (string_of_file "../examples/addi.catml")) empty_store` | `"5"` |
| **EXAM** | tests the `example.catml` file we got with the assignment | `(parse (string_of_file "../examples/example.catml")) empty_store` | `"105"` |
| **UNRE** | Check if Let statements reduce before assignment correctly | `(parse (string_of_file "../examples/unreadable.catml")) empty_store` | `False` |
| **EVEN** |  |  |  |
| **FIRST** | Checks that functions are values, and first should return the function | `(parse (string_of_file "../examples/first.catml")) empty_store` | `"Fun (x : Int) -> (x + 2)"` |
| **SECOND** | Should return `"Unit"` because UNIT is recognized as a value. | `return_string (parse (string_of_file "../examples/second.catml")) empty_store` | `"Unit"` |
| **IF_THEN_ELSE** | `Let` works with `If` statements. | `return_string (parse (string_of_file "../examples/second.catml")) empty_store` | `"Unit"` |

1. Any feedback on the structure of this assignment?

- Fun assignment that should be assigned in future semesters!

- More explanation with dune/menhir would have been good! (`%prec` especially)

- Add the specification of function type variables in given CatML pdf.

- `examples` with functions don't include type specification 
