# Dependalang
A dependently typed proof assistant and LISP based on the calculus of constructions (CoC).
Built for verifying formal mathematical proofs and has the ability to print logical derivations.
**Example derivation at the bottom**, examples of proofs/programs in `examples/` folder.

## Overview
The program is run by `./dependalang <file> <mode> [terms]`, which attempts to parse the file and type check the syntax according to the language.
The program prints out the result of the parsing.
The mode determines what information is printed if the program is correct, and terms determines which terms are printed.
The terms are searched through and only the terms binded and listed in terms will be printed.
If the terms are empty, then all terms will be printed.

| Mode        | Description                                      |
| ---         | ---                                              |
| default     | Alias for filtered                               |
| full        | Print the full derivation and the end definition |
| filtered    | Like full but with sort and var rules filtered   |
| definitions | Print just the definitions                       |


## Syntax
A program consists of a series of lists containing a directive and their arguments.
There are two directives, `assume` and `define`.
| Directive | Form                                      |
| ---       | ---                                       |
| assume    | assume [identifier] [typeExpr]            |
| define    | define [identifier] [typeExpr] [termExpr] |

The types and terms are expressions. An expression can consist of the following things:
| Expression Type | Form                                      |
| ---             | ---                                       |
| lambda          | lambda [identifier] [typeExpr] [termExpr] |
| forall          | forall [identifier] [typeExpr] [termExpr] |
| appl            | [expr1] [expr2] ... [exprN]               |
| identifier      | [identifier]                              |

Any expression that isn't a sole identifier must be wrapped in parentheses.
Of course the identifiers have to be in the context, either by definition or by the lambda or forall binders.
Also the program has to be well typed, which isn't described here but should be obvious to those with the relevant knowledge about the CoC.
If the program isn't valid, either due to bad syntax or an expression not being well typed, the program will report an error.

## Example
Running the program in the repository with the command `./dependalang examples/add-commut.dpl default add-comm` prints the following
derivation of the commutative property of addition.
```
[x :: Nat]
|
+- [y :: Nat]
|  |
|  +- (eq-sym Nat) :: (∀a: Nat.(∀b: Nat.(∀e: (((eq Nat) a) b).(((eq Nat) b) a)))) (ReasonAppl)
|  |
|  +- (add y) :: (∀_: Nat.Nat) (ReasonAppl)
|  |
|  +- ((add y) x) :: Nat (ReasonAppl)
|  |
|  +- ((eq-sym Nat) ((add y) x)) :: (∀b: Nat.(∀e: (((eq Nat) ((add y) x)) b).(((eq Nat) b) ((add y) x)))) (ReasonAppl)
|  |
|  +- (add x) :: (∀_: Nat.Nat) (ReasonAppl)
|  |
|  +- ((add x) y) :: Nat (ReasonAppl)
|  |
|  +- (((eq-sym Nat) ((add y) x)) ((add x) y)) :: (∀e: (((eq Nat) ((add y) x)) ((add x) y)).(((eq Nat) ((add x) y)) ((add y) x))) (ReasonAppl)
|  |
|  +- (nat-rec-unique Nat) :: (∀z: Nat.(∀s: (∀_: Nat.Nat).(∀g: (∀_: Nat.Nat).(∀_: (((eq Nat) (g zero)) z).(∀step: (∀n: Nat.(((eq Nat) (g (succ n))) (s (g n)))).(∀n: Nat.(((eq Nat) (g n)) ((((nat-rec Nat) z) s) n)))))))) (ReasonAppl)
|  |
|  +- ((nat-rec-unique Nat) x) :: (∀s: (∀_: Nat.Nat).(∀g: (∀_: Nat.Nat).(∀_: (((eq Nat) (g zero)) x).(∀step: (∀n: Nat.(((eq Nat) (g (succ n))) (s (g n)))).(∀n: Nat.(((eq Nat) (g n)) ((((nat-rec Nat) x) s) n))))))) (ReasonAppl)
|  |
|  +- (((nat-rec-unique Nat) x) succ) :: (∀g: (∀_: Nat.Nat).(∀_: (((eq Nat) (g zero)) x).(∀step: (∀n: Nat.(((eq Nat) (g (succ n))) (succ (g n)))).(∀n: Nat.(((eq Nat) (g n)) ((((nat-rec Nat) x) succ) n)))))) (ReasonAppl)
|  |
|  +- [n :: Nat]
|  |  |
|  |  +- (add n) :: (∀_: Nat.Nat) (ReasonAppl)
|  |  |
|  |  `- ((add n) x) :: Nat (ReasonAppl)
|  |
|  +- (\n:Nat.((add n) x)) :: (∀n: Nat.Nat) (ReasonAbst)
|  |
|  +- ((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) :: (∀_: (((eq Nat) ((\n:Nat.((add n) x)) zero)) x).(∀step: (∀n: Nat.(((eq Nat) ((\n:Nat.((add n) x)) (succ n))) (succ ((\n:Nat.((add n) x)) n)))).(∀n: Nat.(((eq Nat) ((\n:Nat.((add n) x)) n)) ((((nat-rec Nat) x) succ) n))))) (ReasonAppl)
|  |
|  +- (add-zero-left x) :: (∀P: (∀_: Nat.Type).(∀_: (P ((add zero) x)).(P x))) (ReasonAppl)
|  |
|  +- (((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) :: (∀step: (∀n: Nat.(((eq Nat) ((\n:Nat.((add n) x)) (succ n))) (succ ((\n:Nat.((add n) x)) n)))).(∀n: Nat.(((eq Nat) ((\n:Nat.((add n) x)) n)) ((((nat-rec Nat) x) succ) n)))) (ReasonAppl)
|  |
|  +- [n :: Nat]
|  |  |
|  |  +- (add-succ-left n) :: (∀n1: Nat.(((eq Nat) ((add (succ n)) n1)) (succ ((add n) n1)))) (ReasonAppl)
|  |  |
|  |  `- ((add-succ-left n) x) :: (∀P: (∀_: Nat.Type).(∀_: (P ((add (succ n)) x)).(P (succ ((add n) x))))) (ReasonAppl)
|  |
|  +- (\n:Nat.((add-succ-left n) x)) :: (∀n: Nat.(∀P: (∀_: Nat.Type).(∀_: (P ((add (succ n)) x)).(P (succ ((add n) x)))))) (ReasonAbst)
|  |
|  +- ((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) :: (∀n: Nat.(((eq Nat) ((\n:Nat.((add n) x)) n)) ((((nat-rec Nat) x) succ) n))) (ReasonAppl)
|  |
|  +- (((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) y) :: (∀P: (∀_: Nat.Type).(∀_: (P ((\n:Nat.((add n) x)) y)).(P ((((nat-rec Nat) x) succ) y)))) (ReasonAppl)
|  |
|  `- ((((eq-sym Nat) ((add y) x)) ((add x) y)) (((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) y)) :: (∀P: (∀_: Nat.Type).(∀_: (P ((add x) y)).(P ((add y) x)))) (ReasonAppl)
|
`- (\y:Nat.((((eq-sym Nat) ((add y) x)) ((add x) y)) (((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) y))) :: (∀y: Nat.(∀P: (∀_: Nat.Type).(∀_: (P ((add x) y)).(P ((add y) x))))) (ReasonAbst)

(\x:Nat.(\y:Nat.((((eq-sym Nat) ((add y) x)) ((add x) y)) (((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) y)))) :: (∀x: Nat.(∀y: Nat.(∀P: (∀_: Nat.Type).(∀_: (P ((add x) y)).(P ((add y) x)))))) (ReasonAbst)
"add-comm" := (\x:Nat.(\y:Nat.((((eq-sym Nat) ((add y) x)) ((add x) y)) (((((((nat-rec-unique Nat) x) succ) (\n:Nat.((add n) x))) (add-zero-left x)) (\n:Nat.((add-succ-left n) x))) y)))) :: (∀x: Nat.(∀y: Nat.(((eq Nat) ((add x) y)) ((add y) x))))
```

