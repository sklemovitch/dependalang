# Language Specification
Text in bold (**Example**) denotes words that have special meaning throughout the spec and are about to be defined.
Text in double quotes ("Example") denotes a string/list of characters.
Text in italics (*Example*) denotes expressions with a certain interpretation which aren't programs 
(Ex. ranges such as *a-z* or *0-9*, regex such as *[a-zA-Z]*, locally important definitions such as x *contains* y).
The spec should be interpreted as markdown renders it, so "\_" means a string containing an underscore,
not a string containing a backslash followed by an underscore.

---

This document consists of
1. Syntax: The overall syntax of the programming language
2. Expressions: Syntax regarding expressions
4. Type Semantics: How a term is determined to have a type

## Syntax
A **string** is a span of text in the source code.
A **program** consists of a **series** of lists.
A series of strings x is a string constructed by **many** of x, whitespace **must** be between each x and **possibly** surrounding each x.
A **non-empty series** is a series constructed by **some** of x.
Many means zero or more. Some means one or more.
Possibly/**may** in a definition means that the quality referenced could either hold or not hold and the construct would still fit the definition.
Must in a definition means that the quality referenced is forced to hold for a construct to fit the definition.
If a condition in a definition is not qualified by any other qualifiers that means it must hold.
**Must not** in a definition means that the quality referenced cannot hold for a construct to fit the definition.

A **list** must be a string consisting of, in order:
An *opening bracket*, a series of **expressions**, and a *closing bracket corresponding to the opening bracket*.
An expression is either a symbol or list.
An expression *x* is said to **occur** in a list *xs* if either xs was constructed with x or if x occurs in a list xs was constructed with.
| Opening Bracket | Corresponding Closed Bracket |
| ---             | ---                          |
| (               | )                            |
| [               | ]                            |
| {               | }                            |


A **symbol** must be a string of characters satisfying one of two conditions:
1. The characters are apart of the regex character set *[a-zA-Z-]*.
2. It's a **keyword**.
A string is a keyword if it is listed here:
"Type", "Kind", "define", "assume", "forall", "lambda", "_"

## Expressions
An expression is a **directive** if it's a list that begins with a **syntax feature**.
A syntax feature is one of the following keywords: "define", "assume".
A **term** is an expression that is either an identifier or a term constructor.
A term may have a corresponding type.

An **environment** is the **bound** **identifiers** and their associated **bindings**.
A **context** is the unbound identifiers.
A **setting** is the environment and context.
Every expression has a setting.
A directive may affect the environment for all subsequent expressions in the program's series.
A term may affect the context for terms which occur inside of it.
An identifier is a symbol in the setting.
If an identifier is in the environment, the term it's bound to is its binding.
An identifier in the environment has exactly one binding.
A symbol is **bound** in an environment or setting if it's in the environment.
A symbol is **unusable** in a setting if it's a keyword or identifier.
A symbol is **usable** if it's not unusable.

Conceptually, **well formed** (abbreviated **wff** for 'well formed formula') is used to describe 'meaningful' strings.
'Meaningful' and 'well typed' strings are distinguished, the former can be typed checked while the
latter succeeds type checking.
A program is a wff if it's constructed from directives and the directives are wff.
A directive being a wff depends on its syntax feature.
A term is a wff in a setting if it's an identifier or if it's a term constructor that is a wff.

The *current* setting for a term constructor is the setting the term constructor has.
A term constructor is a list and is a wff if it's constructed by one of the following things:
1. "lambda", a usable symbol *x*, its type and a well formed term whose setting
is the current setting with *x* appended to its context.
2. "lambda", "\_", a type and a term with the same setting as the term constructor 
3. "forall", a usable symbol *x*, its type and a well formed term whose setting
is the current setting with *x* appended to its context.
4. "forall", "\_", a type and a term with the same setting as the term constructor 
5. At least two terms

## Type Semantics
**This section is unfinished, so for now a program is well typed if the
type checker determines it's well typed, and the type checker is implementation
dependent**
