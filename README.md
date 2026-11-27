# λGPT

A computer algebra system in Haskell, built as a terminal chatbot. It simplifies, differentiates and integrates expressions, finds roots, and works with exact power series stored as lazy infinite lists.

This was my second coursework for CS141 Functional Programming at Warwick (2025–26), and it got **93/100, the top mark in the cohort**.

📄 **[Read the full report (PDF)](report.pdf)**. It covers the design decisions, the hardest bugs and what I learned.

## What it does

```
> Simplify (x+1)^2
x^2 + 2x + 1

> Differentiate sin(x^2) wrt x
> Differentiate step by step sin(x^2) wrt x     (numbered trace of each rule used)
> Integrate x^2 + cos(x) wrt x
> Find root of x^2 - 2 near 1 wrt x             (Newton's method, gives √2)

> Let f = x^2 + sin(x)
> Differentiate f wrt x

> Series for sin
> Evaluate sin(x) at 1 using 15 terms
> Multiply the series for sin and cos
```

Type `help` in the REPL to see every command.

## How it works

- **Exact power series as lazy lists.** Coefficients are `Rational`, so there's no float error. sin and cos are defined in terms of each other (`sinS = integS cosS`, `cosS = 1 - integS sinS`). That works because `integS` produces its constant term before it needs anything from its argument. Division uses the same trick. The tests confirm that sin²x + cos²x = 1 exactly and that the derivative of sin is cos.
- **Polynomial normal form.** Simplification turns an expression into a `Map (Map String Int) Rational`, which maps each monomial to its coefficient. Like terms then merge with `Map.unionWith (+)`.
- **Two simplifiers.** `simplify` gives the polynomial form shown to the user. `simplifyRules` keeps sin, cos and exp intact for use inside the engine. With only one simplifier, `sin(x)` got flattened into a plain variable partway through differentiating, so second derivatives came out as 0.
- **Monads.** A `StateT Memory IO` stack holds the REPL's memory. The step-by-step derivatives are logged with `Writer`. `integrate` and series division return `Maybe` for forms they can't handle, so they never give a wrong answer.
- **Newton's method** is a lazy list built with `iterate`. It stops when two steps agree to 8 decimal places, or after 100 steps.

`report.pdf` explains the design decisions and the hardest bugs in more detail.

## Layout

| Module | Contents |
|---|---|
| `Symbolic.hs` | expression trees, simplification, differentiation, integration, Newton's method |
| `Series.hs` | lazy power series arithmetic |
| `Parser.hs` | megaparsec parser for the commands |
| `TUI.hs` | the REPL |
| `Types.hs`, `Numbers.hs`, `Helpers.hs` | shared types and utilities |
| `test/SymTests.hs` | 98 unit tests for the algebra and series code (tasty / HUnit) |

## Running it

```
stack build
stack run lgpt-tui
stack test
```

## What I wrote

The module provided a skeleton REPL and a spec for exercises 1–8, which I completed: dates, arithmetic in words, and Remember/Tell me about. Everything in the sections above was my extension beyond the spec. That covers the symbolic engine, power series, their parser commands and the `SymTests` test suite.
