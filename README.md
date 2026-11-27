# λGPT

A computer algebra system in Haskell, built as a terminal chatbot. It simplifies, differentiates and integrates expressions, finds roots, and works with exact power series stored as lazy infinite lists.

This was my second coursework for CS141 Functional Programming at Warwick (2025–26), and it got **93/100, the top mark in the cohort**.

📄 **[Read the full report (PDF)](report.pdf)**. It covers the design decisions, the hardest bugs and what I learned.

## By the numbers

| | |
|---|---|
| Result | **93/100, top in cohort** (CW1: 90%) |
| Tests | **109/109 passing in 0.01s**, 98 of them my own |
| My tests by area | Simplify 30 · Differentiate 26 · Integrate 17 · Series 13 · toSeries 6 · division 3 · Num instance 3 |
| Commands added beyond the spec | 11 |
| Differentiation rules | 7 (chain, product, power, sin, cos, exp, ln) |
| Built-in series | sin, cos, exp, tan, fib, plus any polynomial |
| sin(1) from 15 series terms | exact fraction `209594293/249080832`, error **7.6 × 10⁻¹³** |
| √2 by Newton's method | **5 iterations** from x = 1, error **1.6 × 10⁻¹²** |
| Series arithmetic | exact rationals, so sin²x + cos²x = 1 holds with zero error |

## What it does

Real output from the REPL:

```
> Simplify (x+1)^2
simplified: x^2 + 2x + 1

> Differentiate step by step sin(x^2) wrt x
Differentiating sin(x^2) w.r.t. x:
  1. Chain rule: d(sin(x^2)) = cos(x^2) * d(x^2)
  2. Power rule: d(x^2)
  3. Variable rule: d/dx(x) = 1
Result: cos(x^2)2x

> Integrate x^2 + cos(x) wrt x
Integral of x^2 + cos(x) w.r.t. x = 1/3x^3 + sin(x) + C

> Find root of x^2 - 2 near 1 wrt x
Root of x^2 - 2 near 1.0:
  x = 1.4142135623746899
  Converged in 5 iterations

> What is the power series for sin?
Power series for sin: x - 1/6x^3 + 1/120x^5 - 1/5040x^7 + 1/362880x^9 - 1/39916800x^11 + ...

> Evaluate sin(x) at 1 using 15 terms
Evaluating sin(x) at x=1 using 15 terms:
209594293/249080832 ~= 0.8414709848086585

> Multiply the series for sin and cos
Product of sin and cos series: x - 2/3x^3 + 2/15x^5 - 4/315x^7 + 2/2835x^9 - 4/155925x^11 + ...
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

The module provided a skeleton REPL and a spec for exercises 1–8, which I completed: greetings, dates, arithmetic in words ("two plus three times four"), Remember/Tell me about, and reusing the last answer ("what is that plus two?"). Everything in the sections above was my extension beyond the spec. That covers the symbolic engine, power series, their parser commands and the `SymTests` test suite.
