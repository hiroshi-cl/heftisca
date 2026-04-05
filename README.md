# Heftisca

**Proof-of-Concept: Hefty Algebras in Scala 3**, built on [atnos-eff](https://github.com/atnos-org/eff).

> ⚠️ **This is a PoC / learning project.**  
> The goal is to verify that the core ideas of Hefty Algebras can be expressed in Scala 3.  
> It is not intended for production use.

Inspired by the paper  
*"Hefty Algebras: Modular Elaboration of Higher-Order Algebraic Effects"*  
(Casper Bach Poulsen & Cas van der Rest, POPL 2023),  
and by the Haskell reference implementation [heftia](https://github.com/sayo-hs/heftia).

---

## What is this?

Standard algebraic effects handle *first-order* operations (State, Reader, Writer, …).
**Higher-order** effects — like `catch`, `local`, or `listen` — take *computations* as arguments, which makes them tricky to modularize.

Hefty Algebras solve this with two layers:

```
Hefty[H, A]          ← higher-order effects (new, Heftisca)
     │ elaborate(alg)
     ▼
Eff[R, A]            ← first-order effects (atnos-eff, unchanged)
```

`elaborate` folds a `Hefty[H, A]` tree into `Eff[R, A]` using an algebra
`[X] => H[Eff[R,*], X] => Eff[R, X]`, transforming each higher-order node into
first-order atnos-eff operations.

---

## Structure

```
heftisca/
├── core/       HFunctor, Hefty[H,A], elaborate, :|: coproduct
├── effects/    Catch, Local, WriterListen, Throw  (+ test suites)
└── lang/       Tree-walking interpreter for a Scala-like toy language → lang/README.md
```

### Dependencies

| Module    | Depends on              |
|-----------|-------------------------|
| `core`    | eff-core, cats-core     |
| `effects` | core + eff-{either,reader,writer,state} |
| `lang`    | effects                 |

---

## Quick start

```sh
mill effects.test    # Catch, Local, WriterListen, MultiShot tests
mill lang.test       # lang module (toy language interpreter) tests
```

### Catch + Throw via coproduct

```scala
import org.atnos.eff.*
import org.atnos.eff.either.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import heftisca.effect.*
import heftisca.effect.given

type E  = String
type R  = Fx1[[X] =>> Either[E, X]]
type HC = [M[_], A] =>> Catch[E, M, A]
type HT = [M[_], A] =>> Throw[E, M, A]
type HE = [M[_], A] =>> CoprodH[HC, HT, M, A]

val alg = combineAlg[HC, HT, R](elaborateCatch[E, R], elaborateThrow[E, R])

val program: Hefty[HE, Int] =
  sendInl[HC, HT, Int](CatchOp(
    action  = sendInr[HC, HT, Int](ThrowOp("oops")),
    handler = _ => Hefty.pure(42)
  ))

val result = Eff.run(runEither(elaborate[HE, R, Int](alg)(program)))
// Right(42)
```

### Local (Reader environment)

```scala
// local(f)(action) runs action with the environment modified by f
sendInl[HL, HA, Env](LocalOp(_.toUpperCase, sendInr[HL, HA, Env](AskOp())))
// → reads the environment uppercased
```

### WriterListen

```scala
// listen(action) returns (result, accumulatedWrites) and re-emits the writes
sendInl[HWL, HT, (Unit, W)](
  Listen(sendInr[HWL, HT, Unit](TellOp(List("hello"))))
)
// → ((), List("hello")),  outer Writer also receives List("hello")
```

### Multi-shot (Choose + HO effects)

```scala
// elaborate produces a pure Eff value — safe to evaluate multiple times
// chooseFrom branches nondeterministically; each branch elaborates independently
val choice: Eff[R, Int] = for
  i      <- chooseFrom[R, Int](List(0, 1))
  result <- if i == 0 then elaborate[HCT, R, Int](alg)(prog_pure)
                      else elaborate[HCT, R, Int](alg)(prog_catchThrow)
yield result

Eff.run(runChoose[..., List](runEither(choice)))
// List(Right(42), Right(99))
```

---

## Core API

### `HFunctor[H[_[_], _]]`

Typeclass for higher-order functors. Lifts a natural transformation `F ~> G`
through the *inner* monad slot of `H`.

```scala
trait HFunctor[H[_[_], _]]:
  extension [F[_], A](hfa: H[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): H[G, A]
```

### `Hefty[H, A]`

Higher-order free monad. Builds a lazy tree; no stack is consumed at construction time —
only at `elaborate`.

```scala
Hefty.pure(42)          // HVal
Hefty.liftH(op)         // HNode — wraps a single higher-order operation
```

### `elaborate`

The hfold: converts `Hefty[H, A]` → `Eff[R, A]`.

```scala
def elaborate[H[_[_], _]: HFunctor, R, A](
  alg: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X]
)(hefty: Hefty[H, A]): Eff[R, A]
```

### `:|:` (coproduct)

Combines two higher-order effects side by side.

```scala
type HE = [M[_], A] =>> CoprodH[H1, H2, M, A]   // H1 :|: H2

val alg = combineAlg[H1, H2, R](alg1, alg2)      // merge algebras
sendInl[H1, H2, A](op)                            // inject left
sendInr[H1, H2, A](op)                            // inject right
```

---

## Bundled effects

| Effect | Description | Elaborates to |
|--------|-------------|---------------|
| `Catch[E]` | Exception catch with handler | `catchLeft` (eff-either) |
| `Local[Env]` | Reader environment modification | `localReader` (eff-reader) |
| `WriterListen[W]` | Observe / transform written values | `intercept` on Writer (eff-writer) |
| `Throw[E]` | Throw an exception (degenerate HO) | `left` (eff-either) |

---

## lang — Scala-like toy language interpreter

`lang/` is a tree-walking interpreter for a Scala-like toy language, built as a worked example of Hefty Algebras.  
Control structures that take sub-computations as arguments — while, break/continue, var scopes, try-catch-finally, return —  
are each expressed as a higher-order effect, demonstrating modular composition.  
See [lang/README.md](lang/README.md) for details.

---

## Building

Requires [Mill](https://mill-build.org) 1.1.5 and Java 11+.

```sh
mill core.compile
mill effects.compile
mill effects.test
mill lang.test
```

---

## References

- Casper Bach Poulsen & Cas van der Rest,  
  **"Hefty Algebras: Modular Elaboration of Higher-Order Algebraic Effects"**,  
  POPL 2023. https://dl.acm.org/doi/10.1145/3571255

- [heftia](https://github.com/sayo-hs/heftia) — Haskell reference implementation, licensed under [MPL-2.0](https://github.com/sayo-hs/heftia/blob/master/LICENSE)  
  (Heftisca is inspired by heftia's design, not a direct port)

- [atnos-eff](https://github.com/atnos-org/eff) — Scala extensible effects library used as the first-order effect layer

---

## License

This project is licensed under the [MIT License](LICENSE).

## Acknowledgements

This project was developed with assistance from **[Claude Code](https://claude.ai/code)** (Anthropic).
