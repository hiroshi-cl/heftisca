# lang — Scala-like toy language interpreter

A tree-walking interpreter for a Scala-like toy language, built as a worked example of Hefty Algebras.

The key goal is to express control structures that take sub-computations as arguments —
while, try-catch-finally, var scopes, return — as **higher-order effects**, and compose them modularly.

---

## Language spec

### Values

| Constructor | Description |
|-------------|-------------|
| `VInt(n: Int)` | Integer |
| `VBool(b: Boolean)` | Boolean |
| `VStr(s: String)` | String |
| `VUnit` | Unit |
| `VNull` | Null |

### Expressions (Expr)

```scala
Lit(v)                                          // literal
Var(name)                                       // variable reference
BinOp(op, l, r)                                 // binary operation (arithmetic / comparison / logical)
Assign(name, e)                                 // assignment expression (var only)
If(cond, thenB, elseB)                          // conditional
Block(stmts, result)                            // block
While(cond, body)                               // loop
Break / Continue                                // loop control
Return(e)                                       // early return from def
Throw(e)                                        // throw exception
TryCatchFinally(body, catches, finally_)        // exception handling
```

### Statements (Stmt)

```scala
ValDef(name, e)   // val x = e  — immutable binding
VarDef(name, e)   // var x = e  — mutable variable
DefDef(name, e)   // def x = e  — call-by-name (re-evaluated on each reference)
Assign(name, e)   // x = e      — assignment statement (var only)
ExprStmt(e)       // expression statement
```

### Exceptions

```scala
case class ScalaException(className: String, payload: Value)
```

Catch clauses match by prefix of `className` in order (simulating superclass matching).
If no clause matches, the exception is rethrown.

---

## Higher-order effect design

`LangH` is a composite type of 8 effects nested with `CoprodH`.
Each effect is defined and testable independently; they are combined via `combineAlg`.

| Effect | Role | Elaborates to |
|--------|------|---------------|
| `WhileH` | while loop (multi-shot: cond/body evaluated repeatedly) | `runEither[LoopSignal]` locally |
| `LoopCtrlH` | break / continue signals | `left[R, LoopSignal]` |
| `TcfH` | try-catch-finally (finally guaranteed in all paths) | double `catchLeft` |
| `ThrowH` | throw | `left[R, ScalaException]` |
| `WithReturnH` | def body scope (bounds where return is caught) | `runEither[Value]` locally |
| `ReturnH` | return signal | `left[R, Value]` |
| `WithLocalVarH` | var declaration scope (structurally guarantees cleanup) | allocate/free `StoreRef` via `State[Store]` |
| `StoreOpsH` | var read / write | `get` / `modify[Store]` |

### Why higher-order effects?

`WhileH`, `TryCatchFinallyH`, `WithReturnH`, and `WithLocalVarH` all take sub-computations
as arguments and cannot be expressed as first-order algebraic effects.
Hefty Algebras defines them as **higher-order operations** that `elaborate` transforms into
first-order atnos-eff effects.

`WithLocalVarH` in particular guarantees Store cleanup at scope exit through the
**structural scope of elaboration** — safe even when interacting with exceptions.

---

## Effect row R and execution pipeline

```scala
type R = Fx.fx4[
  State[Store, ?],           // heap for mutable variables
  Either[LoopSignal, ?],     // break / continue signals
  Either[ScalaException, ?], // throw signals
  Either[Value, ?]           // return signals
]
```

`runLang` peels the effect layers in this order:

```
elaborate[LangH, R, Value](langAlg)(program)
  → runEither[Value]           // remove EitherReturn
  → runEither[ScalaException]  // remove EitherExc
  → runEither[LoopSignal]      // remove EitherLoop
  → evalState(Store.empty)     // remove State
  → Eff.run
```

The ordering matters: peeling EitherReturn before EitherExc ensures that an exception
thrown outside a while loop is handled before any stray LoopSignal.

---

## Module layout

```
lang/src/heftisca/lang/
  Ast.scala          Value / Op / Expr / Stmt / ScalaException definitions
  Env.scala          Env / Store / StoreRef / EnvEntry definitions
  Effects.scala      8 higher-order effects composing LangH + HFunctor instances
  Interpreter.scala  eval / evalBlock  (AST → LangM[Value] Hefty tree)
  Run.scala          elaborate algebras + atnos-eff execution pipeline

lang/macro/src/heftisca/lang/
  package.scala      lang { ... } macro entry point
  LangMacro.scala    langImpl — compile-time Scala AST → Expr conversion
  Sentinels.scala    break / continue sentinel functions
```

---

## `lang { ... }` macro

The `lang.macro` module provides a compile-time macro that converts a subset of real Scala code
into a `lang` `Expr` AST. This lets you write programs in Scala syntax rather than constructing
the AST by hand.

```scala
import heftisca.lang.*

val program: Expr = lang {
  var i   = 0
  var sum = 0
  while i < 5 do {
    sum = sum + i
    i   = i + 1
  }
  sum
}

runLang(eval(program)(using Env.empty))  // VInt(10)
```

The `lang { ... }` block is expanded entirely at compile time; no runtime overhead is added.
`break` and `continue` are sentinel functions defined in `heftisca.lang`; they are automatically
in scope after `import heftisca.lang.*`.

### Supported constructs

| Scala syntax | `Expr` / `Stmt` produced |
|---|---|
| `1`, `true`, `"s"`, `()`, `null` | `Lit(VInt/VBool/VStr/VUnit/VNull)` |
| `x` | `Var("x")` |
| `a + b`, `a - b`, `a * b`, `a / b`, `a % b` | `BinOp(Add/Sub/Mul/Div/Mod, ...)` |
| `a == b`, `a != b`, `a < b`, `a <= b`, `a > b`, `a >= b` | `BinOp(Eq/Neq/Lt/Lte/Gt/Gte, ...)` |
| `a && b`, `a \|\| b` | `BinOp(And/Or, ...)` |
| `if c then t else f` | `If(c, t, f)` |
| `{ stmts; e }` | `Block(stmts, e)` |
| `while c do body` | `While(c, body)` |
| `break` (sentinel) | `Break` |
| `continue` (sentinel) | `Continue` |
| `return e` (inside a `def` body) | `Return(e)` |
| `throw new X(payload)` | `Throw(payload)` |
| `try { } catch { case e: X => } finally { }` | `TryCatchFinally(...)` |
| `val x = e` | `Stmt.ValDef("x", e)` |
| `var x = e` | `Stmt.VarDef("x", e)` |
| `def x = e` (0-param) | `Stmt.DefDef("x", e)` |
| `x = e` (assignment statement) | `Stmt.Assign("x", e)` |
| `e` (expression statement) | `Stmt.ExprStmt(e)` |

### Restrictions compared to real Scala

1. **`break` / `continue`** — not Scala keywords; you must use the sentinel functions from
   `heftisca.lang` (in scope via `import heftisca.lang.*`).
   `scala.util.control.Breaks.break` is **not** recognised.

2. **`def` with parameters** — only zero-parameter `def x = e` is supported.
   `def f(x: Int) = ...` is a compile error because `Stmt.DefDef` carries no parameter list.

3. **`throw` class name is discarded** — `throw new IOException("msg")` maps to
   `Expr.Throw(Expr.Lit(VStr("msg")))`; the class name `IOException` is lost.
   The interpreter always wraps thrown values as `ScalaException("RuntimeException", payload)`,
   so only catch clauses whose prefix matches `"RuntimeException"` will fire.

4. **`catch` patterns** — only `case e: ExceptionType =>` is supported.
   Guards (`case e: X if pred =>`), union patterns (`case _: A | _: B =>`), and
   anonymous wildcards (`case _ =>`) are not supported and produce a compile error.

5. **`return` at the block top level** — `return e` at the outermost level of `lang { ... }`
   is a non-local return from the enclosing Scala method, causing a compile error or
   `NonLocalReturnControl` at runtime. Use `return` only inside a `def` body within the block,
   where the `def` creates a proper return scope.

6. **No field access, method calls, lambdas, or imports** — `obj.field`, `obj.method(args)`,
   `(x: Int) => x + 1`, `e.asInstanceOf[T]`, and `import` statements inside `lang { ... }`
   all produce a compile-time error: `lang macro: unsupported construct`.

---

## Running the tests

```sh
mill lang.test
```

| Suite | Coverage |
|-------|----------|
| `BasicExprSuite` | literals, arithmetic, comparisons, if-else, val/def bindings |
| `VarAndLoopSuite` | var read/write, while, break, continue |
| `ExceptionSuite` | throw, try-catch (prefix match, rethrow), finally |
| `ReturnSuite` | early return from def, return inside while, nested defs |
| `MacroSuite` | same cases as above written with the `lang { ... }` macro |
