package heftisca.lang

import org.scalatest.funsuite.AnyFunSuite

class ExceptionSuite extends AnyFunSuite:

  given Env = Env.empty

  // ---- throw → unhandled ----

  test("throw: unhandled exception propagates as sys.error"):
    intercept[RuntimeException]:
      run(Expr.Throw(Expr.Lit(Value.VStr("boom"))))

  // ---- try-catch: 基本 ----

  test("try-catch: matching catch clause"):
    // try { throw RuntimeException("oops") }
    // catch { case ("RuntimeException", e) => e }
    // => VStr("oops")
    val prog = Expr.TryCatchFinally(
      Expr.Throw(Expr.Lit(Value.VStr("oops"))),
      List(("RuntimeException", "e", Expr.Var("e"))),
      None
    )
    assert(run(prog) == Value.VStr("oops"))

  test("try-catch: className prefix match (superclass)"):
    // throw IOException はPrefix "IO" で捕まえられる
    val prog = Expr.TryCatchFinally(
      Expr.Block(
        List(Stmt.ExprStmt(Expr.Throw(Expr.Lit(Value.VStr("file not found"))))),
        Expr.Lit(Value.VUnit)
      ),
      List(("IO", "e", Expr.BinOp(Op.Add, Expr.Lit(Value.VStr("io: ")), Expr.Var("e")))),
      None
    )
    // throw が RuntimeException なので IO にはマッチしない → unhandled
    intercept[RuntimeException]:
      run(prog)

  test("try-catch: first matching clause wins"):
    // catches: [("RuntimeException", "e", "first"), ("RuntimeException", "e", "second")]
    // => "first"
    val prog = Expr.TryCatchFinally(
      Expr.Throw(Expr.Lit(Value.VStr("x"))),
      List(
        ("RuntimeException", "e", Expr.Lit(Value.VStr("first"))),
        ("RuntimeException", "e", Expr.Lit(Value.VStr("second")))
      ),
      None
    )
    assert(run(prog) == Value.VStr("first"))

  test("try-catch: no matching clause rethrows"):
    // throw RuntimeException; catch ("IOException", e) => ... → unhandled
    val prog = Expr.TryCatchFinally(
      Expr.Throw(Expr.Lit(Value.VStr("x"))),
      List(("IOException", "e", Expr.Var("e"))),
      None
    )
    intercept[RuntimeException]:
      run(prog)

  // ---- finally ----

  test("finally: runs on normal completion"):
    // var log = 0; try { 42 } finally { log = 1 }; log => VInt(1)
    val prog = Expr.Block(
      List(
        Stmt.VarDef("log", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.TryCatchFinally(
          Expr.Lit(Value.VInt(42)),
          Nil,
          Some(Expr.Assign("log", Expr.Lit(Value.VInt(1))))
        ))
      ),
      Expr.Var("log")
    )
    assert(run(prog) == Value.VInt(1))

  test("finally: runs on caught exception"):
    // var log = 0
    // try { throw ... } catch { case (_, e) => () } finally { log = 1 }
    // log => VInt(1)
    val prog = Expr.Block(
      List(
        Stmt.VarDef("log", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.TryCatchFinally(
          Expr.Throw(Expr.Lit(Value.VStr("err"))),
          List(("RuntimeException", "e", Expr.Lit(Value.VUnit))),
          Some(Expr.Assign("log", Expr.Lit(Value.VInt(1))))
        ))
      ),
      Expr.Var("log")
    )
    assert(run(prog) == Value.VInt(1))

  test("finally: runs on rethrown exception"):
    // var log = 0
    // try { try { throw ... } finally { log = 1 } } catch { ... }
    // log => VInt(1) even though exception propagates
    val prog = Expr.Block(
      List(
        Stmt.VarDef("log", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.TryCatchFinally(
          Expr.TryCatchFinally(
            Expr.Throw(Expr.Lit(Value.VStr("err"))),
            Nil,  // no catch → rethrow
            Some(Expr.Assign("log", Expr.Lit(Value.VInt(1))))
          ),
          List(("RuntimeException", "e", Expr.Lit(Value.VUnit))),
          None
        ))
      ),
      Expr.Var("log")
    )
    assert(run(prog) == Value.VInt(1))

  // ---- try-catch ネスト ----

  test("nested try-catch: inner catches, outer not triggered"):
    // try {
    //   try { throw ... } catch { case ("RuntimeException", e) => "caught" }
    // } catch { case ("RuntimeException", e) => "outer" }
    // => "caught"
    val prog = Expr.TryCatchFinally(
      Expr.TryCatchFinally(
        Expr.Throw(Expr.Lit(Value.VStr("x"))),
        List(("RuntimeException", "e", Expr.Lit(Value.VStr("caught")))),
        None
      ),
      List(("RuntimeException", "e", Expr.Lit(Value.VStr("outer")))),
      None
    )
    assert(run(prog) == Value.VStr("caught"))

  test("try-catch: normal body result returned"):
    // try { 1 + 2 } catch { ... } => VInt(3)
    val prog = Expr.TryCatchFinally(
      Expr.BinOp(Op.Add, Expr.Lit(Value.VInt(1)), Expr.Lit(Value.VInt(2))),
      List(("RuntimeException", "e", Expr.Lit(Value.VInt(-1)))),
      None
    )
    assert(run(prog) == Value.VInt(3))

  private def run(expr: Expr)(using Env): Value = runLang(eval(expr))
