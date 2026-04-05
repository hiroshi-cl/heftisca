package heftisca.lang

import org.scalatest.funsuite.AnyFunSuite

class BasicExprSuite extends AnyFunSuite:

  given Env = Env.empty

  test("arithmetic: 1 + 2 = 3"):
    assert(run(Expr.BinOp(Op.Add, Expr.Lit(Value.VInt(1)), Expr.Lit(Value.VInt(2)))) == Value.VInt(3))

  test("arithmetic: 10 - 3 = 7"):
    assert(run(Expr.BinOp(Op.Sub, Expr.Lit(Value.VInt(10)), Expr.Lit(Value.VInt(3)))) == Value.VInt(7))

  test("arithmetic: 4 * 5 = 20"):
    assert(run(Expr.BinOp(Op.Mul, Expr.Lit(Value.VInt(4)), Expr.Lit(Value.VInt(5)))) == Value.VInt(20))

  test("string concat: \"hello\" + \" world\""):
    assert(run(Expr.BinOp(Op.Add, Expr.Lit(Value.VStr("hello")), Expr.Lit(Value.VStr(" world")))) == Value.VStr("hello world"))

  test("comparison: 5 > 3 = true"):
    assert(run(Expr.BinOp(Op.Gt, Expr.Lit(Value.VInt(5)), Expr.Lit(Value.VInt(3)))) == Value.VBool(true))

  test("comparison: 3 > 5 = false"):
    assert(run(Expr.BinOp(Op.Gt, Expr.Lit(Value.VInt(3)), Expr.Lit(Value.VInt(5)))) == Value.VBool(false))

  test("if-else: true branch"):
    assert(run(Expr.If(
      Expr.BinOp(Op.Gt, Expr.Lit(Value.VInt(5)), Expr.Lit(Value.VInt(3))),
      Expr.Lit(Value.VStr("yes")),
      Expr.Lit(Value.VStr("no"))
    )) == Value.VStr("yes"))

  test("if-else: false branch"):
    assert(run(Expr.If(
      Expr.Lit(Value.VBool(false)),
      Expr.Lit(Value.VInt(1)),
      Expr.Lit(Value.VInt(2))
    )) == Value.VInt(2))

  test("val binding"):
    assert(run(Expr.Block(
      List(Stmt.ValDef("x", Expr.Lit(Value.VInt(10)))),
      Expr.Var("x")
    )) == Value.VInt(10))

  test("val binding: used in expression"):
    assert(run(Expr.Block(
      List(Stmt.ValDef("x", Expr.Lit(Value.VInt(10)))),
      Expr.BinOp(Op.Mul, Expr.Var("x"), Expr.Lit(Value.VInt(2)))
    )) == Value.VInt(20))

  test("def (CBN): evaluated at reference"):
    assert(run(Expr.Block(
      List(
        Stmt.ValDef("x", Expr.Lit(Value.VInt(10))),
        Stmt.DefDef("double", Expr.BinOp(Op.Mul, Expr.Var("x"), Expr.Lit(Value.VInt(2))))
      ),
      Expr.Var("double")
    )) == Value.VInt(20))

  test("def (CBN): re-evaluated on each reference"):
    // def addX = x + 1; addX + addX = (5+1) + (5+1) = 12
    assert(run(Expr.Block(
      List(
        Stmt.ValDef("x", Expr.Lit(Value.VInt(5))),
        Stmt.DefDef("addX", Expr.BinOp(Op.Add, Expr.Var("x"), Expr.Lit(Value.VInt(1))))
      ),
      Expr.BinOp(Op.Add, Expr.Var("addX"), Expr.Var("addX"))
    )) == Value.VInt(12))

  test("nested blocks: inner scope sees outer val"):
    // { val x = 3; { val y = x * 2; x + y } } = 9
    assert(run(Expr.Block(
      List(Stmt.ValDef("x", Expr.Lit(Value.VInt(3)))),
      Expr.Block(
        List(Stmt.ValDef("y", Expr.BinOp(Op.Mul, Expr.Var("x"), Expr.Lit(Value.VInt(2))))),
        Expr.BinOp(Op.Add, Expr.Var("x"), Expr.Var("y"))
      )
    )) == Value.VInt(9))

  test("ExprStmt: expression statement discards value"):
    // { 1 + 1; 42 } = 42
    assert(run(Expr.Block(
      List(Stmt.ExprStmt(Expr.BinOp(Op.Add, Expr.Lit(Value.VInt(1)), Expr.Lit(Value.VInt(1))))),
      Expr.Lit(Value.VInt(42))
    )) == Value.VInt(42))

  private def run(expr: Expr)(using Env): Value = runLang(eval(expr))
