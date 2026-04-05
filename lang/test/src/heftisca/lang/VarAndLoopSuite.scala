package heftisca.lang

import org.scalatest.funsuite.AnyFunSuite

class VarAndLoopSuite extends AnyFunSuite:

  given Env = Env.empty

  // ---- var 読み書き ----

  test("var: read initial value"):
    // var x = 42; x  =>  VInt(42)
    assert(run(Expr.Block(
      List(Stmt.VarDef("x", Expr.Lit(Value.VInt(42)))),
      Expr.Var("x")
    )) == Value.VInt(42))

  test("var: assign and read"):
    // var x = 1; x = 99; x  =>  VInt(99)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("x", Expr.Lit(Value.VInt(1))),
        Stmt.Assign("x", Expr.Lit(Value.VInt(99)))
      ),
      Expr.Var("x")
    )) == Value.VInt(99))

  test("var: multiple vars independent"):
    // var a = 1; var b = 2; a = a + b; a  =>  VInt(3)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("a", Expr.Lit(Value.VInt(1))),
        Stmt.VarDef("b", Expr.Lit(Value.VInt(2))),
        Stmt.Assign("a", Expr.BinOp(Op.Add, Expr.Var("a"), Expr.Var("b")))
      ),
      Expr.Var("a")
    )) == Value.VInt(3))

  // ---- while ループ ----

  test("while: basic counting loop"):
    // var i = 0; while i < 5 do i = i + 1; i  =>  VInt(5)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("i", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.While(
          Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(5))),
          Expr.Block(
            List(Stmt.Assign("i", Expr.BinOp(Op.Add, Expr.Var("i"), Expr.Lit(Value.VInt(1))))),
            Expr.Lit(Value.VUnit)
          )
        ))
      ),
      Expr.Var("i")
    )) == Value.VInt(5))

  test("while: accumulate sum 0+1+...+4 = 10"):
    // var i = 0; var sum = 0
    // while i < 5 do { sum = sum + i; i = i + 1 }
    // sum  =>  VInt(10)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("i",   Expr.Lit(Value.VInt(0))),
        Stmt.VarDef("sum", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.While(
          Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(5))),
          Expr.Block(
            List(
              Stmt.Assign("sum", Expr.BinOp(Op.Add, Expr.Var("sum"), Expr.Var("i"))),
              Stmt.Assign("i",   Expr.BinOp(Op.Add, Expr.Var("i"),   Expr.Lit(Value.VInt(1))))
            ),
            Expr.Lit(Value.VUnit)
          )
        ))
      ),
      Expr.Var("sum")
    )) == Value.VInt(10))

  test("while: condition false from the start"):
    // var x = 0; while false do x = 1; x  =>  VInt(0)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("x", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.While(
          Expr.Lit(Value.VBool(false)),
          Expr.Block(
            List(Stmt.Assign("x", Expr.Lit(Value.VInt(1)))),
            Expr.Lit(Value.VUnit)
          )
        ))
      ),
      Expr.Var("x")
    )) == Value.VInt(0))

  // ---- break ----

  test("break: exit loop early"):
    // var i = 0
    // while i < 10 do { if i == 3 then break; i = i + 1 }
    // i  =>  VInt(3)
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("i", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.While(
          Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(10))),
          Expr.Block(
            List(Stmt.ExprStmt(
              Expr.If(
                Expr.BinOp(Op.Eq, Expr.Var("i"), Expr.Lit(Value.VInt(3))),
                Expr.Break,
                Expr.Lit(Value.VUnit)
              )
            ),
            Stmt.Assign("i", Expr.BinOp(Op.Add, Expr.Var("i"), Expr.Lit(Value.VInt(1))))),
            Expr.Lit(Value.VUnit)
          )
        ))
      ),
      Expr.Var("i")
    )) == Value.VInt(3))

  // ---- continue ----

  test("continue: skip odd numbers, sum even 0..8 = 20"):
    // var i = 0; var sum = 0
    // while i < 10 do {
    //   i = i + 1
    //   if i % 2 != 0 then continue
    //   sum = sum + i
    // }
    // sum  =>  2+4+6+8+10 = 30
    assert(run(Expr.Block(
      List(
        Stmt.VarDef("i",   Expr.Lit(Value.VInt(0))),
        Stmt.VarDef("sum", Expr.Lit(Value.VInt(0))),
        Stmt.ExprStmt(Expr.While(
          Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(10))),
          Expr.Block(
            List(
              Stmt.Assign("i", Expr.BinOp(Op.Add, Expr.Var("i"), Expr.Lit(Value.VInt(1)))),
              Stmt.ExprStmt(Expr.If(
                Expr.BinOp(Op.Neq, Expr.BinOp(Op.Mod, Expr.Var("i"), Expr.Lit(Value.VInt(2))), Expr.Lit(Value.VInt(0))),
                Expr.Continue,
                Expr.Lit(Value.VUnit)
              )),
              Stmt.Assign("sum", Expr.BinOp(Op.Add, Expr.Var("sum"), Expr.Var("i")))
            ),
            Expr.Lit(Value.VUnit)
          )
        ))
      ),
      Expr.Var("sum")
    )) == Value.VInt(30))

  private def run(expr: Expr)(using Env): Value = runLang(eval(expr))
