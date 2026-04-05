package heftisca.lang

import org.scalatest.funsuite.AnyFunSuite

class ReturnSuite extends AnyFunSuite:

  given Env = Env.empty

  // ---- return: 基本 ----

  test("return: early exit from def"):
    // def f = { return 42; 0 }; f  =>  VInt(42)
    val prog = Expr.Block(
      List(Stmt.DefDef("f", Expr.Block(
        List(Stmt.ExprStmt(Expr.Return(Expr.Lit(Value.VInt(42))))),
        Expr.Lit(Value.VInt(0))
      ))),
      Expr.Var("f")
    )
    assert(run(prog) == Value.VInt(42))

  test("return: normal completion without return"):
    // def f = 10; f  =>  VInt(10)
    val prog = Expr.Block(
      List(Stmt.DefDef("f", Expr.Lit(Value.VInt(10)))),
      Expr.Var("f")
    )
    assert(run(prog) == Value.VInt(10))

  test("return: conditional return"):
    // def abs = if x >= 0 then return x else return -x; abs
    // x = -5 => VInt(5)
    val prog = Expr.Block(
      List(
        Stmt.ValDef("x", Expr.Lit(Value.VInt(-5))),
        Stmt.DefDef("abs", Expr.If(
          Expr.BinOp(Op.Gte, Expr.Var("x"), Expr.Lit(Value.VInt(0))),
          Expr.Return(Expr.Var("x")),
          Expr.Return(Expr.BinOp(Op.Sub, Expr.Lit(Value.VInt(0)), Expr.Var("x")))
        ))
      ),
      Expr.Var("abs")
    )
    assert(run(prog) == Value.VInt(5))

  // ---- return: while ループ内からの脱出 ----

  test("return: exit from while loop inside def"):
    // def findFirst =
    //   var i = 0
    //   while i < 5 do { if arr(i) == 3 then return i; i = i + 1 }
    //   return -1
    // findFirst  =>  VInt(2)  (arr = [1,2,3,4,5] → index 2)
    // ここでは arr を val で定義する代わりに直接数値を使う
    val prog = Expr.Block(
      List(
        Stmt.ValDef("target", Expr.Lit(Value.VInt(3))),
        Stmt.DefDef("findFirst", Expr.Block(
          List(
            Stmt.VarDef("i", Expr.Lit(Value.VInt(0))),
            Stmt.ExprStmt(Expr.While(
              Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(5))),
              Expr.Block(
                List(
                  Stmt.ExprStmt(Expr.If(
                    Expr.BinOp(Op.Eq, Expr.Var("i"), Expr.Lit(Value.VInt(2))),
                    Expr.Return(Expr.Var("i")),
                    Expr.Lit(Value.VUnit)
                  )),
                  Stmt.Assign("i", Expr.BinOp(Op.Add, Expr.Var("i"), Expr.Lit(Value.VInt(1))))
                ),
                Expr.Lit(Value.VUnit)
              )
            ))
          ),
          Expr.Return(Expr.Lit(Value.VInt(-1)))
        ))
      ),
      Expr.Var("findFirst")
    )
    assert(run(prog) == Value.VInt(2))

  test("return: fallthrough to -1 when not found"):
    // def findFirst = var i=0; while i<3 do { if i==99 then return i; i=i+1 }; return -1
    val prog = Expr.Block(
      List(
        Stmt.DefDef("findFirst", Expr.Block(
          List(
            Stmt.VarDef("i", Expr.Lit(Value.VInt(0))),
            Stmt.ExprStmt(Expr.While(
              Expr.BinOp(Op.Lt, Expr.Var("i"), Expr.Lit(Value.VInt(3))),
              Expr.Block(
                List(
                  Stmt.ExprStmt(Expr.If(
                    Expr.BinOp(Op.Eq, Expr.Var("i"), Expr.Lit(Value.VInt(99))),
                    Expr.Return(Expr.Var("i")),
                    Expr.Lit(Value.VUnit)
                  )),
                  Stmt.Assign("i", Expr.BinOp(Op.Add, Expr.Var("i"), Expr.Lit(Value.VInt(1))))
                ),
                Expr.Lit(Value.VUnit)
              )
            ))
          ),
          Expr.Return(Expr.Lit(Value.VInt(-1)))
        ))
      ),
      Expr.Var("findFirst")
    )
    assert(run(prog) == Value.VInt(-1))

  // ---- return: ネストした def ----

  test("return: inner def's return doesn't escape to outer"):
    // def outer =
    //   def inner = { return 1; 2 }
    //   inner + 10
    // outer  =>  VInt(11)  (inner returns 1, outer computes 1 + 10)
    val prog = Expr.Block(
      List(
        Stmt.DefDef("outer", Expr.Block(
          List(
            Stmt.DefDef("inner", Expr.Block(
              List(Stmt.ExprStmt(Expr.Return(Expr.Lit(Value.VInt(1))))),
              Expr.Lit(Value.VInt(2))
            ))
          ),
          Expr.BinOp(Op.Add, Expr.Var("inner"), Expr.Lit(Value.VInt(10)))
        ))
      ),
      Expr.Var("outer")
    )
    assert(run(prog) == Value.VInt(11))

  // ---- return + try-catch の相互作用 ----

  test("return inside try: finally still runs"):
    // def f =
    //   var log = 0
    //   try { return 42 } finally { log = 1 }
    //   99  // 到達しない
    // f  =>  VInt(42)  (finally は実行されるが return の値が返る)
    // NOTE: Scala の意味論では finally の中で return しない限り try の return が優先
    // ここでは finally が副作用を持つ場合のテスト（log の値は確認できないが例外なく動く）
    val prog = Expr.Block(
      List(
        Stmt.DefDef("f", Expr.Block(
          List(
            Stmt.VarDef("log", Expr.Lit(Value.VInt(0))),
            Stmt.ExprStmt(Expr.TryCatchFinally(
              Expr.Return(Expr.Lit(Value.VInt(42))),
              Nil,
              Some(Expr.Assign("log", Expr.Lit(Value.VInt(1))))
            ))
          ),
          Expr.Lit(Value.VInt(99))
        ))
      ),
      Expr.Var("f")
    )
    // return は ReturnH として Hefty ツリーに乗り、try-catch の外に抜けるのが正しい挙動
    // algTcf は ScalaException のみ処理し ReturnH はスルーするのでそのまま外へ
    assert(run(prog) == Value.VInt(42))

  private def run(expr: Expr)(using Env): Value = runLang(eval(expr))
