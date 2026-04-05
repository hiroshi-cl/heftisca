package heftisca.lang

import org.scalatest.funsuite.AnyFunSuite

// lang { ... } マクロを使って Expr ツリーを直接 Scala コードとして書くテスト。
// 既存の *Suite に対応するテストを macro 構文で再現し、同じ Value が返ることを確認する。

class MacroSuite extends AnyFunSuite:

  given Env = Env.empty

  // ---- 算術・リテラル ----

  test("macro: 1 + 2 = 3"):
    assert(run(lang { 1 + 2 }) == Value.VInt(3))

  test("macro: 10 - 3 = 7"):
    assert(run(lang { 10 - 3 }) == Value.VInt(7))

  test("macro: 4 * 5 = 20"):
    assert(run(lang { 4 * 5 }) == Value.VInt(20))

  test("macro: 10 / 2 = 5"):
    assert(run(lang { 10 / 2 }) == Value.VInt(5))

  test("macro: 7 % 3 = 1"):
    assert(run(lang { 7 % 3 }) == Value.VInt(1))

  test("macro: string concat"):
    assert(run(lang { "hello" + " world" }) == Value.VStr("hello world"))

  // ---- 比較・論理 ----

  test("macro: 5 > 3 = true"):
    assert(run(lang { 5 > 3 }) == Value.VBool(true))

  test("macro: 3 > 5 = false"):
    assert(run(lang { 3 > 5 }) == Value.VBool(false))

  test("macro: 2 == 2 = true"):
    assert(run(lang { 2 == 2 }) == Value.VBool(true))

  test("macro: 2 != 3 = true"):
    assert(run(lang { 2 != 3 }) == Value.VBool(true))

  test("macro: true && false = false"):
    assert(run(lang { true && false }) == Value.VBool(false))

  test("macro: true || false = true"):
    assert(run(lang { true || false }) == Value.VBool(true))

  // ---- if-else ----

  test("macro: if-else true branch"):
    assert(run(lang { if 5 > 3 then "yes" else "no" }) == Value.VStr("yes"))

  test("macro: if-else false branch"):
    assert(run(lang { if false then 1 else 2 }) == Value.VInt(2))

  // ---- val / def バインディング ----

  test("macro: val binding"):
    assert(run(lang { val x = 10; x }) == Value.VInt(10))

  test("macro: val used in expression"):
    assert(run(lang { val x = 10; x * 2 }) == Value.VInt(20))

  test("macro: def (CBN): evaluated at reference"):
    assert(run(lang {
      val x = 10
      def double = x * 2
      double
    }) == Value.VInt(20))

  test("macro: def (CBN): re-evaluated on each reference"):
    assert(run(lang {
      val x = 5
      def addX = x + 1
      addX + addX
    }) == Value.VInt(12))

  test("macro: nested blocks"):
    assert(run(lang {
      val x = 3
      val y = x * 2
      x + y
    }) == Value.VInt(9))

  // ---- var と代入 ----

  test("macro: var: read initial value"):
    assert(run(lang { var x = 42; x }) == Value.VInt(42))

  test("macro: var: assign and read"):
    assert(run(lang { var x = 1; x = 99; x }) == Value.VInt(99))

  test("macro: var: multiple vars independent"):
    assert(run(lang {
      var a = 1
      var b = 2
      a = a + b
      a
    }) == Value.VInt(3))

  // ---- while ループ ----

  test("macro: while: basic counting loop"):
    assert(run(lang {
      var i = 0
      while i < 5 do i = i + 1
      i
    }) == Value.VInt(5))

  test("macro: while: accumulate sum 0+1+...+4 = 10"):
    assert(run(lang {
      var i   = 0
      var sum = 0
      while i < 5 do {
        sum = sum + i
        i   = i + 1
      }
      sum
    }) == Value.VInt(10))

  test("macro: while: condition false from the start"):
    assert(run(lang {
      var x = 0
      while false do x = 1
      x
    }) == Value.VInt(0))

  // ---- break / continue ----

  test("macro: break: exit loop early"):
    assert(run(lang {
      var i = 0
      while i < 10 do {
        if i == 3 then break
        i = i + 1
      }
      i
    }) == Value.VInt(3))

  test("macro: continue: skip odd numbers, sum even 1..10 = 30"):
    assert(run(lang {
      var i   = 0
      var sum = 0
      while i < 10 do {
        i = i + 1
        if i % 2 != 0 then continue
        sum = sum + i
      }
      sum
    }) == Value.VInt(30))

  // ---- throw / try-catch-finally ----

  test("macro: throw: unhandled exception propagates"):
    intercept[RuntimeException]:
      run(lang { throw new RuntimeException("boom") })

  test("macro: try-catch: matching catch clause"):
    assert(run(lang {
      try { throw new RuntimeException("oops") }
      catch { case e: RuntimeException => e }
    }) == Value.VStr("oops"))

  test("macro: try-catch: normal body result returned"):
    assert(run(lang {
      try { 1 + 2 }
      catch { case e: RuntimeException => -1 }
    }) == Value.VInt(3))

  test("macro: finally: runs on normal completion"):
    assert(run(lang {
      var log = 0
      try { 42 }
      finally { log = 1 }
      log
    }) == Value.VInt(1))

  test("macro: finally: runs on caught exception"):
    assert(run(lang {
      var log = 0
      try { throw new RuntimeException("err") }
      catch { case e: RuntimeException => () }
      finally { log = 1 }
      log
    }) == Value.VInt(1))

  private def run(expr: Expr)(using Env): Value = runLang(eval(expr))
