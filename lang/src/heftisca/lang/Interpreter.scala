package heftisca.lang

import cats.syntax.all.*
import heftisca.*
import heftisca.given

// ---- Hefty 送信ヘルパー ----
// LangH = CoprodH[L12345, StoreOpsH]
// L12345 = CoprodH[L1234, WithLocalVarH]
// L1234  = CoprodH[L123,  WithReturnH]
// L123   = CoprodH[L12,   TcfH]
// L12    = CoprodH[WhileH, LoopCtrlH]

private def sendWhileLoop(cond: LangM[Boolean], body: LangM[Unit]): LangM[Unit] =
  Hefty.liftH[LangH, Unit](CInl(CInl(CInl(CInl(CInl(WhileLoop(cond, body)))))))

private val sendBreak: LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInl(CInl(CInl(CInr(BreakOp()))))))

private val sendContinue: LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInl(CInl(CInl(CInr(ContinueOp()))))))

private def sendWithLocalVar(v: Value)(body: StoreRef => LangM[Value]): LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInr(WithLocalVarOp(Hefty.pure(v), body))))

private def sendWithReturn(body: LangM[Value]): LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInl(CInr(CInl(WithReturnOp(body))))))

private def sendReturn(v: Value): LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInl(CInr(CInr(ReturnOp(v))))))

private def getVar(ref: StoreRef): LangM[Value] =
  Hefty.liftH[LangH, Value](CInr(GetStoreOp(ref)))

private def putVar(ref: StoreRef, v: Value): LangM[Unit] =
  Hefty.liftH[LangH, Unit](CInr(PutStoreOp(ref, v)))

private def sendThrow(exc: ScalaException): LangM[Value] =
  Hefty.liftH[LangH, Value](CInl(CInl(CInl(CInr(CInr(ThrowOp(exc)))))))

private def sendTryCatch(
  body:    LangM[Value],
  catches: List[(String, ScalaException => LangM[Value])],
  finally_ : LangM[Unit]
): LangM[Value] =
  Hefty.liftH[LangH, Value](
    CInl(CInl(CInl(CInr(CInl(TryCatchFinallyOp(body, catches, finally_))))))
  )

// ---- eval ----

def eval(expr: Expr)(using env: Env): LangM[Value] = expr match
  case Expr.Lit(v) =>
    Hefty.pure(v)

  case Expr.Var(name) =>
    env.get(name) match
      case Some(EnvEntry.Val(v))    => Hefty.pure(v)
      case Some(EnvEntry.Def(body)) => sendWithReturn(eval(body))  // CBN + return スコープ
      case Some(EnvEntry.Var(ref))  => getVar(ref)
      case None                     => sys.error(s"undefined variable: $name")

  case Expr.BinOp(op, l, r) =>
    for
      lv <- eval(l)
      rv <- eval(r)
    yield evalBinOp(op, lv, rv)

  case Expr.If(cond, thenB, elseB) =>
    eval(cond).flatMap:
      case Value.VBool(true)  => eval(thenB)
      case Value.VBool(false) => eval(elseB)
      case v => sys.error(s"type error: if condition must be Bool, got $v")

  case Expr.Block(stmts, result) =>
    evalBlock(stmts, result)

  case Expr.Assign(name, e) =>
    env.get(name) match
      case Some(EnvEntry.Var(ref)) =>
        eval(e).flatMap(v => putVar(ref, v).as(v))
      case _ => sys.error(s"cannot assign to non-var: $name")

  case Expr.While(cond, body) =>
    sendWhileLoop(
      eval(cond).map { case Value.VBool(b) => b; case v => sys.error(s"type error: while condition must be Bool, got $v") },
      eval(body).void
    ).as(Value.VUnit)

  case Expr.Break    => sendBreak
  case Expr.Continue => sendContinue

  case Expr.Throw(e) =>
    eval(e).flatMap(v => sendThrow(ScalaException("RuntimeException", v)))

  case Expr.TryCatchFinally(body, catches, finally_) =>
    val catchHandlers: List[(String, ScalaException => LangM[Value])] =
      catches.map { (cn, binding, handler) =>
        (cn, (exc: ScalaException) => eval(handler)(using env + (binding -> EnvEntry.Val(exc.payload))))
      }
    val finallyEff: LangM[Unit] =
      finally_.fold(Hefty.pure(Value.VUnit))(e => eval(e)).void
    sendTryCatch(eval(body), catchHandlers, finallyEff)
  case Expr.Return(e) =>
    eval(e).flatMap(v => sendReturn(v))

def evalBlock(stmts: List[Stmt], result: Expr)(using env: Env): LangM[Value] =
  stmts match
    case Nil =>
      eval(result)
    case Stmt.ValDef(name, e) :: rest =>
      eval(e).flatMap { v =>
        evalBlock(rest, result)(using env + (name -> EnvEntry.Val(v)))
      }
    case Stmt.DefDef(name, body) :: rest =>
      evalBlock(rest, result)(using env + (name -> EnvEntry.Def(body)))
    case Stmt.ExprStmt(e) :: rest =>
      eval(e) >> evalBlock(rest, result)
    case Stmt.VarDef(name, e) :: rest =>
      eval(e).flatMap { v =>
        sendWithLocalVar(v) { ref =>
          evalBlock(rest, result)(using env + (name -> EnvEntry.Var(ref)))
        }
      }
    case Stmt.Assign(name, e) :: rest =>
      env.get(name) match
        case Some(EnvEntry.Var(ref)) =>
          eval(e).flatMap(v => putVar(ref, v) >> evalBlock(rest, result))
        case _ => sys.error(s"cannot assign to non-var: $name")

private def evalBinOp(op: Op, l: Value, r: Value): Value =
  import Value.*
  import Op.*
  (op, l, r) match
    case (Add, VInt(a),  VInt(b))  => VInt(a + b)
    case (Sub, VInt(a),  VInt(b))  => VInt(a - b)
    case (Mul, VInt(a),  VInt(b))  => VInt(a * b)
    case (Div, VInt(a),  VInt(b))  => VInt(a / b)
    case (Mod, VInt(a),  VInt(b))  => VInt(a % b)
    case (Add, VStr(a),  VStr(b))  => VStr(a + b)
    case (Eq,  a,        b)        => VBool(a == b)
    case (Neq, a,        b)        => VBool(a != b)
    case (Lt,  VInt(a),  VInt(b))  => VBool(a < b)
    case (Lte, VInt(a),  VInt(b))  => VBool(a <= b)
    case (Gt,  VInt(a),  VInt(b))  => VBool(a > b)
    case (Gte, VInt(a),  VInt(b))  => VBool(a >= b)
    case (And, VBool(a), VBool(b)) => VBool(a && b)
    case (Or,  VBool(a), VBool(b)) => VBool(a || b)
    case _ => sys.error(s"type error: cannot apply $op to $l and $r")
