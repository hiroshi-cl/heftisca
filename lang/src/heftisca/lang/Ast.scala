package heftisca.lang

enum Value:
  case VInt(n: Int)
  case VBool(b: Boolean)
  case VStr(s: String)
  case VUnit
  case VNull

case class ScalaException(className: String, payload: Value)

enum Op:
  case Add, Sub, Mul, Div, Mod
  case Eq, Neq, Lt, Lte, Gt, Gte
  case And, Or

enum Expr:
  case Lit(v: Value)
  case Var(name: String)
  case BinOp(op: Op, l: Expr, r: Expr)
  case Assign(name: String, e: Expr)
  case If(cond: Expr, thenB: Expr, elseB: Expr)
  case Block(stmts: List[Stmt], result: Expr)
  case While(cond: Expr, body: Expr)
  case Break
  case Continue
  case Return(e: Expr)
  case Throw(e: Expr)
  case TryCatchFinally(
    body:    Expr,
    catches: List[(String, String, Expr)],  // (className, binding, handler)
    finally_ : Option[Expr]
  )

enum Stmt:
  case ValDef(name: String, e: Expr)
  case VarDef(name: String, e: Expr)
  case DefDef(name: String, e: Expr)
  case Assign(name: String, e: Expr)
  case ExprStmt(e: Expr)
