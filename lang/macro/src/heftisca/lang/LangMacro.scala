package heftisca.lang

import scala.quoted.*

def langImpl(code: Expr[Any])(using Quotes): Expr[heftisca.lang.Expr] =
  import quotes.reflect.*

  // ---- Inlined ストリッピング ----

  def stripInlined(term: Term): Term = term match
    case Inlined(_, Nil, body)      => stripInlined(body)
    case Inlined(_, bindings, body) => Block(bindings, stripInlined(body))
    case _                          => term

  // ---- 二項演算子マップ ----

  val binOpMap: Map[String, Expr[heftisca.lang.Op]] = Map(
    "+"  -> '{ heftisca.lang.Op.Add },
    "-"  -> '{ heftisca.lang.Op.Sub },
    "*"  -> '{ heftisca.lang.Op.Mul },
    "/"  -> '{ heftisca.lang.Op.Div },
    "%"  -> '{ heftisca.lang.Op.Mod },
    "==" -> '{ heftisca.lang.Op.Eq  },
    "!=" -> '{ heftisca.lang.Op.Neq },
    "<"  -> '{ heftisca.lang.Op.Lt  },
    "<=" -> '{ heftisca.lang.Op.Lte },
    ">"  -> '{ heftisca.lang.Op.Gt  },
    ">=" -> '{ heftisca.lang.Op.Gte },
    "&&" -> '{ heftisca.lang.Op.And },
    "||" -> '{ heftisca.lang.Op.Or  },
  )

  // ---- 式変換 ----

  def convertExpr(term: Term): Expr[heftisca.lang.Expr] =
    stripInlined(term) match

      // センチネル: break / continue
      case id: Ident if id.symbol.fullName == "heftisca.lang.Sentinels$package$.break"    => '{ heftisca.lang.Expr.Break }
      case id: Ident if id.symbol.fullName == "heftisca.lang.Sentinels$package$.continue" => '{ heftisca.lang.Expr.Continue }

      // リテラル
      case Literal(IntConstant(n))     => '{ heftisca.lang.Expr.Lit(heftisca.lang.Value.VInt(${ Expr(n) })) }
      case Literal(BooleanConstant(b)) => '{ heftisca.lang.Expr.Lit(heftisca.lang.Value.VBool(${ Expr(b) })) }
      case Literal(StringConstant(s))  => '{ heftisca.lang.Expr.Lit(heftisca.lang.Value.VStr(${ Expr(s) })) }
      case Literal(UnitConstant())     => '{ heftisca.lang.Expr.Lit(heftisca.lang.Value.VUnit) }
      case Literal(NullConstant())     => '{ heftisca.lang.Expr.Lit(heftisca.lang.Value.VNull) }

      // 変数参照
      case Ident(name) => '{ heftisca.lang.Expr.Var(${ Expr(name) }) }

      // 二項演算子
      case Apply(Select(lhs, op), List(rhs)) if binOpMap.contains(op) =>
        val langOp = binOpMap(op)
        '{ heftisca.lang.Expr.BinOp($langOp, ${ convertExpr(lhs) }, ${ convertExpr(rhs) }) }

      // 代入式
      case Assign(Ident(name), rhs) =>
        '{ heftisca.lang.Expr.Assign(${ Expr(name) }, ${ convertExpr(rhs) }) }

      // if-then-else
      case If(cond, thenB, elseB) =>
        '{ heftisca.lang.Expr.If(${ convertExpr(cond) }, ${ convertExpr(thenB) }, ${ convertExpr(elseB) }) }

      // ブロック
      case Block(stmts, result) =>
        convertBlock(stmts, result)

      // while
      case While(cond, body) =>
        '{ heftisca.lang.Expr.While(${ convertExpr(cond) }, ${ convertExpr(body) }) }

      // return
      case Return(e, _) =>
        '{ heftisca.lang.Expr.Return(${ convertExpr(e) }) }

      // throw new SomeException(...)
      // Scala 3.3 では throw が Apply(Ident("<special-ops>.throw"), List(expr)) として現れる
      case Apply(fun: Ident, List(inner)) if fun.symbol.fullName == "<special-ops>.throw" =>
        inner match
          case Apply(Select(New(_), "<init>"), List(arg)) =>
            '{ heftisca.lang.Expr.Throw(${ convertExpr(arg) }) }
          case Apply(Select(New(_), "<init>"), Nil) =>
            '{ heftisca.lang.Expr.Throw(heftisca.lang.Expr.Lit(heftisca.lang.Value.VUnit)) }
          case arg =>
            '{ heftisca.lang.Expr.Throw(${ convertExpr(arg) }) }

      // try-catch-finally
      case Try(body, cases, finalizer) =>
        convertTry(body, cases, finalizer)

      // 型注釈を剥がす
      case Typed(inner, _) => convertExpr(inner)

      case other =>
        report.errorAndAbort(s"lang macro: unsupported construct: ${other.show}", other.pos)

  // ---- ブロック変換 ----

  def convertBlock(stmts: List[Statement], result: Term): Expr[heftisca.lang.Expr] =
    val stmtExprs = Expr.ofList(stmts.map(convertStmt))
    val resExpr   = convertExpr(result)
    '{ heftisca.lang.Expr.Block($stmtExprs, $resExpr) }

  // ---- 文変換 ----

  def convertStmt(stmt: Statement): Expr[heftisca.lang.Stmt] =
    stmt match
      case vd: ValDef if vd.symbol.flags.is(Flags.Mutable) =>
        val rhs = convertExpr(vd.rhs.getOrElse(
          report.errorAndAbort(s"lang macro: var '${vd.name}' has no initializer", vd.pos)))
        '{ heftisca.lang.Stmt.VarDef(${ Expr(vd.name) }, $rhs) }

      case vd: ValDef =>
        val rhs = convertExpr(vd.rhs.getOrElse(
          report.errorAndAbort(s"lang macro: val '${vd.name}' has no initializer", vd.pos)))
        '{ heftisca.lang.Stmt.ValDef(${ Expr(vd.name) }, $rhs) }

      case dd: DefDef =>
        if dd.paramss.nonEmpty then
          report.errorAndAbort(
            s"lang macro: def '${dd.name}' has parameters; only zero-param defs are supported",
            dd.pos)
        val rhs = convertExpr(dd.rhs.getOrElse(
          report.errorAndAbort(s"lang macro: def '${dd.name}' has no body", dd.pos)))
        '{ heftisca.lang.Stmt.DefDef(${ Expr(dd.name) }, $rhs) }

      case t: Assign =>
        t match
          case Assign(Ident(name), rhs) =>
            '{ heftisca.lang.Stmt.Assign(${ Expr(name) }, ${ convertExpr(rhs) }) }
          case _ =>
            report.errorAndAbort(s"lang macro: unsupported assignment: ${t.show}", t.pos)

      case t: Term =>
        '{ heftisca.lang.Stmt.ExprStmt(${ convertExpr(t) }) }

      case other =>
        report.errorAndAbort(s"lang macro: unsupported statement: ${other.show}")

  // ---- try-catch-finally 変換 ----

  def convertTry(
    body:      Term,
    cases:     List[CaseDef],
    finalizer: Option[Term]
  ): Expr[heftisca.lang.Expr] =
    val bodyExpr    = convertExpr(body)
    val catchesExpr = Expr.ofList(cases.map(convertCaseDef))
    val finExpr     = finalizer match
      case Some(f) => '{ Some(${ convertExpr(f) }) }
      case None    => '{ None }
    '{ heftisca.lang.Expr.TryCatchFinally($bodyExpr, $catchesExpr, $finExpr) }

  def convertCaseDef(cd: CaseDef): Expr[(String, String, heftisca.lang.Expr)] =
    cd.pattern match
      case Bind(bindingName, Typed(Wildcard(), tpt)) =>
        val className = tpt.tpe.typeSymbol.name
        val handler   = convertExpr(cd.rhs)
        '{ (${ Expr(className) }, ${ Expr(bindingName) }, $handler) }
      case Bind(bindingName, Wildcard()) =>
        val handler = convertExpr(cd.rhs)
        '{ ("", ${ Expr(bindingName) }, $handler) }
      case Wildcard() =>
        val handler = convertExpr(cd.rhs)
        '{ ("", "_", $handler) }
      case _ =>
        report.errorAndAbort(
          "lang macro: unsupported catch pattern; use `case e: ExceptionType =>`",
          cd.pattern.pos)

  // ---- エントリポイント ----

  convertExpr(code.asTerm)
