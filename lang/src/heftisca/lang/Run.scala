package heftisca.lang

import cats.data.State
import cats.syntax.all.*
import org.atnos.eff.*
import org.atnos.eff.state.*
import org.atnos.eff.either.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*

// Phase 4: R = State[Store] + Either[LoopSignal] + Either[ScalaException] + Either[Value]

enum LoopSignal { case Break, Continue }

private type StateFx      = [X] =>> State[Store, X]
private type EitherLoop   = [X] =>> Either[LoopSignal, X]
private type EitherExc    = [X] =>> Either[ScalaException, X]
private type EitherReturn = [X] =>> Either[Value, X]

// algWhile 内で runEither[LoopSignal] 後の型  (Member4RL: R - EitherLoop = Fx3[StateFx, EitherExc, EitherReturn])
private type WhileInnerFx  = Fx3[StateFx, EitherExc, EitherReturn]
// algWithReturn 内で runEither[Value] 後の型 (Member4RR: R - EitherReturn = Fx3[StateFx, EitherLoop, EitherExc])
private type ReturnInnerFx = Fx3[StateFx, EitherLoop, EitherExc]
// Fx4 は存在しないため Fx.fx4 (= FxAppend[Fx1[T1], Fx3[T2, T3, T4]]) を使用
private type R             = Fx.fx4[StateFx, EitherLoop, EitherExc, EitherReturn]

// ---- State ヘルパー ----

private def allocRef(v: Value): Eff[R, StoreRef] =
  for
    store <- get[R, Store]
    ref    = if store.isEmpty then 0 else store.keys.max + 1
    _     <- put[R, Store](store + (ref -> v))
  yield ref

private def freeRef(ref: StoreRef): Eff[R, Unit] =
  modify[R, Store](_ - ref)

// ---- Either[ScalaException] ヘルパー ----

private def throwExc[X](exc: ScalaException): Eff[R, X] =
  left[R, ScalaException, X](exc)

// ---- algebras ----

private val algLoopCtrl: [X] => LoopCtrlH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: LoopCtrlH[[B] =>> Eff[R, B], X]) => op match
    case BreakOp()    => left[R, LoopSignal, X](LoopSignal.Break)
    case ContinueOp() => left[R, LoopSignal, X](LoopSignal.Continue)

private val algWhile: [X] => WhileH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: WhileH[[B] =>> Eff[R, B], X]) => op match
    case WhileLoop(condEff, bodyEff) =>
      def loop: Eff[WhileInnerFx, Unit] =
        runEither[R, WhileInnerFx, LoopSignal, Boolean](condEff).flatMap:
          case Right(false) => Eff.pure(())
          case Right(true)  =>
            runEither[R, WhileInnerFx, LoopSignal, Unit](bodyEff).flatMap:
              case Left(LoopSignal.Break)    => Eff.pure(())
              case Left(LoopSignal.Continue) => loop
              case Right(())                 => loop
          case Left(_) => sys.error("loop signal in while condition")
      loop.into[R].asInstanceOf[Eff[R, X]]

private val algThrow: [X] => ThrowH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: ThrowH[[B] =>> Eff[R, B], X]) => op match
    case ThrowOp(exc) => throwExc(exc)

private val algTcf: [X] => TcfH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: TcfH[[B] =>> Eff[R, B], X]) => op match
    case TryCatchFinallyOp(bodyEff, catches, finallyEff) =>
      def matchCatch(exc: ScalaException): Option[Eff[R, X]] =
        catches.collectFirst {
          case (cn, handler) if exc.className.startsWith(cn) => handler(exc)
        }
      // catch 層: マッチしたら handler、全外れは再スロー
      val bodyCaught: Eff[R, X] =
        catchLeft[R, ScalaException, X](bodyEff) { exc =>
          matchCatch(exc).getOrElse(throwExc(exc))
        }
      // finally 層: 正常・例外どちらでも実行
      catchLeft[R, ScalaException, X](
        bodyCaught.flatMap(v => finallyEff.as(v))
      ) { exc =>
        finallyEff >> throwExc(exc)
      }

private val algReturn: [X] => ReturnH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: ReturnH[[B] =>> Eff[R, B], X]) => op match
    case ReturnOp(v) => left[R, Value, X](v)

private val algWithReturn: [X] => WithReturnH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: WithReturnH[[B] =>> Eff[R, B], X]) => op match
    case WithReturnOp(bodyEff) =>
      runEither[R, ReturnInnerFx, Value, X](bodyEff).flatMap:
        case Left(v)  => Eff.pure[ReturnInnerFx, X](v.asInstanceOf[X])  // return で早期脱出
        case Right(x) => Eff.pure[ReturnInnerFx, X](x)                  // 正常終了
      .into[R]

private val algLocalVar: [X] => WithLocalVarH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: WithLocalVarH[[B] =>> Eff[R, B], X]) => op match
    case WithLocalVarOp(initEff, body) =>
      for
        v   <- initEff
        ref <- allocRef(v)
        res <- body(ref)
        _   <- freeRef(ref)
      yield res

private val algStoreOps: [X] => StoreOpsH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: StoreOpsH[[B] =>> Eff[R, B], X]) => op match
    case GetStoreOp(ref) =>
      get[R, Store].map(store =>
        store.getOrElse(ref, sys.error(s"dangling StoreRef: $ref")).asInstanceOf[X]
      )
    case PutStoreOp(ref, v) =>
      modify[R, Store](_ + (ref -> v)).asInstanceOf[Eff[R, X]]

private def stub[H[_[_], _]]: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: H[[B] =>> Eff[R, B], X]) => sys.error("not yet implemented in this phase")

private val langAlg: [X] => LangH[[B] =>> Eff[R, B], X] => Eff[R, X] =
  combineAlg[L12345, StoreOpsH, R](
    combineAlg[L1234, WithLocalVarH, R](
      combineAlg[L123, WithReturnAndReturnH, R](
        combineAlg[L12, TcfAndThrowH, R](
          combineAlg[WhileH, LoopCtrlH, R](algWhile, algLoopCtrl),
          combineAlg[TcfH, ThrowH, R](algTcf, algThrow)
        ),
        combineAlg[WithReturnH, ReturnH, R](algWithReturn, algReturn)
      ),
      algLocalVar
    ),
    algStoreOps
  )

def runLang(program: LangM[Value]): Value =
  val elaborated = elaborate[LangH, R, Value](langAlg)(program)
  // EitherReturn → EitherExc → EitherLoop → State の順で剥がす
  val withoutReturn: Eff[ReturnInnerFx, Either[Value, Value]]                                          = runEither(elaborated)
  val withoutExc:    Eff[Fx2[StateFx, EitherLoop], Either[ScalaException, Either[Value, Value]]]       = runEither(withoutReturn)
  val withoutLoop:   Eff[Fx1[StateFx], Either[LoopSignal, Either[ScalaException, Either[Value, Value]]]] = runEither(withoutExc)
  Eff.run(evalState(Store.empty)(withoutLoop)) match
    case Right(Right(Right(v))) => v
    case Right(Right(Left(v)))  => sys.error(s"unhandled return at top level: $v")
    case Right(Left(exc))       => sys.error(s"unhandled exception: ${exc.className}(${exc.payload})")
    case Left(s)                => sys.error(s"unhandled loop signal outside while: $s")
