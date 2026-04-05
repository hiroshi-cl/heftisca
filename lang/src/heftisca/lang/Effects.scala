package heftisca.lang

import heftisca.*

// ---- WhileH ----
sealed trait WhileH[M[_], A]
case class WhileLoop[M[_]](cond: M[Boolean], body: M[Unit]) extends WhileH[M, Unit]

given whileHFunctor: HFunctor[WhileH] with
  extension [F[_], A](hfa: WhileH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): WhileH[G, A] =
      hfa match
        case WhileLoop(cond, body) => WhileLoop(nat[Boolean](cond), nat[Unit](body))

// ---- TryCatchFinallyH ----
sealed trait TryCatchFinallyH[E, M[_], A]
case class TryCatchFinallyOp[E, M[_], A](
  body:    M[A],
  catches: List[(String, E => M[A])],   // (className, handler)
  finally_ : M[Unit]
) extends TryCatchFinallyH[E, M, A]

given tcfHFunctor[E]: HFunctor[[M[_], A] =>> TryCatchFinallyH[E, M, A]] with
  extension [F[_], A](hfa: TryCatchFinallyH[E, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): TryCatchFinallyH[E, G, A] =
      hfa match
        case TryCatchFinallyOp(body, catches, finally_) =>
          TryCatchFinallyOp(
            nat[A](body),
            catches.map((cn, h) => (cn, e => nat[A](h(e)))),
            nat[Unit](finally_)
          )

// ---- WithReturnH ----
sealed trait WithReturnH[M[_], A]
case class WithReturnOp[M[_], A](body: M[A]) extends WithReturnH[M, A]

given withReturnHFunctor: HFunctor[WithReturnH] with
  extension [F[_], A](hfa: WithReturnH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): WithReturnH[G, A] =
      hfa match
        case WithReturnOp(body) => WithReturnOp(nat[A](body))

// ---- WithLocalVarH ----
sealed trait WithLocalVarH[M[_], A]
case class WithLocalVarOp[M[_], A](init: M[Value], body: StoreRef => M[A]) extends WithLocalVarH[M, A]

given withLocalVarHFunctor: HFunctor[WithLocalVarH] with
  extension [F[_], A](hfa: WithLocalVarH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): WithLocalVarH[G, A] =
      hfa match
        case WithLocalVarOp(init, body) =>
          WithLocalVarOp(nat[Value](init), ref => nat[A](body(ref)))

// ---- LoopCtrlH: break / continue シグナル ----
sealed trait LoopCtrlH[M[_], A]
case class BreakOp[M[_], A]()    extends LoopCtrlH[M, A]
case class ContinueOp[M[_], A]() extends LoopCtrlH[M, A]

given loopCtrlHFunctor: HFunctor[LoopCtrlH] with
  extension [F[_], A](hfa: LoopCtrlH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): LoopCtrlH[G, A] = hfa match
      case BreakOp()    => BreakOp()
      case ContinueOp() => ContinueOp()

// ---- StoreOpsH: var 読み書き（一階エフェクト相当） ----
sealed trait StoreOpsH[M[_], A]
case class GetStoreOp[M[_]](ref: StoreRef) extends StoreOpsH[M, Value]
case class PutStoreOp[M[_]](ref: StoreRef, v: Value) extends StoreOpsH[M, Unit]

given storeOpsHFunctor: HFunctor[StoreOpsH] with
  extension [F[_], A](hfa: StoreOpsH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): StoreOpsH[G, A] = hfa match
      case GetStoreOp(ref)    => GetStoreOp(ref)
      case PutStoreOp(ref, v) => PutStoreOp(ref, v)

// ---- ThrowH: throw シグナル（TcfH と密結合） ----
sealed trait ThrowH[M[_], A]
case class ThrowOp[M[_], A](exc: ScalaException) extends ThrowH[M, A]

given throwHFunctor: HFunctor[ThrowH] with
  extension [F[_], A](hfa: ThrowH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): ThrowH[G, A] = hfa match
      case ThrowOp(exc) => ThrowOp(exc)

// ---- ReturnH: return シグナル（WithReturnH と密結合） ----
sealed trait ReturnH[M[_], A]
case class ReturnOp[M[_], A](v: Value) extends ReturnH[M, A]

given returnHFunctor: HFunctor[ReturnH] with
  extension [F[_], A](hfa: ReturnH[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): ReturnH[G, A] = hfa match
      case ReturnOp(v) => ReturnOp(v)

// ---- LangH: 8つの高階エフェクトの合成 ----
// :|: はチェーン時にScala 3のkind推論が効かないため CoprodH で明示的にネスト
type TcfH               = [M[_], A] =>> TryCatchFinallyH[ScalaException, M, A]
type TcfAndThrowH       = [M[_], A] =>> CoprodH[TcfH, ThrowH, M, A]        // TcfH + ThrowH（密結合）
type WithReturnAndReturnH = [M[_], A] =>> CoprodH[WithReturnH, ReturnH, M, A] // WithReturnH + ReturnH（密結合）
type L12    = [M[_], A] =>> CoprodH[WhileH, LoopCtrlH, M, A]
type L123   = [M[_], A] =>> CoprodH[L12, TcfAndThrowH, M, A]
type L1234  = [M[_], A] =>> CoprodH[L123, WithReturnAndReturnH, M, A]
type L12345 = [M[_], A] =>> CoprodH[L1234, WithLocalVarH, M, A]
type LangH  = [M[_], A] =>> CoprodH[L12345, StoreOpsH, M, A]

type LangM[A] = Hefty[LangH, A]
