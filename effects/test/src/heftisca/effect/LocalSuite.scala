package heftisca.effect

import cats.data.Reader
import cats.syntax.all.*
import org.atnos.eff.*
import org.atnos.eff.reader.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import heftisca.effect.*
import heftisca.effect.given
import org.scalatest.funsuite.AnyFunSuite

class LocalSuite extends AnyFunSuite:

  // ask: 環境を読み出す退化 HO エフェクト (M 未使用)
  sealed trait Ask[Env, M[_], A]
  case class AskOp[Env, M[_]]() extends Ask[Env, M, Env]

  given askHFunctor[Env]: HFunctor[[M[_], A] =>> Ask[Env, M, A]] with
    extension [F[_], A](hfa: Ask[Env, F, A])
      def hfmap[G[_]](nat: [X] => F[X] => G[X]): Ask[Env, G, A] =
        hfa match
          case AskOp() => AskOp()

  def elaborateAsk[Env, R](
    using ([X] =>> Reader[Env, X]) |= R
  ): [A] => Ask[Env, [B] =>> Eff[R, B], A] => Eff[R, A] =
    [A] => (op: Ask[Env, [B] =>> Eff[R, B], A]) => op match
      case AskOp() => ask[R, Env]

  type Env = String
  type R   = Fx1[[X] =>> Reader[Env, X]]
  type HL  = [M[_], A] =>> Local[Env, M, A]
  type HA  = [M[_], A] =>> Ask[Env, M, A]
  type H   = [M[_], A] =>> CoprodH[HL, HA, M, A]
  type ME  = [B] =>> Hefty[H, B]

  val alg: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X] =
    combineAlg[HL, HA, R](elaborateLocal[Env, R], elaborateAsk[Env, R])

  def run(program: Hefty[H, (Env, Env)]): (Env, Env) =
    Eff.run(runReader("hello")(elaborate[H, R, (Env, Env)](alg)(program)))

  test("ask: returns current environment"):
    val program: Hefty[H, (Env, Env)] = for
      outer       <- sendInr[HL, HA, Env](AskOp[Env, ME]())
      localResult <- sendInl[HL, HA, Env](LocalOp(_.toUpperCase, sendInr[HL, HA, Env](AskOp[Env, ME]())))
    yield (outer, localResult)
    assert(run(program) == ("hello", "HELLO"))

  test("local: modifies environment only within scope"):
    // outer ask は元の環境、local の内側は変換後の環境
    val program: Hefty[H, (Env, Env)] = for
      inner <- sendInl[HL, HA, Env](LocalOp(_.toUpperCase, sendInr[HL, HA, Env](AskOp[Env, ME]())))
      outer <- sendInr[HL, HA, Env](AskOp[Env, ME]())
    yield (inner, outer)
    assert(run(program) == ("HELLO", "hello"))
