package heftisca.effect

import org.atnos.eff.*
import org.atnos.eff.either.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import org.scalatest.funsuite.AnyFunSuite

class CatchSuite extends AnyFunSuite:

  // Catch + Throw を1つのエフェクトに統合した版
  sealed trait CatchThrow[E, M[_], A]
  case class CTCatch[E, M[_], A](action: M[A], handler: E => M[A]) extends CatchThrow[E, M, A]
  case class CTThrow[E, M[_], A](error: E)                         extends CatchThrow[E, M, A]

  given catchThrowHFunctor[E]: HFunctor[[M[_], A] =>> CatchThrow[E, M, A]] with
    extension [F[_], A](hfa: CatchThrow[E, F, A])
      def hfmap[G[_]](nat: [X] => F[X] => G[X]): CatchThrow[E, G, A] =
        hfa match
          case CTCatch(action, handler) => CTCatch(nat(action), e => nat(handler(e)))
          case CTThrow(error)           => CTThrow(error)

  def elaborateCatchThrow[E, R](
    using ([X] =>> Either[E, X]) /= R
  ): [A] => CatchThrow[E, [B] =>> Eff[R, B], A] => Eff[R, A] =
    [A] => (op: CatchThrow[E, [B] =>> Eff[R, B], A]) => op match
      case CTCatch(action, handler) => catchLeft(action)(handler)
      case CTThrow(error)           => left[R, E, A](error)

  type E  = String
  type R  = Fx1[[X] =>> Either[E, X]]
  type HE = [M[_], A] =>> CatchThrow[E, M, A]
  type ME = [B] =>> Hefty[HE, B]

  def run(program: Hefty[HE, Int]): Either[E, Int] =
    Eff.run(runEither(elaborate[HE, R, Int](elaborateCatchThrow[E, R])(program)))

  test("throw inside catch: handler returns 42"):
    val result = run(Hefty.liftH(CTCatch[E, ME, Int](
      action  = Hefty.liftH(CTThrow[E, ME, Int]("oops")),
      handler = _ => Hefty.pure(42)
    )))
    assert(result == Right(42))

  test("no throw: action value returned"):
    val result = run(Hefty.liftH(CTCatch[E, ME, Int](
      action  = Hefty.pure(7),
      handler = _ => Hefty.pure(99)
    )))
    assert(result == Right(7))

  test("uncaught throw: Left with error"):
    val result = run(Hefty.liftH(CTThrow[E, ME, Int]("uncaught")))
    assert(result == Left("uncaught"))
