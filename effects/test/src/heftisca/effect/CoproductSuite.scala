package heftisca.effect

import org.atnos.eff.*
import org.atnos.eff.either.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import heftisca.effect.*
import heftisca.effect.given
import org.scalatest.funsuite.AnyFunSuite

class CoproductSuite extends AnyFunSuite:

  type E  = String
  type R  = Fx1[[X] =>> Either[E, X]]
  type HC = [M[_], A] =>> Catch[E, M, A]
  type HT = [M[_], A] =>> Throw[E, M, A]
  type HE = [M[_], A] =>> CoprodH[HC, HT, M, A]
  type ME = [B] =>> Hefty[HE, B]

  val alg: [X] => HE[[B] =>> Eff[R, B], X] => Eff[R, X] =
    combineAlg[HC, HT, R](elaborateCatch[E, R], elaborateThrow[E, R])

  def run(program: Hefty[HE, Int]): Either[E, Int] =
    Eff.run(runEither(elaborate[HE, R, Int](alg)(program)))

  test("Catch :|: Throw — throw caught: Right(42)"):
    val result = run(
      sendInl[HC, HT, Int](CatchOp(
        action  = sendInr[HC, HT, Int](ThrowOp("oops")),
        handler = _ => Hefty.pure(42)
      ))
    )
    assert(result == Right(42))

  test("Catch :|: Throw — no throw: Right(7)"):
    val result = run(
      sendInl[HC, HT, Int](CatchOp(
        action  = Hefty.pure(7),
        handler = _ => Hefty.pure(99)
      ))
    )
    assert(result == Right(7))

  test("Catch :|: Throw — uncaught throw: Left"):
    val result = run(sendInr[HC, HT, Int](ThrowOp("uncaught")))
    assert(result == Left("uncaught"))
