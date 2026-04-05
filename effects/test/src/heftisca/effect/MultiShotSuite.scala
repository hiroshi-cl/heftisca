package heftisca.effect

import cats.instances.list.*
import org.atnos.eff.*
import org.atnos.eff.either.*
import org.atnos.eff.{ChooseCreation, ChooseInterpretation}
import ChooseCreation.*, ChooseInterpretation.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import heftisca.effect.*
import heftisca.effect.given
import org.scalatest.funsuite.AnyFunSuite

class MultiShotSuite extends AnyFunSuite:

  type E   = String
  type R   = Fx2[Choose, [X] =>> Either[E, X]]
  type HC  = [M[_], A] =>> Catch[E, M, A]
  type HT  = [M[_], A] =>> Throw[E, M, A]
  type HCT = [M[_], A] =>> CoprodH[HC, HT, M, A]

  val alg: [X] => HCT[[B] =>> Eff[R, B], X] => Eff[R, X] =
    combineAlg[HC, HT, R](elaborateCatch[E, R], elaborateThrow[E, R])

  def runAll(choice: Eff[R, Int]): List[Either[E, Int]] =
    val withEither: Eff[Fx1[Choose], Either[E, Int]] = runEither(choice)
    Eff.run(runChoose[Fx1[Choose], NoFx, Either[E, Int], List](withEither))

  test("multi-shot: each branch elaborated independently"):
    val prog0: Hefty[HCT, Int] = Hefty.pure(42)
    val prog1: Hefty[HCT, Int] = sendInl[HC, HT, Int](CatchOp(
      action  = sendInr[HC, HT, Int](ThrowOp("err")),
      handler = _ => Hefty.pure(99)
    ))
    val choice: Eff[R, Int] = for
      i      <- chooseFrom[R, Int](List(0, 1))
      result <- if i == 0 then elaborate[HCT, R, Int](alg)(prog0)
                          else elaborate[HCT, R, Int](alg)(prog1)
    yield result
    assert(runAll(choice) == List(Right(42), Right(99)))

  test("multi-shot: throw caught independently per branch"):
    // prog1 は throw を Catch で受けて Right(-1) に変換する
    // Choose の各枝が独立した Either コンテキストを持つことを確認
    val prog0: Hefty[HCT, Int] = Hefty.pure(1)
    val prog1: Hefty[HCT, Int] = sendInl[HC, HT, Int](CatchOp(
      action  = sendInr[HC, HT, Int](ThrowOp("boom")),
      handler = _ => Hefty.pure(-1)
    ))
    val choice: Eff[R, Int] = for
      i      <- chooseFrom[R, Int](List(0, 1))
      result <- if i == 0 then elaborate[HCT, R, Int](alg)(prog0)
                          else elaborate[HCT, R, Int](alg)(prog1)
    yield result
    assert(runAll(choice) == List(Right(1), Right(-1)))

  test("multi-shot: uncaught throw short-circuits all branches"):
    // Either が Choose の外側にあるため、未捕捉の throw は全枝を Left にする
    val prog0: Hefty[HCT, Int] = Hefty.pure(1)
    val prog1: Hefty[HCT, Int] = sendInr[HC, HT, Int](ThrowOp("boom"))
    val choice: Eff[R, Int] = for
      i      <- chooseFrom[R, Int](List(0, 1))
      result <- if i == 0 then elaborate[HCT, R, Int](alg)(prog0)
                          else elaborate[HCT, R, Int](alg)(prog1)
    yield result
    assert(runAll(choice) == List(Left("boom")))
