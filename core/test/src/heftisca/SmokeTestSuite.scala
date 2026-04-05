package heftisca

import org.atnos.eff.*
import heftisca.*
import heftisca.Elaborate.*
import org.scalatest.funsuite.AnyFunSuite

class SmokeTestSuite extends AnyFunSuite:

  sealed trait NoOp[M[_], A]
  case class NoOpVal[M[_], A](a: A) extends NoOp[M, A]

  given noOpHFunctor: HFunctor[NoOp] with
    extension [F[_], A](hfa: NoOp[F, A])
      def hfmap[G[_]](nat: [X] => F[X] => G[X]): NoOp[G, A] =
        hfa match
          case NoOpVal(a) => NoOpVal(a)

  test("NoOp: elaborate runs end-to-end"):
    type R = NoFx
    val alg: [X] => NoOp[[B] =>> Eff[R, B], X] => Eff[R, X] =
      [X] => (op: NoOp[[B] =>> Eff[R, B], X]) => op match
        case NoOpVal(a) => Eff.pure(a)
    val program: Hefty[NoOp, Int] = Hefty.liftH(NoOpVal(42))
    val result = Eff.run(elaborate[NoOp, R, Int](alg)(program))
    assert(result == 42)
