package heftisca.effect

import cats.{Monoid, Traverse}
import cats.data.Writer
import cats.syntax.all.*
import org.atnos.eff.*
import org.atnos.eff.writer.*
import heftisca.*
import heftisca.given
import heftisca.Elaborate.*
import heftisca.effect.*
import heftisca.effect.given
import org.scalatest.funsuite.AnyFunSuite

class WriterListenSuite extends AnyFunSuite:

  sealed trait Tell[W, M[_], A]
  case class TellOp[W, M[_]](value: W) extends Tell[W, M, Unit]

  given tellHFunctor[W]: HFunctor[[M[_], A] =>> Tell[W, M, A]] with
    extension [F[_], A](hfa: Tell[W, F, A])
      def hfmap[G[_]](nat: [X] => F[X] => G[X]): Tell[W, G, A] =
        hfa match
          case TellOp(v) => TellOp(v)

  def elaborateTell[W, R](
    using ([X] =>> Writer[W, X]) |= R
  ): [A] => Tell[W, [B] =>> Eff[R, B], A] => Eff[R, A] =
    [A] => (op: Tell[W, [B] =>> Eff[R, B], A]) => op match
      case TellOp(v) => tell[R, W](v)

  type W   = List[String]
  type R   = Fx1[[X] =>> Writer[W, X]]
  type HWL = [M[_], A] =>> WriterListen[W, M, A]
  type HT  = [M[_], A] =>> Tell[W, M, A]
  type H   = [M[_], A] =>> CoprodH[HWL, HT, M, A]
  type ME  = [B] =>> Hefty[H, B]

  given Monoid[W] = cats.instances.list.catsKernelStdMonoidForList

  val alg: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X] =
    combineAlg[HWL, HT, R](elaborateWriterListen[W, R], elaborateTell[W, R])

  def runW[A](program: Hefty[H, A]): (A, W) =
    Eff.run(runWriterMonoid(elaborate[H, R, A](alg)(program)))

  test("Listen: observes tell and re-emits"):
    val prog: Hefty[H, (Unit, W)] =
      sendInl[HWL, HT, (Unit, W)](
        Listen[W, ME, Unit](sendInr[HWL, HT, Unit](TellOp(List("hello"))))
      )
    val (result, outer) = runW(prog)
    assert(result == ((), List("hello")))
    assert(outer  == List("hello"))

  test("Censor: transforms written values"):
    val prog: Hefty[H, Unit] =
      sendInl[HWL, HT, Unit](
        Censor[W, ME, Unit](_.map(_.toUpperCase), sendInr[HWL, HT, Unit](TellOp(List("hello"))))
      )
    val (result, outer) = runW(prog)
    assert(result == ())
    assert(outer  == List("HELLO"))

  test("Listen + Censor: listen observes censored output"):
    val prog: Hefty[H, (Unit, W)] =
      sendInl[HWL, HT, (Unit, W)](
        Listen[W, ME, Unit](
          sendInl[HWL, HT, Unit](
            Censor[W, ME, Unit](_.map(_.toUpperCase), sendInr[HWL, HT, Unit](TellOp(List("hello"))))
          )
        )
      )
    val (result, outer) = runW(prog)
    assert(result == ((), List("HELLO")))
    assert(outer  == List("HELLO"))
