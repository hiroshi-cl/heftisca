package heftisca.effect

import cats.{Monoid, Traverse, ~>}
import cats.data.Writer
import cats.syntax.all.*
import org.atnos.eff.*
import org.atnos.eff.writer.*
import org.atnos.eff.Interpret.*
import heftisca.*

sealed trait WriterListen[W, M[_], A]
// GADT: Listen[W, M, I] の外向き型は (I, W)
case class Listen[W, M[_], I](action: M[I])             extends WriterListen[W, M, (I, W)]
case class Censor[W, M[_], A](f: W => W, action: M[A]) extends WriterListen[W, M, A]

given writerListenHFunctor[W]: HFunctor[[M[_], A] =>> WriterListen[W, M, A]] with
  extension [F[_], A](hfa: WriterListen[W, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): WriterListen[W, G, A] =
      hfa match
        case Listen(action)    => Listen(nat(action))
        case Censor(f, action) => Censor(f, nat(action))

def elaborateWriterListen[W: Monoid, R](
  using ([X] =>> Writer[W, X]) /= R
): [A] => WriterListen[W, [B] =>> Eff[R, B], A] => Eff[R, A] =
  [A] => (op: WriterListen[W, [B] =>> Eff[R, B], A]) =>

    // Listen の内側の型 I を捕捉するヘルパー
    def listenEff[I](action: Eff[R, I]): Eff[R, (I, W)] =
      intercept[R, [X] =>> Writer[W, X], I, (I, W)](action)(
        new Interpreter[[X] =>> Writer[W, X], R, I, (I, W)] {
          def onPure(a: I): Eff[R, (I, W)] =
            Eff.pure((a, Monoid[W].empty))

          def onEffect[X](wx: Writer[W, X], k: Continuation[R, X, (I, W)]): Eff[R, (I, W)] =
            val (w, x) = wx.run
            // 外側のスタックへ write を再 emit し、継続結果に w を合成
            tell[R, W](w) >> Eff.impure(x, k, (iw: (I, W)) => (iw._1, w |+| iw._2))

          def onLastEffect[X](wx: Writer[W, X], k: Continuation[R, X, Unit]): Eff[R, Unit] =
            val (w, x) = wx.run
            tell[R, W](w) >> Eff.impure(x, k)

          def onApplicativeEffect[X, T[_]: Traverse](xs: T[Writer[W, X]], k: Continuation[R, T[X], (I, W)]): Eff[R, (I, W)] =
            val pairs  = Traverse[T].map(xs)(_.run)
            val accW   = Traverse[T].foldLeft(pairs, Monoid[W].empty) { (acc, wx) => acc |+| wx._1 }
            val values = Traverse[T].map(pairs)(_._2)
            tell[R, W](accW) >> Eff.impure(values, k, (iw: (I, W)) => (iw._1, accW |+| iw._2))
        }
      )

    op match
      case Censor(f, action) =>
        interceptNat[R, [X] =>> Writer[W, X], A](action)(
          new (([X] =>> Writer[W, X]) ~> ([X] =>> Writer[W, X])) {
            def apply[X](wx: Writer[W, X]): Writer[W, X] =
              val (w, x) = wx.run
              Writer(f(w), x)
          }
        )
      case Listen(action) =>
        listenEff(action)
