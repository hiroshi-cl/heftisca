package heftisca

import cats.Monad

sealed trait Hefty[H[_[_], _], A]
case class HVal[H[_[_], _], A](value: A) extends Hefty[H, A]
case class HNode[H[_[_], _], X, A](
  op: H[[B] =>> Hefty[H, B], X],
  k:  X => Hefty[H, A]
) extends Hefty[H, A]

object Hefty:
  def pure[H[_[_], _], A](a: A): Hefty[H, A] = HVal(a)

  def liftH[H[_[_], _], A](op: H[[B] =>> Hefty[H, B], A]): Hefty[H, A] =
    HNode(op, HVal(_))

  given heftyMonad[H[_[_], _]]: Monad[[A] =>> Hefty[H, A]] with
    def pure[A](a: A): Hefty[H, A] = HVal(a)
    def flatMap[A, B](fa: Hefty[H, A])(f: A => Hefty[H, B]): Hefty[H, B] =
      fa match
        case HVal(a)      => f(a)
        case HNode(op, k) => HNode(op, x => flatMap(k(x))(f))
    // Note: スタックセーフでないが問題ない。
    // Hefty はデータ構造の構築のみで評価しないため flatMap/tailRecM でスタックを消費しない。
    // スタック消費は elaborate 実行時に発生する（Elaborate.scala 参照）。
    def tailRecM[A, B](a: A)(f: A => Hefty[H, Either[A, B]]): Hefty[H, B] =
      flatMap(f(a)):
        case Left(a2) => tailRecM(a2)(f)
        case Right(b) => pure(b)
