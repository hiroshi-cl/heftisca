package heftisca

import org.atnos.eff.Eff

// Note: スタックセーフではない。
// Hefty の構築はデータ構造の積み上げのみでスタックを消費しないが、
// elaborate 実行時に run が再帰するため、深い Hefty 式ではスタックオーバーフローの可能性がある。
private class Elaborator[H[_[_], _]: HFunctor, R](
  alg: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X]
):
  def run[A](hefty: Hefty[H, A]): Eff[R, A] =
    hefty match
      case HVal(a) => Eff.pure(a)
      case HNode(op, k) =>
        val mapped = op.hfmap([X] => (h: Hefty[H, X]) => run(h))
        alg(mapped).flatMap(x => run(k(x)))

object Elaborate:
  def elaborate[H[_[_], _]: HFunctor, R, A](
    alg: [X] => H[[B] =>> Eff[R, B], X] => Eff[R, X]
  )(hefty: Hefty[H, A]): Eff[R, A] =
    Elaborator[H, R](alg).run(hefty)
