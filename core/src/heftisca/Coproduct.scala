package heftisca

import org.atnos.eff.Eff

sealed trait CoprodH[H1[_[_], _], H2[_[_], _], M[_], A]
case class CInl[H1[_[_], _], H2[_[_], _], M[_], A](v: H1[M, A]) extends CoprodH[H1, H2, M, A]
case class CInr[H1[_[_], _], H2[_[_], _], M[_], A](v: H2[M, A]) extends CoprodH[H1, H2, M, A]

// 高階エフェクト直和の infix 型エイリアス: H1 :|: H2
type :|:[H1[_[_], _], H2[_[_], _]] = [M[_], A] =>> CoprodH[H1, H2, M, A]

given coprodHFunctor[H1[_[_], _], H2[_[_], _]](
  using HFunctor[H1], HFunctor[H2]
): HFunctor[H1 :|: H2] with
  extension [F[_], A](hfa: CoprodH[H1, H2, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): CoprodH[H1, H2, G, A] =
      hfa match
        case CInl(v) => CInl(v.hfmap(nat))
        case CInr(v) => CInr(v.hfmap(nat))

// 二つの algebra を直和の algebra に合成する
def combineAlg[H1[_[_], _], H2[_[_], _], R](
  alg1: [X] => H1[[B] =>> Eff[R, B], X] => Eff[R, X],
  alg2: [X] => H2[[B] =>> Eff[R, B], X] => Eff[R, X]
): [X] => (H1 :|: H2)[[B] =>> Eff[R, B], X] => Eff[R, X] =
  [X] => (op: CoprodH[H1, H2, [B] =>> Eff[R, B], X]) => op match
    case CInl(v) => alg1(v)
    case CInr(v) => alg2(v)

// Hefty プログラム構築ヘルパー
def sendInl[H1[_[_], _], H2[_[_], _], A](
  op: H1[[B] =>> Hefty[H1 :|: H2, B], A]
): Hefty[H1 :|: H2, A] =
  Hefty.liftH(CInl(op))

def sendInr[H1[_[_], _], H2[_[_], _], A](
  op: H2[[B] =>> Hefty[H1 :|: H2, B], A]
): Hefty[H1 :|: H2, A] =
  Hefty.liftH(CInr(op))
