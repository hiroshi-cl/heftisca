package heftisca

trait HFunctor[H[_[_], _]]:
  extension [F[_], A](hfa: H[F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): H[G, A]

object HFunctor:
  def apply[H[_[_], _]](using ev: HFunctor[H]): HFunctor[H] = ev
