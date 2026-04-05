package heftisca.effect

import org.atnos.eff.*
import org.atnos.eff.either.*
import heftisca.*

sealed trait Throw[E, M[_], A]
case class ThrowOp[E, M[_], A](error: E) extends Throw[E, M, A]

given throwHFunctor[E]: HFunctor[[M[_], A] =>> Throw[E, M, A]] with
  extension [F[_], A](hfa: Throw[E, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): Throw[E, G, A] =
      hfa match
        case ThrowOp(e) => ThrowOp(e)  // M を使わないので nat 不使用

def elaborateThrow[E, R](
  using ([X] =>> Either[E, X]) |= R
): [A] => Throw[E, [B] =>> Eff[R, B], A] => Eff[R, A] =
  [A] => (op: Throw[E, [B] =>> Eff[R, B], A]) => op match
    case ThrowOp(e) => left[R, E, A](e)
