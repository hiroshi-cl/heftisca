package heftisca.effect

import org.atnos.eff.*
import org.atnos.eff.either.*
import heftisca.*

sealed trait Catch[E, M[_], A]
case class CatchOp[E, M[_], A](
  action:  M[A],
  handler: E => M[A]
) extends Catch[E, M, A]

given catchHFunctor[E]: HFunctor[[M[_], A] =>> Catch[E, M, A]] with
  extension [F[_], A](hfa: Catch[E, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): Catch[E, G, A] =
      hfa match
        case CatchOp(action, handler) =>
          CatchOp(nat[A](action), e => nat[A](handler(e)))

def elaborateCatch[E, R](
  using ([X] =>> Either[E, X]) /= R
): [A] => Catch[E, [B] =>> Eff[R, B], A] => Eff[R, A] =
  [A] => (op: Catch[E, [B] =>> Eff[R, B], A]) => op match
    case CatchOp(action, handler) => catchLeft(action)(handler)
