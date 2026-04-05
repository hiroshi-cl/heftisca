package heftisca.effect

import cats.data.Reader
import org.atnos.eff.*
import org.atnos.eff.reader.*
import heftisca.*

sealed trait Local[Env, M[_], A]
case class LocalOp[Env, M[_], A](
  f:      Env => Env,
  action: M[A]
) extends Local[Env, M, A]

given localHFunctor[Env]: HFunctor[[M[_], A] =>> Local[Env, M, A]] with
  extension [F[_], A](hfa: Local[Env, F, A])
    def hfmap[G[_]](nat: [X] => F[X] => G[X]): Local[Env, G, A] =
      hfa match
        case LocalOp(f, action) => LocalOp(f, nat[A](action))

def elaborateLocal[Env, R](
  using ([X] =>> Reader[Env, X]) /= R
): [A] => Local[Env, [B] =>> Eff[R, B], A] => Eff[R, A] =
  [A] => (op: Local[Env, [B] =>> Eff[R, B], A]) => op match
    case LocalOp(f, action) => localReader(action)(f)
