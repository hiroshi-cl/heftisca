package heftisca.lang

type StoreRef = Int

enum EnvEntry:
  case Val(v: Value)
  case Var(ref: StoreRef)
  case Def(body: Expr)

type Env   = Map[String, EnvEntry]
type Store = Map[StoreRef, Value]

object Env:
  val empty: Env = Map.empty

object Store:
  val empty: Store = Map.empty
