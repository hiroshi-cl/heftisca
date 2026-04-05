package heftisca.lang

import scala.quoted.*

transparent inline def lang(inline code: Any): heftisca.lang.Expr =
  ${ langImpl('code) }
