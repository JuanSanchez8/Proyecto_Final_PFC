package object ArbolSufijos {

  abstract class Trie
 
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie
 
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  def raiz(t: Trie): Char = t match {
    case Nodo(c, _, _) => c
    case Hoja(c, _)    => c
  }

  def cabezas(t: Trie): Seq[Char] = t match {
    case Nodo(_, _, lt) => lt.map(t => raiz(t))
    case Hoja(c, _)     => Seq[Char](c)
  }
  def marca(t: Trie): Boolean = t match {
  case Nodo(_, m, _) => m
  case Hoja(_, m)    => m
}

def pertenece(s: Seq[Char], t: Trie): Boolean = {
  if (s.isEmpty) marca(t)
  else t match {
    case Hoja(_, _) => false
    case Nodo(_, _, hijos) =>
      val candidatos = hijos.filter(h => raiz(h) == s.head)
      if (candidatos.isEmpty) false else pertenece(s.tail, candidatos.head)
  }
}
def adicionar(s: Seq[Char], t: Trie): Trie ={
  if (s.isEmpty) t match {
    case Nodo(c, _, hijos) => Nodo(c, true, hijos)
    case Hoja(c, _) => Hoja(c, true)
  }
  else t match {
    case Hoja(c, m) => Nodo(c, m, List( adicionar(s.tail, Hoja(s.head, false)) ))
    case Nodo(c, m, hijos) =>
      val candidatos = hijos.filter(h => raiz(h) == s.head)
      if (candidatos.isEmpty) Nodo(c, m, hijos ++ List(adicionar(s.tail, Hoja(s.head, false))))
       else Nodo(c, m, hijos.map(h => if (raiz(h) == s.head) adicionar(s.tail, h) else h))
  }
}
  def sufijos(s: Seq[Char]): Seq[Seq[Char]] = {
    if (s.isEmpty) Seq()
    else  Seq(s) ++ sufijos(s.tail)
  }
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
  val todos = for {
    palabra <- ss
    suf     <- sufijos(palabra)
  } yield suf

    todos.foldLeft( Nodo(' ', false, List()): Trie ) ((arbol, suf) => adicionar(suf, arbol))
  }

}