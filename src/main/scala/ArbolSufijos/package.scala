package object ArbolSufijos {

  // ===================== Estructura (dada por el enunciado) =====================

  // Tipo general de un trie: todo Trie es un Nodo o una Hoja.
  abstract class Trie

  // Nodo con hijos: car = letra del nodo, marcada = si aqui termina una palabra
  // del conjunto, hijos = subarboles que cuelgan de este nodo.
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie

  // Nodo sin hijos.
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  // Devuelve la letra del nodo de arriba de t (no baja por el arbol).
  def raiz(t: Trie): Char = t match {
    case Nodo(c, _, _) => c
    case Hoja(c, _)    => c
  }

  // Devuelve las letras de los hijos inmediatos de t.
  // En una Hoja devuelve su propia letra (asi lo define el enunciado).
  def cabezas(t: Trie): Seq[Char] = t match {
    case Nodo(_, _, lt) => lt.map(t => raiz(t))
    case Hoja(c, _)     => Seq[Char](c)
  }

  // ===================== Funciones del Lote D =====================

  // Funcion auxiliar: devuelve la marca del nodo de arriba de t,
  // es decir, si en ese nodo termina una palabra del conjunto.
  def marca(t: Trie): Boolean = t match {
    case Nodo(_, m, _) => m
    case Hoja(_, m)    => m
  }

  // Responde si la secuencia s esta en el trie t.
  // Recorre el arbol letra por letra desde la raiz, sin devolverse:
  //  - Si no quedan letras: s esta si el nodo donde quedamos esta marcado.
  //  - Si quedan letras y estamos en una Hoja: no hay hijos por donde seguir -> false.
  //  - Si quedan letras y estamos en un Nodo: se busca el hijo con la primera letra.
  //      * Si no existe -> false.
  //      * Si existe -> se sigue buscando el resto de letras (s.tail) en ese hijo.
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    if (s.isEmpty) marca(t)
    else t match {
      case Hoja(_, _) => false
      case Nodo(_, _, hijos) =>
        // Hijos cuya letra es la primera de s (en un trie hay a lo sumo uno)
        val candidatos = hijos.filter(h => raiz(h) == s.head)
        if (candidatos.isEmpty) false else pertenece(s.tail, candidatos.head)
    }
  }

  // Devuelve un trie NUEVO igual a t pero que ademas contiene s (t no se modifica).
  // Sigue el mismo recorrido que pertenece, pero construye lo que falte:
  //  - Si no quedan letras: se marca el nodo actual (se rearma con marcada = true).
  //  - Si quedan letras y es una Hoja: la hoja se convierte en Nodo (conserva letra
  //    y marca) y se le cuelga un hijo nuevo con el resto de la palabra.
  //  - Si quedan letras y es un Nodo:
  //      * Si ningun hijo tiene la primera letra: se agrega un hijo nuevo al final.
  //      * Si un hijo la tiene: se reemplaza ese hijo por su version con s.tail
  //        agregada; los demas hijos quedan iguales.
  // Los hijos nuevos se crean sin marcar (Hoja(s.head, false)); la llamada recursiva
  // marca solo el nodo donde se acaban las letras.
  def adicionar(s: Seq[Char], t: Trie): Trie = {
    if (s.isEmpty) t match {
      case Nodo(c, _, hijos) => Nodo(c, true, hijos)
      case Hoja(c, _)        => Hoja(c, true)
    }
    else t match {
      case Hoja(c, m) => Nodo(c, m, List(adicionar(s.tail, Hoja(s.head, false))))
      case Nodo(c, m, hijos) =>
        val candidatos = hijos.filter(h => raiz(h) == s.head)
        if (candidatos.isEmpty)
          // No existe el camino: se agrega un hijo nuevo con el resto de la palabra
          Nodo(c, m, hijos ++ List(adicionar(s.tail, Hoja(s.head, false))))
        else
          // Existe el camino: se baja por ese hijo y se reemplaza por su version nueva
          Nodo(c, m, hijos.map(h => if (raiz(h) == s.head) adicionar(s.tail, h) else h))
    }
  }

  // Funcion auxiliar: devuelve todos los sufijos no vacios de s.
  // Ej: sufijos("gat") = ["gat", "at", "t"]
  def sufijos(s: Seq[Char]): Seq[Seq[Char]] = {
    if (s.isEmpty) Seq()
    else Seq(s) ++ sufijos(s.tail)
  }

  // Devuelve el arbol de sufijos de ss: un trie con todos los sufijos de todas
  // las secuencias de ss.
  //  1. La expresion for junta en una sola lista los sufijos de cada palabra
  //     (equivale a ss.flatMap(sufijos)).
  //  2. foldLeft parte de un arbol vacio (raiz sin hijos) y agrega los sufijos
  //     uno por uno con adicionar.
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    val todos = for {
      palabra <- ss
      suf     <- sufijos(palabra)
    } yield suf

    // ": Trie" indica que el acumulador es un Trie en general (no solo un Nodo),
    // porque adicionar devuelve un Trie.
    todos.foldLeft(Nodo(' ', false, List()): Trie)((arbol, suf) => adicionar(suf, arbol))
  }

}
