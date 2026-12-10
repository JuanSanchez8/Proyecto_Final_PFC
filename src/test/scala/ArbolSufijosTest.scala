import ArbolSufijos._

class ArbolSufijosTest extends munit.FunSuite {

  // Arbol de sufijos de {acac, cact} dado en el enunciado (seccion 3.5.1)
  val t: Trie = Nodo(' ', false, List(
    Nodo('a', false, List(
      Nodo('c', true, List(
        Nodo('a', false, List(Hoja('c', true))),
        Hoja('t', true)
      ))
    )),
    Nodo('c', true, List(
      Nodo('a', false, List(
        Nodo('c', true, List(Hoja('t', true)))
      )),
      Hoja('t', true)
    )),
    Hoja('t', true)
  ))

  val vacio: Trie = Nodo(' ', false, List())

  // ---------------- pertenece ----------------

  test("p1 pertenece: termina en nodo marcado que tiene hijos (ac)") {
    assert(pertenece("ac".toSeq, t))
  }
  test("p2 pertenece: camino largo hasta hoja marcada (cact)") {
    assert(pertenece("cact".toSeq, t))
  }
  test("p3 pertenece: camino existe pero sin marca (ca)") {
    assert(!pertenece("ca".toSeq, t))
  }
  test("p4 pertenece: ningun hijo tiene la letra (g)") {
    assert(!pertenece("g".toSeq, t))
  }
  test("p5 pertenece: llega a hoja con letras pendientes (ta)") {
    assert(!pertenece("ta".toSeq, t))
  }
  test("p6 pertenece: cadena vacia, la raiz no esta marcada") {
    assert(!pertenece(Seq(), t))
  }

  // ---------------- adicionar ----------------

  val a1: Trie = adicionar("ga".toSeq, vacio)
  val a2: Trie = adicionar("gt".toSeq, a1)

  test("ad1 adicionar: crea el camino completo y solo marca el ultimo nodo") {
    assert(pertenece("ga".toSeq, a1))
    assert(!pertenece("g".toSeq, a1))
  }
  test("ad2 adicionar: comparte prefijo y agrega un hermano (gt en {ga})") {
    assert(pertenece("ga".toSeq, a2))
    assert(pertenece("gt".toSeq, a2))
  }
  test("ad3 adicionar: solo marca un nodo intermedio existente (g en {ga, gt})") {
    assert(pertenece("g".toSeq, adicionar("g".toSeq, a2)))
  }
  test("ad4 adicionar: una hoja se convierte en nodo sin perder su marca (gat en {g})") {
    val a4 = adicionar("gat".toSeq, Nodo(' ', false, List(Hoja('g', true))))
    assert(pertenece("g".toSeq, a4))
    assert(pertenece("gat".toSeq, a4))
    assert(!pertenece("ga".toSeq, a4))
  }
  test("ad5 adicionar: agregar una palabra que ya esta no cambia el arbol") {
    assertEquals(adicionar("ga".toSeq, a1), a1)
  }
  test("ad6 adicionar: inmutabilidad, el arbol original no se modifica") {
    adicionar("gt".toSeq, a1)
    assert(!pertenece("gt".toSeq, a1))
  }

  // ---------------- arbolDeSufijos ----------------

  val m: Trie = arbolDeSufijos(Seq("gat".toSeq, "ag".toSeq))

  test("s1 arbolDeSufijos: {acac, cact} construye el arbol del enunciado") {
    assertEquals(arbolDeSufijos(Seq("acac".toSeq, "cact".toSeq)), t)
  }
  test("s2 arbolDeSufijos: todos los sufijos de {gat, ag} quedan en el arbol") {
    Seq("gat", "at", "t", "ag", "g").foreach(w => assert(pertenece(w.toSeq, m), w))
  }
  test("s3 arbolDeSufijos: lo que no es sufijo no queda marcado (ga, a)") {
    Seq("ga", "a").foreach(w => assert(!pertenece(w.toSeq, m), w))
  }
  test("s4 arbolDeSufijos: caso minimo, una palabra de una letra") {
    assertEquals(arbolDeSufijos(Seq("a".toSeq)), Nodo(' ', false, List(Hoja('a', true))): Trie)
  }
  test("s5 arbolDeSufijos: sufijos que se solapan quedan en un mismo camino (aa)") {
    assertEquals(arbolDeSufijos(Seq("aa".toSeq)),
      Nodo(' ', false, List(Nodo('a', true, List(Hoja('a', true))))): Trie)
  }
}
