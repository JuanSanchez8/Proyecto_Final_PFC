
//import ArbolSufijos._
import Oraculo._
import scala.annotation.tailrec

package object ReconstCadenas {

  // Lote A: Algoritmo ingenuo
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    def generar(k: Int): LazyList[Seq[Char]] = {
      if (k == 0) LazyList(Seq())
      else for {
        s <- generar(k - 1)
        c <- alfabeto
      } yield s :+ c
    }
    generar(n).find(o).getOrElse(Seq())
  }

  // Lote A: Algoritmo mejorado
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    @annotation.tailrec
    def iterar(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) sc.headOption.getOrElse(Seq())
      else {
        val candidatos = for {
          s <- sc
          c <- alfabeto
        } yield s :+ c
        iterar(k + 1, candidatos.filter(o))
      }
    }
    iterar(1, Seq(Seq()))
  }

  // Lote B: Algoritmo Turbo
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {

    def duplicar(sc: Seq[Seq[Char]]): Seq[Seq[Char]] =
      for {
        a <- sc
        b <- sc
        w = a ++ b
        if o(w)
      } yield w

    def candidatosFinales(sc: Seq[Seq[Char]], k: Int): Iterator[Seq[Char]] = {
      val solape = 2 * k - n
      for {
        a <- sc.iterator
        b <- sc.iterator
        if a.drop(k - solape) == b.take(solape)
      } yield a ++ b.drop(solape)
    }

    @tailrec
    def iterar(k: Int, sck: Seq[Seq[Char]]): Seq[Char] =
      if (sck.isEmpty) Seq.empty
      else if (k == n) sck.head
      else if (2 * k <= n) iterar(2 * k, duplicar(sck))
      else candidatosFinales(sck, k).find(o).getOrElse(Seq.empty)

    if (n <= 0) Seq.empty
    else iterar(1, alfabeto.map(c => Seq(c)).filter(o))
  }

  // Firmas temporales del Lote C
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = ???

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = ???
}
