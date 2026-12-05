import ArbolSufijos._
import Oraculo._

package object ReconstCadenas {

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

  // Firmas temporales de los Lotes B y C para que Benchmark compile sin errores
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = ???
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = ???
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = ???
}