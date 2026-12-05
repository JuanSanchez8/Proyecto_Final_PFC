import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._


package object ReconstCadenasPar {
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def generarSufijos(k: Int): LazyList[Seq[Char]] = {
      if (k == 0) LazyList(Seq())
      else for {
        s <- generarSufijos(k - 1)
        c <- alfabeto
      } yield s :+ c
    }

    def buscar(prefijo: Seq[Char]): Option[Seq[Char]] = {
      val restantes = n - prefijo.length
      if (Math.pow(4, restantes) <= umbral || restantes == 0) {
        generarSufijos(restantes).map(prefijo ++ _).find(o)
      } else {
        val (izq, der) = alfabeto.splitAt(2)
        val (res1, res2) = parallel(
          izq.view.flatMap(c => buscar(prefijo :+ c)).headOption,
          der.view.flatMap(c => buscar(prefijo :+ c)).headOption
        )
        res1.orElse(res2)
      }
    }

    buscar(Seq()).getOrElse(Seq())
  }

  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    @annotation.tailrec
    def iterar(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) sc.headOption.getOrElse(Seq())
      else {
        val candidatos = for {
          s <- sc
          c <- alfabeto
        } yield s :+ c

        val validos =
          if (candidatos.length >= umbral) candidatos.par.filter(o).seq
          else candidatos.filter(o)

        iterar(k + 1, validos)
      }
    }

    iterar(1, Seq(Seq()))
  }
}
