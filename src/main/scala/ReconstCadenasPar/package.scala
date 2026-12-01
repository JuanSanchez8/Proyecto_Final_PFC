import Oraculo._
import common._
import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters._

package object ReconstCadenasPar {

  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def duplicarPar(prefijos: Seq[Seq[Char]], sc: Seq[Seq[Char]]): Seq[Seq[Char]] =
      if (prefijos.length <= umbral || prefijos.length < 2)
        for {
          a <- prefijos
          b <- sc
          w = a ++ b
          if o(w)
        } yield w
      else {
        val (izq, der) = prefijos.splitAt(prefijos.length / 2)
        val (r1, r2) = parallel(duplicarPar(izq, sc), duplicarPar(der, sc))
        r1 ++ r2
      }

    def finalPar(sc: Seq[Seq[Char]], k: Int): Seq[Char] = {
      val solape = 2 * k - n
      val candidatos = for {
        a <- sc
        b <- sc
        if a.drop(k - solape) == b.take(solape)
      } yield a ++ b.drop(solape)
      val encontrado =
        if (candidatos.length <= umbral) candidatos.find(o)
        else candidatos.par.find(o)
      encontrado.getOrElse(Seq.empty)
    }

    @tailrec
    def iterar(k: Int, sck: Seq[Seq[Char]]): Seq[Char] =
      if (sck.isEmpty) Seq.empty
      else if (k == n) sck.head
      else if (2 * k <= n) iterar(2 * k, duplicarPar(sck, sck))
      else finalPar(sck, k)

    if (n <= 0) Seq.empty
    else iterar(1, alfabeto.map(c => Seq(c)).filter(o))
  }
}
