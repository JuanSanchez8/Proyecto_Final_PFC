import Oraculo._
import scala.annotation.tailrec

package object ReconstCadenas {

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
}
