
import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._
import scala.annotation.tailrec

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


  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def filtrarYConsultarPar(
                              prefijos: Seq[Seq[Char]],
                              sc: Seq[Seq[Char]],
                              k: Int
                            ): Seq[Seq[Char]] = {

      if (prefijos.length <= umbral || prefijos.length < 2) {
        for {
          a <- prefijos
          b <- sc
          w = a ++ b
          if w.sliding(k).forall(ventana => sc.contains(ventana))
          if o(w)
        } yield w

      } else {
        val (izq, der) = prefijos.splitAt(prefijos.length / 2)

        val (r1, r2) = parallel(
          filtrarYConsultarPar(izq, sc, k),
          filtrarYConsultarPar(der, sc, k)
        )

        r1 ++ r2
      }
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
      else if (2 * k <= n)
        iterar(2 * k, filtrarYConsultarPar(sck, sck, k))
      else
        finalPar(sck, k)

    if (n <= 0) Seq.empty
    else iterar(1, alfabeto.map(c => Seq(c)).filter(o))
  }


  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def filtrarYConsultarPar(
                              prefijos: Seq[Seq[Char]],
                              sc: Seq[Seq[Char]],
                              trie: Trie,
                              k: Int
                            ): Seq[Seq[Char]] = {

      if (prefijos.length <= umbral || prefijos.length < 2) {
        for {
          a <- prefijos
          b <- sc
          w = a ++ b
          if w.sliding(k).forall(ventana => pertenece(ventana, trie))
          if o(w)
        } yield w

      } else {
        val (izq, der) = prefijos.splitAt(prefijos.length / 2)

        val (r1, r2) = parallel(
          filtrarYConsultarPar(izq, sc, trie, k),
          filtrarYConsultarPar(der, sc, trie, k)
        )

        r1 ++ r2
      }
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
      else if (2 * k <= n) {
        val trie = arbolDeSufijos(sck)
        iterar(2 * k, filtrarYConsultarPar(sck, sck, trie, k))
      }
      else
        finalPar(sck, k)

    if (n <= 0) Seq.empty
    else iterar(1, alfabeto.map(c => Seq(c)).filter(o))
  }
}
