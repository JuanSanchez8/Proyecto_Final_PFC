import Oraculo._
import ReconstCadenas._

val sec = Seq('g','a','a','t','c','c','a','g')
val o = crearOraculo(1)(sec)
reconstruirCadenaTurboMejorada(sec.length, o)


def prueba(s: String): Boolean = {
  val sec = s.toSeq
  val o = crearOraculo(1)(sec)
  reconstruirCadenaTurboMejorada(sec.length, o) == sec
}

prueba("a")            // n = 1
prueba("ac")           // n = 2
prueba("gat")          // n = 3, no potencia de 2
prueba("agga")         // n = 4, ejemplo del PDF
prueba("aaaa")         // repetida
prueba("gaatcc")       // n = 6
prueba("acgtacgtacgtacgt")  // n = 16

val s32 = "gaatccagatgaatccagatgaatccagatgg".toSeq   // n = 32
val o32 = crearOraculo(1)(s32)
reconstruirCadenaTurboMejorada(s32.length, o32) == reconstruirCadenaTurbo(s32.length, o32)

import ReconstCadenasPar._

def pruebaPar(s: String, umbral: Int): Boolean = {
  val sec = s.toSeq
  val o = crearOraculo(1)(sec)
  reconstruirCadenaTurboMejoradaPar(umbral)(sec.length, o) == sec
}

pruebaPar("a", 4)
pruebaPar("agga", 1)
pruebaPar("gat", 4)
pruebaPar("gaatcc", 2)
pruebaPar("acgtacgtacgtacgt", 1)
pruebaPar("acgtacgtacgtacgt", 4)
pruebaPar("acgtacgtacgtacgt", 1000)

reconstruirCadenaTurboMejoradaPar(4)(s32.length, o32) == reconstruirCadenaTurboMejorada(s32.length, o32)

def tiempo[A](f: => A): Long = {
  val t0 = System.nanoTime(); f; (System.nanoTime() - t0) / 1000000
}
tiempo(reconstruirCadenaTurboMejorada(s32.length, o32))
tiempo(reconstruirCadenaTurboMejoradaPar(4)(s32.length, o32))

import ArbolSufijos._

val t = arbolDeSufijos(Seq("acac", "cact").map(_.toSeq))
pertenece("ac".toSeq, t)      // true
pertenece("cact".toSeq, t)    // true
pertenece("t".toSeq, t)       // true
pertenece("aa".toSeq, t)      // false


def pruebaAc(s: String): Boolean = {
  val sec = s.toSeq
  val o = crearOraculo(1)(sec)
  reconstruirCadenaTurboAcelerada(sec.length, o) == sec
}

pruebaAc("a")
pruebaAc("ac")
pruebaAc("gat")
pruebaAc("agga")
pruebaAc("aaaa")
pruebaAc("gaatcc")
pruebaAc("acgtacgtacgtacgt")

reconstruirCadenaTurboAcelerada(s32.length, o32) == reconstruirCadenaTurboMejorada(s32.length, o32)

def pruebaAcPar(s: String, umbral: Int): Boolean = {
  val sec = s.toSeq
  val o = crearOraculo(1)(sec)
  reconstruirCadenaTurboAceleradaPar(umbral)(sec.length, o) == sec
}

pruebaAcPar("a", 4)
pruebaAcPar("agga", 1)
pruebaAcPar("gat", 4)
pruebaAcPar("gaatcc", 2)
pruebaAcPar("acgtacgtacgtacgt", 1)
pruebaAcPar("acgtacgtacgtacgt", 4)
pruebaAcPar("acgtacgtacgtacgt", 1000)

reconstruirCadenaTurboAceleradaPar(4)(s32.length, o32) == reconstruirCadenaTurboAcelerada(s32.length, o32)

tiempo(reconstruirCadenaTurboAcelerada(s32.length, o32))
tiempo(reconstruirCadenaTurboAceleradaPar(4)(s32.length, o32))