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