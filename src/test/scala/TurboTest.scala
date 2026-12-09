import ReconstCadenas._
import ReconstCadenasPar._

class TurboTest extends SuiteReconstruccion("Turbo", reconstruirCadenaTurbo)

class TurboParU1Test extends SuiteReconstruccion("TurboPar(u=1)", reconstruirCadenaTurboPar(1))

class TurboParU16Test extends SuiteReconstruccion("TurboPar(u=16)", reconstruirCadenaTurboPar(16))

class TurboParU1000Test extends SuiteReconstruccion("TurboPar(u=1000)", reconstruirCadenaTurboPar(1000))

class TurboEquivalenciaTest extends munit.FunSuite {
  for {
    (desc, s) <- CasosPrueba.casos
    u <- Seq(1, 4, 64)
  } test(s"TurboPar(u=$u) == Turbo: $desc") {
    val o = CasosPrueba.oraculo(s)
    assertEquals(reconstruirCadenaTurboPar(u)(s.length, o), reconstruirCadenaTurbo(s.length, o))
  }
}
