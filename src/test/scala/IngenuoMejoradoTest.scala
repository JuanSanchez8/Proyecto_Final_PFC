import ReconstCadenas._
import ReconstCadenasPar._

class IngenuoTest extends SuiteReconstruccion("Ingenuo", reconstruirCadenaIngenuo, maxN = 8)

class IngenuoParU1Test extends SuiteReconstruccion("IngenuoPar(u=1)", reconstruirCadenaIngenuoPar(1), maxN = 8)

class IngenuoParU64Test extends SuiteReconstruccion("IngenuoPar(u=64)", reconstruirCadenaIngenuoPar(64), maxN = 8)

class IngenuoParU100000Test extends SuiteReconstruccion("IngenuoPar(u=100000)", reconstruirCadenaIngenuoPar(100000), maxN = 8)

class MejoradoTest extends SuiteReconstruccion("Mejorado", reconstruirCadenaMejorado)

class MejoradoParU1Test extends SuiteReconstruccion("MejoradoPar(u=1)", reconstruirCadenaMejoradoPar(1))

class MejoradoParU16Test extends SuiteReconstruccion("MejoradoPar(u=16)", reconstruirCadenaMejoradoPar(16))

class MejoradoParU1000Test extends SuiteReconstruccion("MejoradoPar(u=1000)", reconstruirCadenaMejoradoPar(1000))

class IngenuoMejoradoEquivalenciaTest extends munit.FunSuite {
  for {
    (desc, s) <- CasosPrueba.casos
    u <- Seq(1, 4, 64)
  } {
    if (s.length <= 8)
      test(s"IngenuoPar(u=$u) == Ingenuo: $desc") {
        val o = CasosPrueba.oraculo(s)
        assertEquals(reconstruirCadenaIngenuoPar(u)(s.length, o), reconstruirCadenaIngenuo(s.length, o))
      }
    test(s"MejoradoPar(u=$u) == Mejorado: $desc") {
      val o = CasosPrueba.oraculo(s)
      assertEquals(reconstruirCadenaMejoradoPar(u)(s.length, o), reconstruirCadenaMejorado(s.length, o))
    }
  }
}
