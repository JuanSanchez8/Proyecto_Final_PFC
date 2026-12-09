
import org.scalameter._
import scala.util.Random
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

object Benchmark {

  // Genera una secuencia aleatoria de ADN de longitud n
  // con semilla fija para reproducibilidad
  def generarCadena(n: Int): Seq[Char] = {
    val rnd = new Random(42)
    Seq.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
  }

  // Configuracion de ScalaMeter para medir tiempos en milisegundos
  def medirTiempo[T](bloque: => T): Double = {
    val tiempo = config(
      Key.exec.minWarmupRuns := 2,
      Key.exec.maxWarmupRuns := 3,
      Key.exec.benchRuns := 5,
      Key.verbose := false
    ).withWarmer(new Warmer.Default).measure(bloque)

    tiempo.value
  }

  def main(args: Array[String]): Unit = {

    val umbrales = Seq(1, 4, 16, 64)

    // -------------------------------------------------------------------------
    // 1. PRUEBAS PARA INGENUO vs INGENUO PAR
    // -------------------------------------------------------------------------

    val tamanosIngenuo = Seq(2, 4, 6)

    println("Iniciando mediciones del algoritmo Ingenuo...")

    val datosIngenuo = for {
      n <- tamanosIngenuo
      sec = generarCadena(n)
      oraculo = crearOraculo(1)(sec)

      tSec = medirTiempo(reconstruirCadenaIngenuo(n, oraculo))

      u <- umbrales

      tPar = medirTiempo(reconstruirCadenaIngenuoPar(u)(n, oraculo))

    } yield (n, u, tSec, tPar, tSec / tPar)

    println("=== RESULTADOS: INGENUO vs INGENUO PAR ===")
    println("n\tUmbral\tSec (ms)\tPar (ms)\tAceleracion")

    datosIngenuo.foreach {
      case (n, u, tSec, tPar, acel) =>
        println(f"$n%d\t$u%d\t$tSec%.2f\t\t$tPar%.2f\t\t$acel%.2fx")
    }

    // -------------------------------------------------------------------------
    // 2. PRUEBAS PARA MEJORADO Y TURBO
    // -------------------------------------------------------------------------

    val tamanosPotencia2 = Seq(4, 8, 16, 32, 64)

    println("\nIniciando mediciones de Mejorado y Turbo...")

    val datosGenerales = for {
      n <- tamanosPotencia2
      sec = generarCadena(n)
      oraculo = crearOraculo(1)(sec)

      // Tiempos secuenciales
      tMejSec = medirTiempo(reconstruirCadenaMejorado(n, oraculo))
      tTurSec = medirTiempo(reconstruirCadenaTurbo(n, oraculo))

      // Lote C: pendiente de integrar
      // tTurMSec = medirTiempo(reconstruirCadenaTurboMejorada(n, oraculo))
      // tTurASec = medirTiempo(reconstruirCadenaTurboAcelerada(n, oraculo))

      u <- umbrales

      // Tiempos paralelos para cada umbral
      tMejPar = medirTiempo(reconstruirCadenaMejoradoPar(u)(n, oraculo))
      tTurPar = medirTiempo(reconstruirCadenaTurboPar(u)(n, oraculo))

      // Lote C: pendiente de integrar
      // tTurMPar = medirTiempo(reconstruirCadenaTurboMejoradaPar(u)(n, oraculo))
      // tTurAPar = medirTiempo(reconstruirCadenaTurboAceleradaPar(u)(n, oraculo))

    } yield (
      n, u,
      (tMejSec, tMejPar),
      (tTurSec, tTurPar)
    )

    // -------------------------------------------------------------------------
    // 3. RESULTADOS DEL ALGORITMO MEJORADO
    // -------------------------------------------------------------------------

    println("\n=== RESULTADOS: MEJORADO vs MEJORADO PAR ===")
    println("n\tUmbral\tSec (ms)\tPar (ms)\tAceleracion")

    datosGenerales.foreach {
      case (n, u, (mS, mP), _) =>
        println(f"$n%d\t$u%d\t$mS%.2f\t\t$mP%.2f\t\t${mS / mP}%.2fx")
    }

    // -------------------------------------------------------------------------
    // 4. RESULTADOS DEL ALGORITMO TURBO
    // -------------------------------------------------------------------------

    println("\n=== RESULTADOS: TURBO vs TURBO PAR ===")
    println("n\tUmbral\tSec (ms)\tPar (ms)\tAceleracion")

    datosGenerales.foreach {
      case (n, u, _, (tS, tP)) =>
        println(f"$n%d\t$u%d\t$tS%.2f\t\t$tP%.2f\t\t${tS / tP}%.2fx")
    }

    println("\n=== MEDICIONES FINALIZADAS ===")
  }
}
