import org.scalameter._
import scala.util.Random
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

object Benchmark {

  // Genera una secuencia aleatoria de ADN de longitud n con semilla fija para reproducibilidad
  def generarCadena(n: Int): Seq[Char] = {
    val rnd = new Random(42)
    Seq.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
  }

  // Configuración de ScalaMeter para medir el tiempo promedio en milisegundos
  def medirTiempo[T](bloque: => T): Double = {
    val tiempo = config(
      Key.exec.minWarmupRuns -> 1,
      Key.exec.maxWarmupRuns -> 2,
      Key.exec.benchRuns -> 3,
      Key.verbose -> false
    ).withWarmer(new Warmer.Default).measure(bloque)
    tiempo.value
  }

  def main(args: Array[String]): Unit = {
    val umbrales = Seq(1, 4, 16, 64)

    // -------------------------------------------------------------------------
    // 1. PRUEBAS PARA INGENUO vs INGENUO PAR (solo n pequeños por costo 4^n)
    // -------------------------------------------------------------------------
    val tamanosIngenuo = Seq(2, 4, 8)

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
    datosIngenuo.foreach { case (n, u, tSec, tPar, acel) =>
      println(f"$n\t$u\t$tSec%.2f\t\t$tPar%.2f\t\t$acel%.2fx")
    }

    // -------------------------------------------------------------------------
    // 2. PRUEBAS PARA MEJORADO Y VARIANTES TURBO (n en potencias de 2)
    // -------------------------------------------------------------------------
    val tamanosPotencia2 = Seq(4, 8, 16, 32, 64)

    val datosGenerales = for {
      n <- tamanosPotencia2
      sec = generarCadena(n)
      oraculo = crearOraculo(1)(sec)

      // Tiempos secuenciales (se miden una vez por cada tamaño n)
      tMejSec  = medirTiempo(reconstruirCadenaMejorado(n, oraculo))
      tTurSec  = medirTiempo(reconstruirCadenaTurbo(n, oraculo))
      tTurMSec = medirTiempo(reconstruirCadenaTurboMejorada(n, oraculo))
      tTurASec = medirTiempo(reconstruirCadenaTurboAcelerada(n, oraculo))

      u <- umbrales

      // Tiempos paralelos para cada umbral
      tMejPar  = medirTiempo(reconstruirCadenaMejoradoPar(u)(n, oraculo))
      tTurPar  = medirTiempo(reconstruirCadenaTurboPar(u)(n, oraculo))
      tTurMPar = medirTiempo(reconstruirCadenaTurboMejoradaPar(u)(n, oraculo))
      tTurAPar = medirTiempo(reconstruirCadenaTurboAceleradaPar(u)(n, oraculo))
    } yield (
      n, u,
      (tMejSec, tMejPar),
      (tTurSec, tTurPar),
      (tTurMSec, tTurMPar),
      (tTurASec, tTurAPar)
    )

    println("\n=== RESULTADOS: MEJORADO, TURBO, TURBO MEJORADA Y TURBO ACELERADA ===")
    datosGenerales.foreach { case (n, u, (mS, mP), (tS, tP), (tmS, tmP), (taS, taP)) =>
      println(
        f"n=$n%2d | u=$u%2d | " +
          f"Mej: $mS%.1f/$mP%.1f (${mS / mP}%.2fx) | " +
          f"Tur: $tS%.1f/$tP%.1f (${tS / tP}%.2fx) | " +
          f"TurM: $tmS%.1f/$tmP%.1f (${tmS / tmP}%.2fx) | " +
          f"TurA: $taS%.1f/$taP%.1f (${taS / taP}%.2fx)"
      )
    }
  }
}