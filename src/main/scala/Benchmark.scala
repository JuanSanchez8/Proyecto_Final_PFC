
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

  // Configuracion de ScalaMeter
  def medirTiempo[T](bloque: => T): Double = {
    val tiempo = config(
      Key.exec.minWarmupRuns := 2,
      Key.exec.maxWarmupRuns := 3,
      Key.exec.benchRuns := 5,
      Key.verbose := false
    ).withWarmer(new Warmer.Default).measure(bloque)

    tiempo.value
  }

  // Funcion general para comparar un algoritmo
  // secuencial con su version paralela
  def medirAlgoritmo(
                      nombre: String,
                      tamanos: Seq[Int],
                      umbrales: Seq[Int],
                      secuencial: (Int, Oraculo) => Seq[Char],
                      paralela: (Int, Int, Oraculo) => Seq[Char]
                    ): Unit = {

    println(s"\nIniciando mediciones de $nombre...")

    val datos = for {
      n <- tamanos

      sec = generarCadena(n)
      oraculo = crearOraculo(1)(sec)

      // Tiempo secuencial para cada longitud
      tSec = medirTiempo(secuencial(n, oraculo))

      u <- umbrales

      // Tiempo paralelo para cada umbral
      tPar = medirTiempo(paralela(u, n, oraculo))

    } yield (
      n,
      u,
      tSec,
      tPar,
      tSec / tPar
    )

    println(s"\n=== RESULTADOS: $nombre vs $nombre PAR ===")
    println("n\tUmbral\tSec (ms)\tPar (ms)\tAceleracion")

    datos.foreach {
      case (n, u, tSec, tPar, acel) =>
        println(
          f"$n%d\t$u%d\t$tSec%.2f\t\t$tPar%.2f\t\t$acel%.2fx"
        )
    }
  }

  def main(args: Array[String]): Unit = {

    val umbrales = Seq(1, 4, 16, 64)

    val tamanosIngenuo = Seq(2, 4, 6)

    val tamanosPotencia2 = Seq(4, 8, 16, 32, 64)

    // Sin argumentos se ejecuta el benchmark completo.
    // Con el argumento lote-c solo se mide el Lote C.
    val soloLoteC = args.contains("lote-c")

    // ==================================================
    // LOTES A Y B
    // ==================================================

    if (!soloLoteC) {

      // 1. INGENUO
      medirAlgoritmo(
        "INGENUO",
        tamanosIngenuo,
        umbrales,
        (n, o) => reconstruirCadenaIngenuo(n, o),
        (u, n, o) => reconstruirCadenaIngenuoPar(u)(n, o)
      )

      // 2. MEJORADO
      medirAlgoritmo(
        "MEJORADO",
        tamanosPotencia2,
        umbrales,
        (n, o) => reconstruirCadenaMejorado(n, o),
        (u, n, o) => reconstruirCadenaMejoradoPar(u)(n, o)
      )

      // 3. TURBO
      medirAlgoritmo(
        "TURBO",
        tamanosPotencia2,
        umbrales,
        (n, o) => reconstruirCadenaTurbo(n, o),
        (u, n, o) => reconstruirCadenaTurboPar(u)(n, o)
      )
    }

    // ==================================================
    // LOTE C
    // ==================================================

    // 4. TURBO MEJORADA
    medirAlgoritmo(
      "TURBO MEJORADA",
      tamanosPotencia2,
      umbrales,
      (n, o) => reconstruirCadenaTurboMejorada(n, o),
      (u, n, o) => reconstruirCadenaTurboMejoradaPar(u)(n, o)
    )

    // 5. TURBO ACELERADA
    medirAlgoritmo(
      "TURBO ACELERADA",
      tamanosPotencia2,
      umbrales,
      (n, o) => reconstruirCadenaTurboAcelerada(n, o),
      (u, n, o) => reconstruirCadenaTurboAceleradaPar(u)(n, o)
    )

    println("\n=== MEDICIONES FINALIZADAS ===")
  }
}
