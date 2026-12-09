
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

// Costo del oraculo para pruebas funcionales
val costo = 0

// Casos de prueba
val cadenas = Seq(
  "",
  "a",
  "t",
  "aaaa",
  "tttt",
  "agga",
  "acgt",
  "acgta",
  "acgtacgt"
).map(_.toList)

val umbrales = Seq(1, 4, 16, 64)

// Pruebas secuenciales
val pruebasSecuenciales = for {
  s <- cadenas
  n = s.length
  o = crearOraculo(costo)(s)

  ingenuo = reconstruirCadenaIngenuo(n, o)
  mejorado = reconstruirCadenaMejorado(n, o)

} yield (
  s.mkString,
  n,
  ingenuo == s,
  mejorado == s
)

println("=== PRUEBAS SECUENCIALES ===")

pruebasSecuenciales.foreach(println)

// Pruebas paralelas
val pruebasParalelas = for {
  s <- cadenas
  n = s.length
  o = crearOraculo(costo)(s)
  u <- umbrales

  ingenuoPar = reconstruirCadenaIngenuoPar(u)(n, o)
  mejoradoPar = reconstruirCadenaMejoradoPar(u)(n, o)

} yield (
  s.mkString,
  n,
  u,
  ingenuoPar == s,
  mejoradoPar == s
)

println("=== PRUEBAS PARALELAS ===")

pruebasParalelas.foreach(println)

// Verificacion general
val secuencialesCorrectas =
  pruebasSecuenciales.forall(p => p._3 && p._4)

val paralelasCorrectas =
  pruebasParalelas.forall(p => p._4 && p._5)

println(s"Secuenciales correctas: $secuencialesCorrectas")
println(s"Paralelas correctas: $paralelasCorrectas")

// Prueba inicial de ScalaMeter

val cadenaBenchmark = "acgt".toList
val oraculoBenchmark = crearOraculo(1)(cadenaBenchmark)

val tiempoSec = Benchmark.medirTiempo(
  reconstruirCadenaIngenuo(4, oraculoBenchmark)
)

val tiempoPar = Benchmark.medirTiempo(
  reconstruirCadenaIngenuoPar(4)(4, oraculoBenchmark)
)

val aceleracion = tiempoSec / tiempoPar

println(s"Tiempo secuencial: $tiempoSec ms")
println(s"Tiempo paralelo: $tiempoPar ms")
println(s"Aceleracion: ${aceleracion}x")


// Mediciones iniciales del Lote A

val tamanosMedicion = Seq(2, 4)
val umbralesMedicion = Seq(1, 4, 16, 64)

val resultadosMedicion = for {
  n <- tamanosMedicion
  s = Benchmark.generarCadena(n)
  o = crearOraculo(1)(s)

  iSec = Benchmark.medirTiempo(
    reconstruirCadenaIngenuo(n, o)
  )

  mSec = Benchmark.medirTiempo(
    reconstruirCadenaMejorado(n, o)
  )

  u <- umbralesMedicion

  iPar = Benchmark.medirTiempo(
    reconstruirCadenaIngenuoPar(u)(n, o)
  )

  mPar = Benchmark.medirTiempo(
    reconstruirCadenaMejoradoPar(u)(n, o)
  )

} yield (
  n, u,
  iSec, iPar, iSec / iPar,
  mSec, mPar, mSec / mPar
)

println("=== MEDICIONES LOTE A ===")

resultadosMedicion.foreach {
  case (n, u, iS, iP, iA, mS, mP, mA) =>
    println(
      f"n=$n | umbral=$u | " +
        f"Ingenuo: $iS%.2f / $iP%.2f ($iA%.2fx) | " +
        f"Mejorado: $mS%.2f / $mP%.2f ($mA%.2fx)"
    )
}

// Revision del Lote B

val cadenasTurbo = Seq(
  "ac",
  "aaaa",
  "tttt",
  "agga",
  "acgt",
  "acgtacgt"
).map(_.toList)

val pruebasLoteB = for {
  s <- cadenasTurbo
  n = s.length
  o = crearOraculo(0)(s)
  u <- Seq(1, 4, 16, 64)

  turbo = reconstruirCadenaTurbo(n, o)
  turboPar = reconstruirCadenaTurboPar(u)(n, o)

} yield (s.mkString, n, u, turbo == s, turboPar == s)

pruebasLoteB.foreach(println)

val loteBCorrecto = pruebasLoteB.forall(
  p => p._4 && p._5
)

println(s"Lote B correcto: $loteBCorrecto")
