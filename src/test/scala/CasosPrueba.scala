import Oraculo._
import scala.util.Random

object CasosPrueba {

  def aleatoria(n: Int, semilla: Long): Seq[Char] = {
    val r = new Random(semilla)
    Seq.fill(n)(alfabeto(r.nextInt(alfabeto.length)))
  }

  val casos: Seq[(String, Seq[Char])] = Seq(
    ("n=1 'a'", "a".toSeq),
    ("n=1 'c'", "c".toSeq),
    ("n=1 'g'", "g".toSeq),
    ("n=1 't'", "t".toSeq),
    ("n=2 'ga'", "ga".toSeq),
    ("n=3 'tgc'", "tgc".toSeq),
    ("n=4 'aaaa'", "aaaa".toSeq),
    ("n=4 'agga'", "agga".toSeq),
    ("n=5 'acgta'", "acgta".toSeq),
    ("n=7 'ttgacca'", "ttgacca".toSeq),
    ("n=8 'acgtacgt'", "acgtacgt".toSeq),
    ("n=10 'gaatccagat'", "gaatccagat".toSeq),
    ("n=16 una sola letra", Seq.fill(16)('t')),
    ("n=12 'acacacacacac'", "acacacacacac".toSeq),
    ("n=9 'gatgatgat'", "gatgatgat".toSeq),
    ("n=6 'acggca'", "acggca".toSeq),
    ("n=11 'aaaaacaaaaa'", "aaaaacaaaaa".toSeq),
    ("n=6 aleatoria", aleatoria(6, 1)),
    ("n=13 aleatoria", aleatoria(13, 2)),
    ("n=16 aleatoria", aleatoria(16, 3)),
    ("n=31 aleatoria", aleatoria(31, 4)),
    ("n=32 aleatoria", aleatoria(32, 5)),
    ("n=64 aleatoria", aleatoria(64, 6)),
    ("n=100 aleatoria", aleatoria(100, 7)),
    ("n=128 aleatoria", aleatoria(128, 8)),
    ("n=257 aleatoria", aleatoria(257, 9))
  )

  def oraculo(s: Seq[Char]): Oraculo = crearOraculo(0)(s)
}

abstract class SuiteReconstruccion(nombre: String, f: (Int, Oraculo) => Seq[Char], maxN: Int = Int.MaxValue)
    extends munit.FunSuite {

  CasosPrueba.casos.filter(_._2.length <= maxN).foreach { case (desc, s) =>
    test(s"$nombre: $desc") {
      val o = CasosPrueba.oraculo(s)
      val r = f(s.length, o)
      assertEquals(r.length, s.length)
      assert(o(r))
      assertEquals(r.mkString, s.mkString)
    }
  }

  test(s"$nombre: n=0") {
    assertEquals(f(0, CasosPrueba.oraculo(Seq.empty)), Seq.empty[Char])
  }
}
