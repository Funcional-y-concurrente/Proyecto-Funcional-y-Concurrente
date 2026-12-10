import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import scala.util.Random

// ---------------------------------------------------------------------------
// Pruebas de correctitud y tiempo para Turbo / TurboMejorada y sus paralelas.
//
// costoOraculo = 0 -> mide el costo algorítmico sin el Thread.sleep del oráculo.
// costoOraculo = 1 -> incluye el costo real de 1 ms por consulta.
//
// Resultados de referencia con la versión optimizada (costoOraculo = 0):
//   1024: Turbo 108.37 s | TurboMejorada 12.30 s | TurboPar(64) 50.17 s | TurboMejoradaPar(64) 3.77 s
//   2048: TurboMejorada 28.94 s | TurboMejoradaPar(64) 9.37 s
//   4096: TurboMejorada 181.86 s | TurboMejoradaPar(64) 59.85 s
//
// La corrida completa prueba 5 umbrales por n; para una prueba rápida,
// reducir `umbrales` o comentar los n más grandes.
// ---------------------------------------------------------------------------
val random = new Random(2026)
val costoOraculo = 0

def secAlAzar(n: Int): Seq[Char] =
  Seq.fill(n)(alfabeto(random.nextInt(alfabeto.length)))

def medir[A](nombre: String, f: => A, esperado: A): Unit = {
  val t0 = System.nanoTime()
  val r = f
  val ms = (System.nanoTime() - t0) / 1e6
  val ok = r == esperado
  println(f"$nombre%-52s $ms%12.2f ms   ok=$ok")
}

val umbrales = List(1, 8, 32, 128, 512)

println("=== Turbo / TurboPar ===")
val nsTurbo = List(8, 16, 32, 64, 128, 256, 512, 1024)

nsTurbo.foreach { n =>
  val s = secAlAzar(n)
  val o = crearOraculo(costoOraculo)(s)
  println(s"-- n = $n --")
  medir(s"Turbo n=$n", reconstruirCadenaTurbo(n, o), s)
  umbrales.foreach { u =>
    medir(s"TurboPar n=$n umbral=$u", reconstruirCadenaTurboPar(u)(n, o), s)
  }
}

println("=== TurboMejorada / TurboMejoradaPar ===")
val nsMejorada = List(8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096)

nsMejorada.foreach { n =>
  val s = secAlAzar(n)
  val o = crearOraculo(costoOraculo)(s)
  println(s"-- n = $n --")
  medir(s"TurboMejorada n=$n", reconstruirCadenaTurboMejorada(n, o), s)
  umbrales.foreach { u =>
    medir(s"TurboMejoradaPar n=$n umbral=$u", reconstruirCadenaTurboMejoradaPar(u)(n, o), s)
  }
}

// Casos borde
println("=== Casos borde ===")
List(
  Seq('a'),
  Seq('a', 'a'),
  Seq('a', 'c', 'g', 't'),
  Seq('a', 'a', 'a', 'a'),
  Seq('t', 'g', 'c', 'a')
).foreach { s =>
  val o = crearOraculo(costoOraculo)(s)
  medir(s"Turbo borde ${s.mkString}", reconstruirCadenaTurbo(s.length, o), s)
  medir(s"TurboMejorada borde ${s.mkString}", reconstruirCadenaTurboMejorada(s.length, o), s)
  medir(s"TurboPar borde ${s.mkString}", reconstruirCadenaTurboPar(1)(s.length, o), s)
  medir(s"TurboMejoradaPar borde ${s.mkString}", reconstruirCadenaTurboMejoradaPar(1)(s.length, o), s)
}

println("FIN DE LAS PRUEBAS")
