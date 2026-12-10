import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import scala.util.Random

// Pruebas de correctitud con entradas validas: n es una potencia de dos.
// No se ejecutan lotes grandes ni se generan archivos de resultados.
val costoOraculo = 0
val umbrales = List(1, 8, 32, 128)

def comprobar(s: Seq[Char]): Unit = {
  val o = crearOraculo(costoOraculo)(s)
  val secuencial = reconstruirCadenaTurboAcelerada(s.length, o)
  assert(secuencial == s, s"TurboAcelerada incorrecta para ${s.mkString}")

  umbrales.foreach { u =>
    val paralela = reconstruirCadenaTurboAceleradaPar(u)(s.length, o)
    assert(paralela == s, s"TurboAceleradaPar incorrecta para ${s.mkString}, umbral=$u")
  }
  println(s"OK: ${s.mkString}, n=${s.length}, secuencial y paralela")
}

// Minimo permitido: cada letra. Tambien se comprueban todos los pares.
alfabeto.foreach(c => comprobar(Seq(c)))
val pares = for { a <- alfabeto; b <- alfabeto } yield Seq(a, b)
pares.foreach(comprobar)

// Repeticiones, solapamientos y presencia de todo el alfabeto.
List("aaaa", "acac", "acgt", "tgca", "aaca", "caac",
  "aaaaaaaa", "acacacac", "acgtacgt", "aaaacaaa", "tgcaaagt")
  .foreach(s => comprobar(s.toList))

// Casos reproducibles de tamanos moderados.
val random = new Random(2026)
List(16, 32, 64).foreach { n =>
  comprobar(List.fill(n)(alfabeto(random.nextInt(alfabeto.length))))
}

// El filtro debe descartar acca y caac antes del oraculo: sus mitades son
// validas para acac, pero las ventanas interiores cc y aa no lo son.
val cadenaFiltro = "acac".toList
val oraculoFiltro: Oraculo = s => {
  assert(s != "acca".toList && s != "caac".toList,
    "Se consulto al oraculo una candidata que debia descartar el trie")
  cadenaFiltro.containsSlice(s)
}
assert(reconstruirCadenaTurboAcelerada(4, oraculoFiltro) == cadenaFiltro)
umbrales.foreach { u =>
  assert(reconstruirCadenaTurboAceleradaPar(u)(4, oraculoFiltro) == cadenaFiltro)
}

println("Fin de las pruebas de Turbo Acelerada: todas las comprobaciones pasaron")
