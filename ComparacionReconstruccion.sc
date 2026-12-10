import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import org.scalameter._
import scala.util.Random

// Mediciones opcionales: ejecutar las llamadas deseadas desde una worksheet.
// No se lanzan lotes al abrir el archivo y no se escriben CSV ni reportes.
def cadenaPrueba(n: Int, patron: String = "aleatoria"): Seq[Char] = {
  val random = new Random(2026L + n)
  patron match {
    case "repetida" => List.fill(n)('a')
    case "periodica" => List.tabulate(n)(i => alfabeto(i % 4))
    case "bloques" => List.fill(n / 2)('a') ++ List.fill(n - n / 2)('g')
    case "aleatoria" => List.fill(n)(alfabeto(random.nextInt(4)))
    case _ => throw new IllegalArgumentException("Patron desconocido")
  }
}

def solucion(nombre: String, umbral: Int): (Int, Oraculo) => Seq[Char] =
  (nombre, umbral) match {
    // El valor 0 identifica la version secuencial, no un umbral paralelo.
    case ("ingenuo", 0) => reconstruirCadenaIngenuo
    case ("ingenuo", _) => reconstruirCadenaIngenuoPar(umbral)
    case ("mejorado", 0) => reconstruirCadenaMejorado
    case ("mejorado", _) => reconstruirCadenaMejoradoPar(umbral)
    case ("turbo", 0) => reconstruirCadenaTurbo
    case ("turbo", _) => reconstruirCadenaTurboPar(umbral)
    case ("turboMejorada", 0) => reconstruirCadenaTurboMejorada
    case ("turboMejorada", _) => reconstruirCadenaTurboMejoradaPar(umbral)
    case ("turboAcelerada", 0) => reconstruirCadenaTurboAcelerada
    case ("turboAcelerada", _) => reconstruirCadenaTurboAceleradaPar(umbral)
    case _ => throw new IllegalArgumentException("Algoritmo desconocido")
  }

// Devuelve (umbral, tiempo medio en ms). La comprobacion queda fuera de measure.
def medir(nombre: String, n: Int, umbrales: Seq[Int] = Seq(0, 1, 32, 128),
          patron: String = "aleatoria", costoOraculo: Int = 1): Seq[(Int, Double)] = {
  require(n > 0 && umbrales.forall(_ >= 0))
  val s = cadenaPrueba(n, patron)
  val o = crearOraculo(costoOraculo)(s)
  for {
    u <- umbrales
    f = solucion(nombre, u)
  } yield {
    assert(f(n, o) == s, s"Resultado incorrecto: $nombre, n=$n, umbral=$u")
    val tiempo = config(Key.exec.minWarmupRuns := 2,
      Key.exec.maxWarmupRuns := 4, Key.exec.benchRuns := 3)
      .withWarmer(new Warmer.Default).measure { f(n, o) }
    println(s"$nombre, n=$n, umbral=$u, tiempo=${tiempo.value} ms")
    (u, tiempo.value)
  }
}

// Comprueba una reconstruccion grande sin calentamiento ni repeticiones.
def comprobarEscala(n: Int, patron: String, umbrales: Seq[Int] = Seq(0, 128)): Unit = {
  val s = cadenaPrueba(n, patron)
  val o = crearOraculo(0)(s)
  for (u <- umbrales) {
    assert(solucion("turboAcelerada", u)(n, o) == s,
      s"Turbo Acelerada incorrecta: n=$n, patron=$patron, umbral=$u")
    println(s"OK: n=$n, patron=$patron, umbral=$u")
  }
}

// Ejemplos (descomentar solo la prueba que se quiera ejecutar):
// medir("turboAcelerada", 64)
// comprobarEscala(4096, "periodica")
// Los casos aleatorios grandes pueden requerir mucho tiempo y memoria.
// No se interpreta una ejecucion interrumpida como una prueba superada.
