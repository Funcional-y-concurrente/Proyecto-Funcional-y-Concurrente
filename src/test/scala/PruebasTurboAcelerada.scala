import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

// Ejecutar con: sbt "Test / runMain PruebasTurboAcelerada"
// Mientras falta el trie: sbt "Test / runMain PruebasTurboAcelerada --contrato"
object PruebasTurboAcelerada {
  private val umbrales = Vector(1, 2, 4, 1024)

  private def debeRechazar(ejecucion: => Any): Unit = {
    val rechazo = try {
      ejecucion
      false
    } catch {
      case _: IllegalArgumentException => true
    }
    assert(rechazo, "Se esperaba IllegalArgumentException")
  }

  private def verificar(cadena: Seq[Char]): Unit = {
    val oraculo = crearOraculo(0)(cadena)
    assert(reconstruirCadenaTurboAcelerada(cadena.length, oraculo) == cadena,
      s"Resultado secuencial incorrecto para ${cadena.mkString}")
    umbrales.foreach { umbral =>
      assert(reconstruirCadenaTurboAceleradaPar(umbral)(cadena.length, oraculo) == cadena,
        s"Resultado paralelo incorrecto: n=${cadena.length}, umbral=$umbral")
    }
  }

  private def probarContrato(): Unit = {
    val noConsultar: Oraculo = _ => throw new AssertionError("Consulta inesperada al oraculo")
    assert(reconstruirCadenaTurboAcelerada(0, noConsultar).isEmpty)
    umbrales.foreach { umbral =>
      assert(reconstruirCadenaTurboAceleradaPar(umbral)(0, noConsultar).isEmpty)
    }
    alfabeto.foreach(c => verificar(Vector(c)))

    Vector(-1, 3, 5, 6, Int.MaxValue).foreach { n =>
      debeRechazar(reconstruirCadenaTurboAcelerada(n, noConsultar))
      debeRechazar(reconstruirCadenaTurboAceleradaPar(1)(n, noConsultar))
    }
    Vector(-1, 0).foreach { umbral =>
      debeRechazar(reconstruirCadenaTurboAceleradaPar(umbral)(4, noConsultar))
    }
    debeRechazar(reconstruirCadenaTurboAcelerada(4, _ => false))
    debeRechazar(reconstruirCadenaTurboAceleradaPar(1)(4, _ => false))
  }

  private def probarFiltro(): Unit = {
    val cadena = "acac".toVector
    val oraculo: Oraculo = candidata => {
      // Ambas concatenaciones tienen mitades validas (ac y ca), pero sus
      // ventanas centrales cc o aa deben descartarlas antes del oraculo.
      assert(candidata != "acca".toVector && candidata != "caac".toVector,
        "El filtro dejo pasar una ventana que no pertenece a SC")
      cadena.containsSlice(candidata)
    }
    assert(reconstruirCadenaTurboAcelerada(4, oraculo) == cadena)
    umbrales.foreach { umbral =>
      assert(reconstruirCadenaTurboAceleradaPar(umbral)(4, oraculo) == cadena)
    }
    // El oraculo reconoce letras, pero ninguna cadena de longitud dos.
    val inconsistente: Oraculo = _.length == 1
    debeRechazar(reconstruirCadenaTurboAcelerada(2, inconsistente))
    debeRechazar(reconstruirCadenaTurboAceleradaPar(1)(2, inconsistente))
  }

  private def probarTareas(): Unit = {
    // La instrumentacion mutable esta aislada en las pruebas y es segura
    // entre hilos; los algoritmos de reconstruccion usan datos inmutables.
    val hiloPrincipal = Thread.currentThread()
    val usoOtroHilo = new java.util.concurrent.atomic.AtomicBoolean(false)
    val cadena = "acgt".toVector
    val oraculo: Oraculo = candidata => {
      if (Thread.currentThread() != hiloPrincipal) usoOtroHilo.set(true)
      cadena.containsSlice(candidata)
    }
    assert(reconstruirCadenaTurboAceleradaPar(1024)(4, oraculo) == cadena)
    assert(!usoOtroHilo.get(), "El umbral alto debe mantener esta prueba secuencial")
    assert(reconstruirCadenaTurboAceleradaPar(1)(4, oraculo) == cadena)
    assert(usoOtroHilo.get(), "El umbral bajo debe ejecutar trabajo en otro hilo")
  }

  def main(args: Array[String]): Unit = {
    probarContrato()
    println("Contrato: OK (no requiere las funciones pendientes del trie)")
    if (!args.contains("--contrato")) {
      // Cobertura exhaustiva de las cadenas de longitudes dos y cuatro.
      val pares = for { a <- alfabeto; b <- alfabeto } yield Vector(a, b)
      pares.foreach(verificar)
      (for { a <- pares; b <- pares } yield a ++ b).foreach(verificar)
      Vector("aaaaaaaa", "acacacac", "acgtacgt", "tgcaaagt", "aaaacaaa")
        .foreach(s => verificar(s.toVector))
      val aleatorio = new scala.util.Random(2026L)
      Vector(8, 16, 32, 64).foreach { n =>
        verificar(Vector.fill(n)(alfabeto(aleatorio.nextInt(alfabeto.length))))
      }
      probarFiltro()
      probarTareas()
      println("Reconstruccion, filtrado y paralelismo: OK")
      if (args.contains("--largas")) {
        verificar(Vector.fill(4096)('a'))
        println("Cadena repetitiva de longitud 4096: OK (no es un benchmark)")
      }
    }
  }
}
