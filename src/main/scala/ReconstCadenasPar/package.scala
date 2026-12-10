import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._
import scala.annotation.tailrec

package object ReconstCadenasPar {

  // Función auxiliar local para generar candidatos de longitud n (usada en Ingenuo)
  private def generarCandidatos(n: Int): Seq[Seq[Char]] = {
    if (n == 0) Seq(Seq())
    else {
      val anteriores = generarCandidatos(n - 1)
      for {
        prefijo <- anteriores
        char <- alfabeto
      } yield prefijo :+ char
    }
  }

  /**
   * Versión Paralela de la Solución Ingenua
   * Usa paralelismo de datos para evaluar el oráculo en múltiples candidatos simultáneamente.
   */
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val todosLosCandidatos = generarCandidatos(n)

    // Si el número de candidatos es menor que el umbral, usamos versión secuencial para evitar overhead
    if (todosLosCandidatos.length < umbral) {
      todosLosCandidatos.find(o).getOrElse(Seq())
    } else {
      // Convertimos a colección paralela y buscamos el primero que cumpla la condición
      // find en paralelo puede ser más rápido si el costo de o(s) es alto
      todosLosCandidatos.par.find(o).getOrElse(Seq()).seq
    }
  }

  /**
   * Versión Paralela de la Solución Mejorada
   * Paraleliza la generación de candidatos y el filtrado por el oráculo en cada paso k.
   */
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def iterar(k: Int, scPrevio: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) scPrevio.head

      // Generación de candidatos SC_k = SC_{k-1} • Sigma
      // Usamos .par para distribuir la generación si el conjunto previo es grande
      val candidatosK = if (scPrevio.length >= umbral / alfabeto.length) {
        scPrevio.par.flatMap(w => alfabeto.map(c => w :+ c)).seq
      } else {
        for {
          w <- scPrevio
          c <- alfabeto
        } yield w :+ c
      }

      // Filtrado con el oráculo en paralelo
      val scK = if (candidatosK.length >= umbral) {
        candidatosK.par.filter(o).seq
      } else {
        candidatosK.filter(o)
      }

      if (k == n) {
        scK.head
      } else {
        iterar(k + 1, scK)
      }
    }

    if (n == 0) Seq()
    else iterar(1, Seq(Seq()))
  }

  /**
   * Genera SC(k/2) • SC(k/2) con paralelismo de datos cuando el conjunto
   * supera el umbral. Elimina duplicados antes de consultar el oráculo.
   */
  private def generarPares(sc: Seq[Seq[Char]], umbral: Int): Seq[Seq[Char]] = {
    if (sc.size > umbral)
      sc.par.flatMap(s1 => sc.map(s2 => s1 ++ s2)).seq.distinct
    else
      (for {
        s1 <- sc
        s2 <- sc
      } yield s1 ++ s2).distinct
  }

  /**
   * Filtra con el oráculo. Si hay más candidatas que el umbral, reparte el
   * trabajo en dos o cuatro bloques y usa common.parallel; en otro caso
   * filtra secuencialmente.
   */
  private def filtrarConOraculo(candidatas: Seq[Seq[Char]],
                                umbral: Int,
                                o: Oraculo): Seq[Seq[Char]] = {
    if (candidatas.size <= umbral)
      candidatas.filter(o)
    else if (candidatas.size <= 4 * umbral) {
      val (izq, der) = candidatas.splitAt(candidatas.size / 2)
      val (vIzq, vDer) = parallel(izq.filter(o), der.filter(o))
      vIzq ++ vDer
    } else {
      val cuarto = candidatas.size / 4
      val (p1, r1) = candidatas.splitAt(cuarto)
      val (p2, r2) = r1.splitAt(cuarto)
      val (p3, p4) = r2.splitAt(cuarto)
      val (v1, v2, v3, v4) =
        parallel(p1.filter(o), p2.filter(o), p3.filter(o), p4.filter(o))
      v1 ++ v2 ++ v3 ++ v4
    }
  }

  /**
   * Filtrar paralelo del Turbo Mejorado. Mismo predicado que la versión
   * secuencial; reparte los s1 entre los hilos cuando sc supera el umbral.
   * Optimización: índice de prefijos para la primera ventana interna.
   */
  private def filtrarPar(sc: Seq[Seq[Char]], k: Int, umbral: Int): Seq[Seq[Char]] = sc match {
    case Nil => Nil

    case _ =>
      val scSet: Set[Seq[Char]] = sc.toSet

      val ultimosPorPrefijo: Map[String, Set[Char]] =
        sc.groupBy(w => w.take(k - 1).mkString)
          .map { case (prefijo, palabras) => prefijo -> palabras.map(_.last).toSet }

      def primeraVentanaValida(prefijo: String, siguiente: Char): Boolean =
        ultimosPorPrefijo.get(prefijo).exists(_.contains(siguiente))

      def ventanasRestantesValidas(s: Seq[Char]): Boolean =
        (2 until k).forall(i => scSet(s.slice(i, i + k)))

      if (sc.size > umbral)
        sc.par.flatMap { s1 =>
          val prefijo = s1.drop(1).mkString
          sc.iterator
            .filter(s2 => primeraVentanaValida(prefijo, s2.head))
            .map(s2 => s1 ++ s2)
            .filter(ventanasRestantesValidas)
        }.seq.distinct
      else
        (for {
          s1 <- sc
          prefijo = s1.drop(1).mkString
          s2 <- sc
          if primeraVentanaValida(prefijo, s2.head)
          s = s1 ++ s2
          if ventanasRestantesValidas(s)
        } yield s).distinct
  }

  /**
   * Versión Paralela de la Solución Turbo
   * Recursión de cola; generación y filtrado con paralelismo de datos/tareas.
   */
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 1 && (n & (n - 1)) == 0, "n debe ser una potencia de 2")

    val sc1: Seq[Seq[Char]] = alfabeto.map(c => Seq(c)).filter(o)

    @tailrec
    def loop(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = (k, sc) match {
      case (_, Nil) =>
        throw new IllegalStateException("El oráculo no aceptó ninguna subcadena")

      case (k, _) if k == n =>
        sc.head

      case (k, _) =>
        val candidatas = generarPares(sc, umbral)
        val validas = filtrarConOraculo(candidatas, umbral, o)
        loop(2 * k, validas)
    }

    loop(1, sc1)
  }

  /**
   * Versión Paralela de la Solución Turbo Mejorada
   * Usa filtrarPar (índice de prefijos) y recursión de cola.
   */
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 1 && (n & (n - 1)) == 0, "n debe ser una potencia de 2")

    val sc1: Seq[Seq[Char]] = alfabeto.map(c => Seq(c)).filter(o)

    @tailrec
    def loop(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = (k, sc) match {
      case (_, Nil) =>
        throw new IllegalStateException("El oráculo no aceptó ninguna subcadena")

      case (k, _) if k == n =>
        sc.head

      case (k, _) =>
        val candidatas = filtrarPar(sc, k, umbral)
        val validas = filtrarConOraculo(candidatas, umbral, o)
        loop(2 * k, validas)
    }

    loop(1, sc1)
  }

  /**
   * Versión Paralela de la Solución Turbo Acelerada
   * Paraleliza el filtrado con Trie y la consulta al oráculo.
   */
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def filtrarConTriePar(sc: Seq[Seq[Char]], trieSC: Trie, k: Int): Seq[Seq[Char]] = {
      // Paralelizamos la generación y validación de candidatos
      if (sc.length * sc.length >= umbral) {
        sc.par.flatMap { s1 =>
          sc.filter { s2 =>
            val s = s1 ++ s2
            (0 to (s.length - k)).forall(i => pertenece(s.slice(i, i + k), trieSC))
          }.map(s2 => s1 ++ s2)
        }.seq
      } else {
        for {
          s1 <- sc
          s2 <- sc
          s = s1 ++ s2
          if (0 to (s.length - k)).forall(i => pertenece(s.slice(i, i + k), trieSC))
        } yield s
      }
    }

    def iterar(k: Int, scMitad: Seq[Seq[Char]], trieSC: Trie): Seq[Char] = {
      val nuevaLongitud = k * 2

      val candidatosFiltrados = filtrarConTriePar(scMitad, trieSC, k)

      // Consulta al oráculo en paralelo
      val scNueva = if (candidatosFiltrados.length >= umbral) {
        candidatosFiltrados.par.filter(o).seq
      } else {
        candidatosFiltrados.filter(o)
      }

      if (nuevaLongitud >= n) {
        scNueva.find(_.length == n).getOrElse(scNueva.head)
      } else {
        // Actualizar el Trie con las nuevas cadenas válidas
        val nuevoTrie = arbolDeSufijos(scNueva)
        iterar(nuevaLongitud, scNueva, nuevoTrie)
      }
    }

    val sc1 = alfabeto.map(Seq(_)).filter(o)
    val trie1 = arbolDeSufijos(sc1)

    if (n == 1) sc1.head
    else iterar(1, sc1, trie1)
  }
}