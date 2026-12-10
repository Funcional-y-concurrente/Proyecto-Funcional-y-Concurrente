import ArbolSufijos._
import Oraculo._
import scala.annotation.tailrec

package object ReconstCadenas {

  /**
   * 2.3.1 Solución Ingenua
   * Genera todas las cadenas de longitud N y pregunta al oráculo.
   */
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {

    // Función local para generar candidatos de longitud n
    def generar(n: Int): Seq[Seq[Char]] = {
      if (n == 0) Seq(Seq())
      else {
        val previos = generar(n - 1)
        for {
          p <- previos
          c <- alfabeto
        } yield p :+ c
      }
    }

    val candidatos = generar(n)
    // Buscamos el primero que el oráculo acepte
    candidatos.find(o).getOrElse(Seq())
  }

  /**
   * 2.3.2 Solución Mejorada
   * Construye candidatos incrementalmente de longitud 1 a N.
   */
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {

    // Recursión interna para iterar desde k=1 hasta N
    def iterar(k: Int, scPrevio: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) scPrevio.head // Caso base inalcanzable si hay solución, pero requerido por tipo

      // Generar SC_k = SC_{k-1} • Sigma
      val candidatosK = for {
        w <- scPrevio
        c <- alfabeto
      } yield w :+ c

      // Filtrar con el oráculo
      val scK = candidatosK.filter(o)

      if (k == n) {
        scK.head // Encontramos la cadena de longitud N
      } else {
        iterar(k + 1, scK)
      }
    }

    // Iniciamos con SC_0 = {lambda} representado como Seq(Seq())
    // Pero el algoritmo pide empezar en k=1.
    // Si n=0, devolvemos vacío. Si n>=1, iniciamos iteración.
    if (n == 0) Seq()
    else iterar(1, Seq(Seq()))
  }

  /**
   * 2.3.3 Solución Turbo
   * Duplicación de longitud: SC(k) = SC(k/2) • SC(k/2).
   * Recursión de cola: k se duplica en cada paso.
   */
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 1 && (n & (n - 1)) == 0, "n debe ser una potencia de 2")

    val sc1: Seq[Seq[Char]] = alfabeto.map(c => Seq(c)).filter(o)

    @tailrec
    def loop(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = (k, sc) match {
      case (_, Nil) =>
        throw new IllegalStateException("El oráculo no aceptó ninguna subcadena")

      case (k, _) if k == n =>
        sc.head

      case (k, _) =>
        val candidatas =
          (for {
            s1 <- sc
            s2 <- sc
          } yield s1 ++ s2).distinct
        val validas = candidatas.filter(o)
        loop(2 * k, validas)
    }

    loop(1, sc1)
  }

  /**
   * Filtrar del Turbo Mejorado: dado SC de cadenas de longitud k, devuelve
   * los s = s1 ++ s2 cuyas ventanas contiguas de longitud k están todas en SC.
   *
   * Optimización para 2^12: se indexa SC por prefijo de longitud k-1 y se
   * verifica la primera ventana interna (s1.tail ++ s2.head) sin construirla
   * ni hashearla. Solo si esa ventana pasa se construye el candidato completo.
   */
  private def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = sc match {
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
   * 2.3.4 Solución Turbo Mejorada
   * Usa filtrar para descartar candidatas sin consultar el oráculo.
   * Recursión de cola.
   */
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 1 && (n & (n - 1)) == 0, "n debe ser una potencia de 2")

    val sc1: Seq[Seq[Char]] = alfabeto.map(c => Seq(c)).filter(o)

    @tailrec
    def loop(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = (k, sc) match {
      case (_, Nil) =>
        throw new IllegalStateException("El oráculo no aceptó ninguna subcadena")

      case (k, _) if k == n =>
        sc.head

      case (k, _) =>
        val candidatas = filtrar(sc, k)
        val validas = candidatas.filter(o)
        loop(2 * k, validas)
    }

    loop(1, sc1)
  }

  /**
   * 2.3.5 Solución Turbo Acelerada
   * Usa Trie para el filtrado estructural.
   */
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

    // Función local Filtrar usando Trie
    def filtrarConTrie(sc: Seq[Seq[Char]], trieSC: Trie, k: Int): Seq[Seq[Char]] = {
      for {
        s1 <- sc
        s2 <- sc
        s = s1 ++ s2
        // Verificar substrings usando el Trie (pertenece)
        substringsValidos = (0 to (s.length - k)).forall(i => pertenece(s.slice(i, i + k), trieSC))
        if substringsValidos
      } yield s
    }

    // Recursión interna que lleva el Trie actualizado
    def iterar(k: Int, scMitad: Seq[Seq[Char]], trieSC: Trie): Seq[Char] = {
      val nuevaLongitud = k * 2

      // Filtrar usando Trie
      val candidatosFiltrados = filtrarConTrie(scMitad, trieSC, k)

      // Preguntar al oráculo
      val scNueva = candidatosFiltrados.filter(o)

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