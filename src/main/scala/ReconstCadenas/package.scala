import ArbolSufijos._
import Oraculo._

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
   * Duplicación de longitud. SC_k = SC_{k/2} • SC_{k/2}
   */
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {

    // Función local para producto cartesiano
    def producto(s1: Seq[Seq[Char]], s2: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      for {
        a <- s1
        b <- s2
      } yield a ++ b
    }

    // Recursión interna para duplicar longitud
    def iterar(k: Int, scMitad: Seq[Seq[Char]]): Seq[Char] = {
      val nuevaLongitud = k * 2

      // SC_k = SC_{k/2} • SC_{k/2}
      val candidatos = producto(scMitad, scMitad)

      // Filtrar con oráculo
      val scNueva = candidatos.filter(o)

      if (nuevaLongitud >= n) {
        // Buscar la de longitud exacta N dentro de las generadas
        scNueva.find(_.length == n).getOrElse(scNueva.head)
      } else {
        iterar(nuevaLongitud, scNueva)
      }
    }

    // Caso base: SC_1
    val sc1 = alfabeto.map(Seq(_)).filter(o)

    if (n == 1) sc1.head
    else iterar(1, sc1)
  }

  /**
   * 2.3.4 Solución Turbo Mejorada
   * Usa filtrado estructural antes del oráculo.
   */
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {

    // Función local para verificar si todos los substrings de longitud k de s están en sc
    def esValidoEstructuralmente(s: Seq[Char], sc: Seq[Seq[Char]], k: Int): Boolean = {
      if (s.length < k) false
      else {
        val substrings = (0 to (s.length - k)).map(i => s.slice(i, i + k))
        substrings.forall(sub => sc.contains(sub))
      }
    }

    // Función local Filtrar
    def filtrar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = {
      for {
        s1 <- sc
        s2 <- sc
        s = s1 ++ s2
        if esValidoEstructuralmente(s, sc, k)
      } yield s
    }

    // Recursión interna
    def iterar(k: Int, scMitad: Seq[Seq[Char]]): Seq[Char] = {
      val nuevaLongitud = k * 2

      // Aplicar filtro estructural
      val candidatosFiltrados = filtrar(scMitad, k)

      // Luego preguntar al oráculo
      val scNueva = candidatosFiltrados.filter(o)

      if (nuevaLongitud >= n) {
        scNueva.find(_.length == n).getOrElse(scNueva.head)
      } else {
        iterar(nuevaLongitud, scNueva)
      }
    }

    val sc1 = alfabeto.map(Seq(_)).filter(o)

    if (n == 1) sc1.head
    else iterar(1, sc1)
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