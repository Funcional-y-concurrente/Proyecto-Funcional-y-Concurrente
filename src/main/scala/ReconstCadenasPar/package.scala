import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._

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
   * Versión Paralela de la Solución Turbo
   * Paraleliza el producto cartesiano y el filtrado del oráculo.
   */
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def productoCartesianoPar(s1: Seq[Seq[Char]], s2: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      if (s1.length * s2.length >= umbral) {
        s1.par.flatMap(a => s2.map(b => a ++ b)).seq
      } else {
        for {
          a <- s1
          b <- s2
        } yield a ++ b
      }
    }

    def iterar(k: Int, scMitad: Seq[Seq[Char]]): Seq[Char] = {
      val nuevaLongitud = k * 2

      val candidatos = productoCartesianoPar(scMitad, scMitad)

      // Filtrado paralelo del oráculo
      val scNueva = if (candidatos.length >= umbral) {
        candidatos.par.filter(o).seq
      } else {
        candidatos.filter(o)
      }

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
   * Versión Paralela de la Solución Turbo Mejorada
   * Paraleliza el filtrado estructural y la consulta al oráculo.
   */
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def esValidoEstructuralmente(s: Seq[Char], sc: Seq[Seq[Char]], k: Int): Boolean = {
      if (s.length < k) false
      else {
        val substrings = (0 to (s.length - k)).map(i => s.slice(i, i + k))
        substrings.forall(sub => sc.contains(sub))
      }
    }

    def filtrarPar(sc: Seq[Seq[Char]], k: Int): Seq[Seq[Char]] = {
      // El filtrado estructural es costoso, lo paralelizamos si hay muchos candidatos
      if (sc.length * sc.length >= umbral) {
        sc.par.flatMap { s1 =>
          sc.filter { s2 =>
            val s = s1 ++ s2
            esValidoEstructuralmente(s, sc, k)
          }.map(s2 => s1 ++ s2)
        }.seq
      } else {
        for {
          s1 <- sc
          s2 <- sc
          s = s1 ++ s2
          if esValidoEstructuralmente(s, sc, k)
        } yield s
      }
    }

    def iterar(k: Int, scMitad: Seq[Seq[Char]]): Seq[Char] = {
      val nuevaLongitud = k * 2

      val candidatosFiltrados = filtrarPar(scMitad, k)

      // Consulta al oráculo en paralelo
      val scNueva = if (candidatosFiltrados.length >= umbral) {
        candidatosFiltrados.par.filter(o).seq
      } else {
        candidatosFiltrados.filter(o)
      }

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