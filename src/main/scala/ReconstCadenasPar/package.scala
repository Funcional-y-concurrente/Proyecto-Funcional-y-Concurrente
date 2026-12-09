import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._
import scala.annotation.tailrec

package object ReconstCadenasPar {
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def generarCadenas(base: List[Char], k: Int): Iterator[List[Char]] =
      if (k == 0) Iterator(base)
      else generarCadenas(base, k - 1).flatMap(p => alfabeto.iterator.map(c => c :: p))

    val d = math.min(n, math.max(umbral, 0))
    val prefijos: Vector[List[Char]] = generarCadenas(Nil, d).toVector

    def buscar(p: List[Char]): Option[List[Char]] =
      generarCadenas(p, n - d).find(w => o(w))

    val ganador = prefijos.par.find(p => buscar(p).isDefined).get
    buscar(ganador).get
  }

  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def filtrar(cs: Vector[Vector[Char]]): Vector[Vector[Char]] =
      if (cs.length <= umbral) cs.filter(w => o(w))
      else {
        val (izq, der) = cs.splitAt(cs.length / 2)
        val (fi, fd) = parallel(filtrar(izq), filtrar(der))
        fi ++ fd
      }

    @tailrec
    def reconstruir(k: Int, sc: Vector[Vector[Char]]): Seq[Char] = {
      val candidatas = for {s <- sc; c <- alfabeto} yield s :+ c
      val validas = filtrar(candidatas)
      if (k == n) validas.head
      else reconstruir(k + 1, validas)
    }

    if (n == 0) Seq.empty[Char] else reconstruir(1, Vector(Vector.empty[Char]))
  }

  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    ???
  }

  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    ???
  }

  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    require(umbral > 0, "El umbral debe ser positivo")
    require(n >= 0 && (n == 0 || (n & (n - 1)) == 0),
      "La longitud debe ser cero o una potencia de dos")

    // Cada tarea procesa una parte de SC como mitad izquierda y la combina
    // con todo SC. El trie es inmutable y se construye una sola vez por etapa.
    def combinar(izquierdas: Vector[Seq[Char]], sc: Vector[Seq[Char]],
                 k: Int, trie: Trie): Vector[Seq[Char]] = {
      if (izquierdas.length <= umbral) {
        izquierdas.iterator.flatMap { izquierda =>
          sc.iterator.map(derecha => izquierda ++ derecha).filter { candidata =>
            (1 until k).forall(i => pertenece(candidata.slice(i, i + k), trie)) &&
              o(candidata)
          }
        }.toVector
      } else {
        val (izq, der) = izquierdas.splitAt(izquierdas.length / 2)
        val (validasIzq, validasDer) = parallel(
          combinar(izq, sc, k, trie),
          combinar(der, sc, k, trie)
        )
        validasIzq ++ validasDer
      }
    }

    @tailrec
    def reconstruir(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = {
      require(sc.nonEmpty, "El oraculo no reconoce una cadena de la longitud indicada")
      if (k == n) sc.head
      else {
        val trie = arbolDeSufijos(sc)
        reconstruir(k * 2, combinar(sc, sc, k, trie))
      }
    }

    if (n == 0) Vector.empty[Char]
    else reconstruir(1, alfabeto.iterator.map(c => Vector(c): Seq[Char]).filter(o).toVector)
  }
}
