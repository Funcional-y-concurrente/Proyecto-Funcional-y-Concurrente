import ArbolSufijos._
import Oraculo._
import scala.annotation.tailrec

package object ReconstCadenas {
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    def generarCadenas(base: List[Char], k: Int): Iterator[List[Char]] =
      if (k == 0) Iterator(base)
      else generarCadenas(base, k - 1).flatMap(p => alfabeto.iterator.map(c => c :: p))

    generarCadenas(Nil, n).find(w => o(w)).get
  }

  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def reconstruir(k: Int, sc: Vector[Vector[Char]]): Seq[Char] = {
      val candidatas = for {s <- sc; c <- alfabeto} yield s :+ c
      val validas = candidatas.filter(w => o(w))
      if (k == n) validas.head
      else reconstruir(k + 1, validas)
    }

    if (n == 0) Seq.empty[Char] else reconstruir(1, Vector(Vector.empty[Char]))
  }

  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    ???
  }

  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    ???
  }

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 0 && (n == 0 || (n & (n - 1)) == 0),
      "La longitud debe ser cero o una potencia de dos")

    // SC contiene las subcadenas distintas de longitud k aceptadas por el oraculo.
    @tailrec
    def reconstruir(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = {
      require(sc.nonEmpty, "El oraculo no reconoce una cadena de la longitud indicada")
      if (k == n) sc.head
      else {
        val trie = arbolDeSufijos(sc)
        val siguientes = sc.iterator.flatMap { izquierda =>
          sc.iterator.map(derecha => izquierda ++ derecha).filter { candidata =>
            // Los extremos de longitud k ya pertenecen a SC. Solo comprobamos
            // las ventanas que cruzan la union antes de consultar al oraculo.
            (1 until k).forall(i => pertenece(candidata.slice(i, i + k), trie)) &&
              o(candidata)
          }
        }.toVector
        reconstruir(k * 2, siguientes)
      }
    }

    if (n == 0) Vector.empty[Char]
    else reconstruir(1, alfabeto.iterator.map(c => Vector(c): Seq[Char]).filter(o).toVector)
  }
}
