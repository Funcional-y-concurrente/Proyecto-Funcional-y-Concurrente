package object ArbolSufijos {
  // Definiendo otra estructura para manipular Seq[Seq[Char]]
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _) => c
    }
  }

  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _) => Seq[Char](c)
    }
  }

  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    s match {
      case Nil =>
      // Si ya no hay caracteres, verificamos si el nodo actual marca el fin de una palabra válida
        t match {
          case Nodo (_, m, hijos) => m
          case Hoja(_, m) => m
        }
      case h :: tail =>
        t match {
          case Nodo(_, _, hijos) =>
            hijos.find(raiz(_) == h) match {
              case Some(hijo) => pertenece(tail, hijo)
              case None => false
            }
          case Hoja (_, m) =>
            // Si llegamos a una hoja pero aún quedan caracteres en 's', no pertenece
            false
          }
    }
  }


  def adicionar(s: Seq[Char], t: Trie): Trie = {
    s match {
      case Nil =>
        // Marcamos este nodo como final de palabra
        t match {
          case Nodo(c, _, hijos) => Nodo(c, true, hijos)
          case Hoja(c, _) => Hoja(c, true)
        }
      case h :: tail =>
        t match {
          case Nodo(c, m, hijos) =>
            // Buscamos si ya existe un hijo con el carácter 'h'
            val (coinciden, noCoinciden) = hijos.partition(raiz(_) == h)

            val nuevoHijo = coinciden match {
              case Nil =>
                // No existía, creamos uno nuevo.
                // Nota: Para simplificar, podemos crear un Nodo temporal o una Hoja dependiendo de si tail es Nil
                if (tail.isEmpty) Hoja(h, true)
                else adicionar(tail, Nodo(h, false, List()))
              case head :: _ =>
                // Ya existía, lo actualizamos recursivamente
                adicionar(tail, head)
            }

            Nodo(c, m, nuevoHijo :: noCoinciden)

          case Hoja(c, m) =>
            // Caso borde: si llegamos a una hoja pero aún hay caracteres,
            // debemos convertirla en Nodo para poder agregar hijos.
            // Esto puede pasar si intentamos agregar "casa" y ya existía "cas".
            val nuevoHijo =
              if (tail.isEmpty) Hoja(h, true)
              else adicionar(tail, Nodo(h, false, List()))
            Nodo(c, m, List(nuevoHijo))
        }
    }
  }

  // Función auxiliar privada para obtener todos los sufijos de una secuencia
  private def sufijos(s: Seq[Char]): Seq[Seq[Char]] = {
    if (s.isEmpty) Seq()
    else s +: sufijos(s.tail)
  }

  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    // Creamos un Trie vacío inicial (Raíz ficticia)
    // Usamos un carácter dummy para la raíz, por ejemplo '\u0000' o simplemente ignoramos su valor
    val trieVacio: Trie = Nodo('\u0000', false, List())

    // Obtenemos todos los sufijos de todas las cadenas en ss
    val todosLosSufijos = ss.flatMap(sufijos)

    // Insertamos cada sufijo en el trie usando foldLeft
    todosLosSufijos.foldLeft(trieVacio)((trieActual, sufijo) => adicionar(sufijo, trieActual))
  }

}
