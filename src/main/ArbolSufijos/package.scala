import scala.annotation.tailrec

/**
 * Paquete ArbolSufijos
 * --------------------
 * Responsable: Jorge Luis Navia López (Persona 1)
 *
 * Implementa un trie inmutable y las operaciones necesarias para construir
 * árboles de sufijos. La solución Turbo Acelerada (y su versión paralela) lo usa
 * para guardar el conjunto SC de cadenas candidatas y responder "¿w ∈ SC?" en
 * tiempo proporcional a |w| (y no al tamaño de SC, como ocurre con Seq.contains).
 *
 * Convenciones:
 *   - La raíz del trie representa la cadena vacía y usa el carácter ' '.
 *   - Un nodo está "marcado" cuando la cadena que forma el camino desde la raíz
 *     hasta él pertenece al conjunto representado.
 *   - Invariante: los hijos de un nodo tienen raíces (caracteres) distintas.
 */
package object ArbolSufijos {

  // Definiendo otra estructura para manipular Seq[Seq[Char]]
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  // ---------------------------------------------------------------------------
  // Funciones provistas por el enunciado
  // ---------------------------------------------------------------------------

  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _)    => c
    }
  }

  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _)     => Seq[Char](c)
    }
  }

  // ---------------------------------------------------------------------------
  // Funciones auxiliares
  // ---------------------------------------------------------------------------

  /** Indica si el nodo t está marcado (fin de una cadena del conjunto). */
  def esMarcada(t: Trie): Boolean = {
    t match {
      case Nodo(_, m, _) => m
      case Hoja(_, m)    => m
    }
  }

  /** Devuelve los subárboles hijos de t (una hoja no tiene hijos). */
  def hijosDe(t: Trie): List[Trie] = {
    t match {
      case Nodo(_, _, h) => h
      case Hoja(_, _)    => Nil
    }
  }

  /** Busca, entre los hijos de t, el subárbol cuya raíz es el carácter c. */
  def buscarHijo(c: Char, t: Trie): Option[Trie] =
    hijosDe(t).find(h => raiz(h) == c)

  /**
   * Construye la rama lineal que representa la cadena x::xs.
   * La raíz de la rama es x y solo el último nodo queda marcado.
   * Ej: crearRama('c', List('a','t')) = Nodo('c',false,List(Nodo('a',false,List(Hoja('t',true)))))
   */
  def crearRama(x: Char, xs: List[Char]): Trie = {
    xs match {
      case Nil     => Hoja(x, true)
      case y :: ys => Nodo(x, false, List(crearRama(y, ys)))
    }
  }

  /** Devuelve los sufijos NO vacíos de s, del más largo al más corto. */
  def sufijos(s: Seq[Char]): Seq[Seq[Char]] =
    for (i <- 0 until s.length) yield s.drop(i)

  // ---------------------------------------------------------------------------
  // Funciones solicitadas
  // ---------------------------------------------------------------------------

  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    // Devuelve true si la secuencia s es reconocida por el trie t, y false si no.
    // Se recorre el trie siguiendo los caracteres de s: s pertenece si el camino
    // existe completo y el nodo al que se llega está marcado.
    @tailrec
    def recorrer(cs: List[Char], actual: Trie): Boolean = {
      cs match {
        case Nil => esMarcada(actual)
        case c :: resto =>
          buscarHijo(c, actual) match {
            case Some(hijo) => recorrer(resto, hijo)
            case None       => false
          }
      }
    }
    recorrer(s.toList, t)
  }

  def adicionar(s: Seq[Char], t: Trie): Trie = {
    // Adiciona una secuencia de uno o mas caracteres a un trie.
    // Devuelve un NUEVO trie (t no se modifica): solo se reconstruye el camino
    // afectado; el resto de subárboles se comparte con t.
    def insertar(cs: List[Char], actual: Trie): Trie = {
      cs match {
        // Caso base: se consumió toda la secuencia -> se marca el nodo actual
        case Nil =>
          actual match {
            case Nodo(c, _, h) => Nodo(c, true, h)
            case Hoja(c, _)    => Hoja(c, true)
          }
        // Caso recursivo: quedan caracteres x::xs por insertar debajo de actual
        case x :: xs =>
          actual match {
            // Una hoja que debe crecer se convierte en nodo con una sola rama nueva
            case Hoja(c, m) => Nodo(c, m, List(crearRama(x, xs)))
            // Nodo interno: se baja por el hijo cuya raíz es x, o se crea una rama nueva
            case Nodo(c, m, h) =>
              if (h.exists(hijo => raiz(hijo) == x))
                Nodo(c, m, h.map(hijo => if (raiz(hijo) == x) insertar(xs, hijo) else hijo))
              else
                Nodo(c, m, h :+ crearRama(x, xs))
          }
      }
    }
    insertar(s.toList, t)
  }

  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    // Dada una secuencia no vacia de secuencias devuelve el arbol de sufijos
    // asociado a esas secuencias: el trie que contiene todos los sufijos
    // no vacíos de cada s en ss.
    val todosLosSufijos = for {
      s   <- ss
      suf <- sufijos(s)
    } yield suf
    todosLosSufijos.foldLeft[Trie](Nodo(' ', false, List()))((arbol, suf) => adicionar(suf, arbol))
  }

}