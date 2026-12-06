/****
 Universidad del Valle
 Ingeniería de Sistemas
 Programación Funcional

 Autores : JUAN DAVID SOLARTE CHAMORRO

 ******/
import Oraculo.*

import scala.annotation.tailrec

package object ReconstCadenas {


  // 3.1 Solucion ingenua
  // Recorre todas las cadenas de longitud n sobre el alfabeto, en orden
  // y devuelve la primera que el oraculo acepta.
  // Como el candidato mide lo mismo que la cadena secreta, "ser subcadena"
  // equivale a "ser igual", asi que la primera aceptada es la respuesta.
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {

    // Todas las cadenas de longitud k, como LazyList (lista perezosa e inmutable):
    // son 4^k, y cada cadena solo se construye cuando alguien la pide.
    def candidatos(k: Int): LazyList[Seq[Char]] =
      if (k == 0) LazyList(Seq())
      else for {
        c     <- LazyList.from(alfabeto) // la pereza evita calcular anticipadamente todas las cadenas, pero no garantiza que nunca se terminen calculando todas.
        resto <- candidatos(k - 1)       // Si la respuesta está al final, o no existe, terminará recorriendo toda la colección.

      } yield c +: resto

    // Recorre la lista perezosa hasta la primera cadena que el oraculo acepta.
    // Es recursion de cola: la parte ya revisada queda sin referencias y la
    // memoria la puede liberar, asi que no se acumulan las 4^n cadenas. ws: coleccion por revisar, option repesenta dos posibilidades, some or none.

    @tailrec
    def buscar(ws: LazyList[Seq[Char]]): Option[Seq[Char]] =
      if (ws.isEmpty) None // cuando ya no hayan
      else if (o(ws.head)) Some(ws.head) //aqui compara con el oraculo , si es true .-> some (devuelve el candidadot)
      else buscar(ws.tail) // si es false, continuamos con el resto con tal que da el resto de coleecion ej si aa ac ca cc , devulve ac ca cc

    buscar(candidatos(n)) match { // aqui hace el mactch con el resultado y devuelve la cadena w. o vaci
      case Some(w) => w
      case None    => Seq()
    }
  }


  // Solucion mejorada
  // Propiedad: si s = s1 ++ s2 es subcadena de S, s1 y s2 tambien lo son. ejemplo si tenemos casa c, ca,cas son subcadenas
  // Por eso basta extender de a una letra SOLO los candidatos que el oraculo
  // confirmo en la ronda anterior. no genera todas las cadenas posibles de longitud n desde el principio, sino que genera únicamente las extensiones
  // de los candidatos supervivientes.
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {

    // sc = SC_{k-1}: candidatos de longitud k-1 que son subcadenas de S.
    @tailrec
    def ronda(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = { // k inicia en 1
      // SC_k <- SC_{k-1} Sigma aqui sc son los candidatos que sobreviven.
      val candidatos = for {
        s <- sc// siempre iniciamos con seq()
        c <- alfabeto
      } yield s :+ c //:+ Agrega al final de lo que viene en s, e incia en vacio seq(0)

      if (k == n)
        // Ultima ronda: se pregunta hasta encontrar la de longitud n longitud de la cadenas esperada
        candidatos.find(o) match { // este el filtro que usa el oraculo para encontrar la cadena
          case Some(w) => w
          case None    => Seq()
        }
      else { // la condicion incia aca con k=1
        // Se quitan los que el oraculo rechaza.
        val sobreviven = candidatos.filter(o) //Conserva únicamente los elementos que cumplen la condición, Si el oráculo acepta únicamente "ca" y "cc" devuelve  Vector("ca", "cc")
        if (sobreviven.isEmpty) Seq()
        else ronda(k + 1, sobreviven) // Si no sobrevive ningún candidato, devolvemos una secuencia vacía.
        // Si sobreviven candidatos, pasamos a la siguiente ronda.
      }
    }

    if (n <= 0) Seq()
    else ronda(1, Vector(Seq()))   // SC_0 = { lambda }
  }

  // ---------------------------------------------------------------------------
  // Pendientes
  // ---------------------------------------------------------------------------
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = ???
  @tailrec
  def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] = {
    if (kActual > n) {
      sc.find(_.length == n).getOrElse(Seq.empty)
    } else {
      val candidatas = for {
        s1 <- sc
        s2 <- sc
      } yield s1 ++ s2

      val validas = candidatas.filter(o)
      avanzar(validas, kActual * 2)
    }
  }

  val iniciales = alfabeto.map(c => Seq(c)).filter(o)
  if (n <= 0) Seq.empty
  else if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
  else avanzar(iniciales, 2)
}
def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = ???
def subcadenasDeLongitudK(s: Seq[Char], k: Int): Seq[Seq[Char]] =
  if (k <= 0 || s.length < k) Seq.empty
  else (0 to s.length - k).map(i => s.slice(i, i + k))

def pasaFiltro(candidata: Seq[Char], scPrevio: Seq[Seq[Char]], kSub: Int): Boolean = {
  val subcadenas = subcadenasDeLongitudK(candidata, kSub)
  subcadenas.forall(sub => scPrevio.contains(sub))
}

@tailrec
def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] = {
  if (kActual > n) {
    sc.find(_.length == n).getOrElse(Seq.empty)
  } else {
    val kMitad = kActual / 2
    val candidatas = for {
      s1 <- sc
      s2 <- sc
      cand = s1 ++ s2
      if pasaFiltro(cand, sc, kMitad)
    } yield cand

    val validas = candidatas.filter(o)
    avanzar(validas, kActual * 2)
  }
}

val iniciales = alfabeto.map(c => Seq(c)).filter(o)
if (n <= 0) Seq.empty
else if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
else avanzar(iniciales, 2)
}
}

def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

  // Subcadenas de longitud k de s
  def subcadenas(s: Seq[Char], k: Int): Seq[Seq[Char]] =
    for (i <- 0 to s.length - k) yield s.slice(i, i + k)

  // Filtrar: de SC • SC deja las s1·s2 cuyas subcadenas de longitud k
  // (k = longitud de las cadenas de SC) pertenecen todas al trie de SC.
  def filtrar(sc: Seq[Seq[Char]], trie: Trie): Seq[Seq[Char]] = {
    val k = sc.head.length
    for {
      s1 <- sc
      s2 <- sc
      s = s1 ++ s2
      if subcadenas(s, k).forall(w => pertenece(w, trie))
    } yield s
  }

  // sc: SC de cadenas de longitud k/2. Se generan las de longitud k.
  @tailrec
  def avanzar(sc: Seq[Seq[Char]], k: Int): Seq[Char] =
    if (sc.isEmpty) Seq()
    else {
      val trie = arbolDeSufijos(sc)
      val candidatas = filtrar(sc, trie)
      if (k == n) candidatas.find(o).getOrElse(Seq())
      else avanzar(candidatas.filter(o), 2 * k)
    }

  if (n <= 0) Seq()
  else {
    val iniciales = alfabeto.map(c => Seq(c)).filter(o)
    if (n == 1) iniciales.headOption.getOrElse(Seq())
    else avanzar(iniciales, 2)
  }
}