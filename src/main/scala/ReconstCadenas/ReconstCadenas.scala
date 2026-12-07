/****
 Universidad del Valle
 Ingeniería de Sistemas
 Programación Funcional

 Autores : JUAN DAVID SOLARTE CHAMORRO

 ******/
import Oraculo.*
import ArbolSufijos.*

import scala.annotation.tailrec

package object ReconstCadenas {

  // 3.1 Solucion ingenua
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {

    def candidatos(k: Int): LazyList[Seq[Char]] =
      if (k == 0) LazyList(Seq())
      else for {
        c     <- LazyList.from(alfabeto)
        resto <- candidatos(k - 1)
      } yield c +: resto

    @tailrec
    def buscar(ws: LazyList[Seq[Char]]): Option[Seq[Char]] =
      if (ws.isEmpty) None
      else if (o(ws.head)) Some(ws.head)
      else buscar(ws.tail)

    buscar(candidatos(n)) match {
      case Some(w) => w
      case None    => Seq()
    }
  }

  // Solucion mejorada
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {

    @tailrec
    def ronda(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = {
      val candidatos = for {
        s <- sc
        c <- alfabeto
      } yield s :+ c

      if (k == n)
        candidatos.find(o) match {
          case Some(w) => w
          case None    => Seq()
        }
      else {
        val sobreviven = candidatos.filter(o)
        if (sobreviven.isEmpty) Seq()
        else ronda(k + 1, sobreviven)
      }
    }

    if (n <= 0) Seq()
    else ronda(1, Vector(Seq()))
  }

  // Solucion turbo (n potencia de 2)
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] =
      if (kActual > n) sc.find(_.length == n).getOrElse(Seq.empty)
      else {
        val candidatas = for {
          s1 <- sc
          s2 <- sc
        } yield s1 ++ s2
        avanzar(candidatas.filter(o), kActual * 2)
      }

    if (n <= 0) Seq.empty
    else {
      val iniciales = alfabeto.map(c => Seq(c)).filter(o)
      if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
      else avanzar(iniciales, 2)
    }
  }

  // Solucion turbo mejorada (n potencia de 2)
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {

    def subcadenasDeLongitudK(s: Seq[Char], k: Int): Seq[Seq[Char]] =
      if (k <= 0 || s.length < k) Seq.empty
      else (0 to s.length - k).map(i => s.slice(i, i + k))

    def pasaFiltro(candidata: Seq[Char], scPrevio: Seq[Seq[Char]], kSub: Int): Boolean =
      subcadenasDeLongitudK(candidata, kSub).forall(sub => scPrevio.contains(sub))

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] =
      if (kActual > n) sc.find(_.length == n).getOrElse(Seq.empty)
      else {
        val kMitad = kActual / 2
        val candidatas = for {
          s1 <- sc
          s2 <- sc
          cand = s1 ++ s2
          if pasaFiltro(cand, sc, kMitad)
        } yield cand
        avanzar(candidatas.filter(o), kActual * 2)
      }

    if (n <= 0) Seq.empty
    else {
      val iniciales = alfabeto.map(c => Seq(c)).filter(o)
      if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
      else avanzar(iniciales, 2)
    }
  }

  // ---------------------------------------------------------------------------
  // Persona D: Turbo Acelerada (SC guardado en un arbol de sufijos)
  // ---------------------------------------------------------------------------
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {

    def subcadenas(s: Seq[Char], k: Int): Seq[Seq[Char]] =
      for (i <- 0 to s.length - k) yield s.slice(i, i + k)

    // De SC . SC deja las s1·s2 cuyas subcadenas de longitud k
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
}