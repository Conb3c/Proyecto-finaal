import Oraculo.*
import ArbolSufijos.*
import ReconstCadenas.*
import common.*

import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters.*

package object ReconstCadenasPar {

  // Ingenuo paralelo: el espacio se parte por la primera letra (paralelismo de tareas)
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def candidatos(k: Int): LazyList[Seq[Char]] =
      if (k == 0) LazyList(Seq())
      else for {
        c     <- LazyList.from(alfabeto)
        resto <- candidatos(k - 1)
      } yield c +: resto

    def buscarDesde(c: Char): Option[Seq[Char]] =
      candidatos(n - 1).map(resto => c +: resto).find(o)

    val tamEspacio = math.pow(alfabeto.length, n)
    if (n <= 0) Seq()
    else if (tamEspacio <= umbral) reconstruirCadenaIngenuo(n, o)
    else {
      val tareas = for (c <- alfabeto) yield task { buscarDesde(c) }
      tareas.map(t => t.join()).collectFirst {
        case Some(w) => w
      } match {
        case Some(w) => w
        case None    => Seq()
      }
    }
  }

  // Mejorado paralelo: preguntas al oraculo de cada ronda con .par (paralelismo de datos)
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def filtrar(cands: Vector[Seq[Char]]): Vector[Seq[Char]] =
      if (cands.length <= umbral) cands.filter(o)
      else cands.par.filter(o).toVector

    def buscar(cands: Vector[Seq[Char]]): Option[Seq[Char]] =
      if (cands.length <= umbral) cands.find(o)
      else cands.par.find(o)

    @tailrec
    def ronda(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = {
      val candidatos = for {
        s <- sc
        c <- alfabeto
      } yield s :+ c

      if (k == n)
        buscar(candidatos) match {
          case Some(w) => w
          case None    => Seq()
        }
      else {
        val sobreviven = filtrar(candidatos)
        if (sobreviven.isEmpty) Seq()
        else ronda(k + 1, sobreviven)
      }
    }

    if (n <= 0) Seq()
    else ronda(1, Vector(Seq()))
  }

  // Turbo paralelo
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def evaluarCandidatas(candidatas: Seq[Seq[Char]]): Seq[Seq[Char]] =
      if (candidatas.size >= umbral) candidatas.par.filter(o).seq
      else candidatas.filter(o)

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] =
      if (kActual > n) sc.find(_.length == n).getOrElse(Seq.empty)
      else {
        val candidatas = for {
          s1 <- sc
          s2 <- sc
        } yield s1 ++ s2
        avanzar(evaluarCandidatas(candidatas), kActual * 2)
      }

    if (n <= 0) Seq.empty
    else {
      val iniciales = alfabeto.map(c => Seq(c)).filter(o)
      if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
      else avanzar(iniciales, 2)
    }
  }

  // Turbo mejorada paralela
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def subcadenasDeLongitudK(s: Seq[Char], k: Int): Seq[Seq[Char]] =
      if (k <= 0 || s.length < k) Seq.empty
      else (0 to s.length - k).map(i => s.slice(i, i + k))

    def pasaFiltro(candidata: Seq[Char], scPrevio: Seq[Seq[Char]], kSub: Int): Boolean =
      subcadenasDeLongitudK(candidata, kSub).forall(scPrevio.contains)

    def filtrarYEvaluar(candidatas: Seq[Seq[Char]], scPrevio: Seq[Seq[Char]], kMitad: Int): Seq[Seq[Char]] =
      if (candidatas.size >= umbral)
        candidatas.par
          .filter(cand => pasaFiltro(cand, scPrevio, kMitad))
          .filter(o)
          .seq
      else
        candidatas
          .filter(cand => pasaFiltro(cand, scPrevio, kMitad))
          .filter(o)

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] =
      if (kActual > n) sc.find(_.length == n).getOrElse(Seq.empty)
      else {
        val kMitad = kActual / 2
        val candidatas = for {
          s1 <- sc
          s2 <- sc
        } yield s1 ++ s2
        avanzar(filtrarYEvaluar(candidatas, sc, kMitad), kActual * 2)
      }

    if (n <= 0) Seq.empty
    else {
      val iniciales = alfabeto.map(c => Seq(c)).filter(o)
      if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
      else avanzar(iniciales, 2)
    }
  }

  // ---------------------------------------------------------------------------
  // Persona D: Turbo Acelerada paralela (trie inmutable compartido entre hilos)
  // ---------------------------------------------------------------------------
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def subcadenas(s: Seq[Char], k: Int): Seq[Seq[Char]] =
      for (i <- 0 to s.length - k) yield s.slice(i, i + k)

    def extensiones(s1: Seq[Char], sc: Seq[Seq[Char]], trie: Trie, k: Int): Seq[Seq[Char]] =
      for {
        s2 <- sc
        s = s1 ++ s2
        if subcadenas(s, k).forall(w => pertenece(w, trie))
      } yield s

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], k: Int): Seq[Char] =
      if (sc.isEmpty) Seq()
      else {
        val trie   = arbolDeSufijos(sc)
        val kMitad = sc.head.length
        val grande = sc.size > umbral

        val candidatas: Seq[Seq[Char]] =
          if (grande) sc.par.flatMap(s1 => extensiones(s1, sc, trie, kMitad)).seq
          else sc.flatMap(s1 => extensiones(s1, sc, trie, kMitad))

        if (k == n) {
          val hallada =
            if (grande) candidatas.par.find(o) else candidatas.find(o)
          hallada.getOrElse(Seq())
        } else {
          val validas =
            if (grande) candidatas.par.filter(o).seq else candidatas.filter(o)
          avanzar(validas, 2 * k)
        }
      }

    if (n <= 0) Seq()
    else {
      val iniciales = alfabeto.map(c => Seq(c)).filter(o)
      if (n == 1) iniciales.headOption.getOrElse(Seq())
      else avanzar(iniciales, 2)
    }
  }
}