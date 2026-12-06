import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._
import ReconstCadenas._
import scala.annotation.tailrec

package object ReconstCadenasPar {
  // Ingenuo paralelo
  // El espacio de busqueda se parte por la primera letra:
  // una tarea busca entre las que empiezan por 'a', otra por 'c', etc.
  // exactamente una tarea encuentra la cadena.
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    //umbral :cuando conviene usar la version secuencial. Porque queremos decidir a partir de qué tamaño del problema conviene utilizar paralelismo.
    // recibe la longitud de la secuencia que hay que reconstruir (n) y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa paralelismo de tareas,

    // Todas las cadenas de longitud k, generadas de a una (igual que en la secuencial).
    def candidatos(k: Int): LazyList[Seq[Char]] =
      if (k == 0) LazyList(Seq())
      else for {
        c     <- LazyList.from(alfabeto) //c: recorre los caracteres del alfabeto
        resto <- candidatos(k - 1) // Aqui la recursion  resto: recorre las cadenas que devuelve la llamada recursiva.
      } yield c +: resto // aqui se une la primera letra con el resto, (el tzmaño va a depender de k) ej: si k= 4, a+ aaa o a+aac ... despues el lazy list toma la siguiente

    // Busca entre las cadenas de longitud n que empiezan por la letra c.
    // si el alfabeto es a, c, g, t: Tarea 1:Busca candidatos que empiezan por a.
    //Tarea 2:Busca candidatos que empiezan por c.
    //Tarea 3:Busca candidatos que empiezan por g.
    //Tarea 4:Busca candidatos que empiezan por t.
    def buscarDesde(c: Char): Option[Seq[Char]] =
      candidatos(n - 1).map(resto => c +: resto).find(o) // agrega el caracter inicial c a cada resto si es 'a' -> a+aa a+ac a+aag y asi, este es al inicio

    val tamEspacio = math.pow(alfabeto.length, n)// calcular el tamaño del espacio de búsqueda
    // Si el espacio de búsqueda es menor o igual al umbral, utilizamos la versión secuencial.
    if (n <= 0) Seq()
    else if (tamEspacio <= umbral) reconstruirCadenaIngenuo(n, o)
    else {
      // Igual que el fold sobre un divisor visto en clase:
      // for (division <- split) yield task { ... }  y luego map(_.join())
      val tareas = for (c <- alfabeto) yield task { buscarDesde(c) } // PARA CADA CARACTER SE CREA UNA TAREA
      tareas.map(t => t.join()).collectFirst { //
        case Some(w) => w } match {
        case Some(w) => w
        case None    => Seq()
      }
    }
  }

  // ---------------------------------------------------------------------------
  // Mejorado paralelo
  // Misma estructura que la secuencial; lo que cambia es que las preguntas al
  // oraculo de una ronda se hacen en paralelo con .par (splitter + combiner).
  // umbral: si la ronda tiene a lo sumo `umbral` candidatos, se filtra en secuencial.
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {

    def filtrar(cands: Vector[Seq[Char]]): Vector[Seq[Char]] =
      if (cands.length <= umbral) cands.filter(o)
      else cands.par.filter(o).toVector

    def buscar(cands: Vector[Seq[Char]]): Option[Seq[Char]] =
      if (cands.length <= umbral) cands.find(o)
      else cands.par.find(o)

    @tailrec
    def ronda(k: Int, sc: Vector[Seq[Char]]): Seq[Char] = {
      val candidatos = for {      // SC_{k-1} . Sigma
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
    else ronda(1, Vector(Seq()))  // SC_0 = { lambda }
  }

  // ---------------------------------------------------------------------------
  // Pendientes
  // ---------------------------------------------------------------------------
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def evaluarCandidatas(candidatas: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      if (candidatas.size >= umbral) {
        candidatas.par.filter(o).seq
      } else {
        candidatas.filter(o)
      }
    }

    @tailrec
    def avanzar(sc: Seq[Seq[Char]], kActual: Int): Seq[Char] = {
      if (kActual > n) {
        sc.find(_.length == n).getOrElse(Seq.empty)
      } else {
        val candidatas = for {
          s1 <- sc
          s2 <- sc
        } yield s1 ++ s2

        val validas = evaluarCandidatas(candidatas)
        avanzar(validas, kActual * 2)
      }
    }

    val iniciales = alfabeto.map(c => Seq(c)).filter(o)
    if (n <= 0) Seq.empty
    else if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
    else avanzar(iniciales, 2)
  }

  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def subcadenasDeLongitudK(s: Seq[Char], k: Int): Seq[Seq[Char]] =
      if (k <= 0 || s.length < k) Seq.empty
      else (0 to s.length - k).map(i => s.slice(i, i + k))


      def pasaFiltro(candidata: Seq[Char], scPrevio: Seq[Seq[Char]], kSub: Int): Boolean =
        subcadenasDeLongitudK(candidata, kSub).forall(scPrevio.contains)

    def filtrarYEvaluar(candidatas: Seq[Seq[Char]], scPrevio: Seq[Seq[Char]], kMitad: Int): Seq[Seq[Char]] = {
      if (candidatas.size >= umbral) {
        candidatas.par
          .filter(cand => pasaFiltro(cand, scPrevio, kMitad))
          .filter(o)
          .seq
      } else {
        candidatas
          .filter(cand => pasaFiltro(cand, scPrevio, kMitad))
          .filter(o)
      }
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
        } yield s1 ++ s2

        val validas = filtrarYEvaluar(candidatas, sc, kMitad)
        avanzar(validas, kActual * 2)
      }
    }

    val iniciales = alfabeto.map(c => Seq(c)).filter(o)
    if (n <= 0) Seq.empty
    else if (n == 1) iniciales.headOption.getOrElse(Seq.empty)
    else avanzar(iniciales, 2)
  }
}



def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = ???
}