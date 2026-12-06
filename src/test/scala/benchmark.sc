import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

// Genera los numeros para las tablas del informe.
// Tiempos en milisegundos. Aceleracion = secuencial / paralelo.

def tiempo[T](body: => T): Double = {
  val inicio = System.nanoTime
  body
  (System.nanoTime - inicio) / 1e6
}

val r = new scala.util.Random(2026)
def cadena(n: Int): Seq[Char] = (1 to n).map(_ => alfabeto(r.nextInt(4))).toList

// Calentamiento de la JVM (no se mide)
val sCal = cadena(16)
reconstruirCadenaMejorado(16, crearOraculo(1)(sCal))
reconstruirCadenaMejoradoPar(8)(16, crearOraculo(1)(sCal))

// Tabla 1: mejorado, umbral 8
val tabla1 = for (n <- List(8, 16, 32, 64)) yield {
  val s  = cadena(n)
  val o  = crearOraculo(1)(s)
  val ts = tiempo(reconstruirCadenaMejorado(n, o))
  val tp = tiempo(reconstruirCadenaMejoradoPar(8)(n, o))
  (n, ts, tp, ts / tp)
}
tabla1.foreach(println)

// Tabla 2: mejorado paralelo con distintos umbrales, n = 32
val s32  = cadena(32)
val o32  = crearOraculo(1)(s32)
val ts32 = tiempo(reconstruirCadenaMejorado(32, o32))
val tabla2 = for (u <- List(4, 16, 64, 256)) yield {
  val tp = tiempo(reconstruirCadenaMejoradoPar(u)(32, o32))
  (u, tp, ts32 / tp)
}
tabla2.foreach(println)

// Tabla 3: ingenuo, umbral 16 (n pequeno: hasta 4^n preguntas)
val tabla3 = for (n <- List(4, 5, 6)) yield {
  val s  = cadena(n)
  val o  = crearOraculo(1)(s)
  val ts = tiempo(reconstruirCadenaIngenuo(n, o))
  val tp = tiempo(reconstruirCadenaIngenuoPar(16)(n, o))
  (n, ts, tp, ts / tp)
}
tabla3.foreach(println)