import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

val s1 = Seq('a', 'g', 'g', 'a')
val s2 = Seq('g', 'a', 'a', 't', 'c', 'c', 'a', 'g', 'a', 't')   // ejemplo del enunciado
val s3 = Seq('t')
val s4 = Seq('t', 't', 't', 't')
val s5 = Seq('c', 'a', 'c', 't', 'g')

// ---------------- Ingenuo 4^n preguntas en el peor caso; USAR N PEQUEÑO
reconstruirCadenaIngenuo(s1.length, crearOraculo(1)(s1)) == s1
reconstruirCadenaIngenuo(s3.length, crearOraculo(1)(s3)) == s3
reconstruirCadenaIngenuo(s4.length, crearOraculo(1)(s4)) == s4   // peor caso: es la ultima (256 preguntas)
reconstruirCadenaIngenuo(s5.length, crearOraculo(1)(s5)) == s5

// ---------------- Mejorado
reconstruirCadenaMejorado(s1.length, crearOraculo(1)(s1)) == s1
reconstruirCadenaMejorado(s2.length, crearOraculo(1)(s2)) == s2
reconstruirCadenaMejorado(s3.length, crearOraculo(1)(s3)) == s3
reconstruirCadenaMejorado(s4.length, crearOraculo(1)(s4)) == s4
reconstruirCadenaMejorado(s5.length, crearOraculo(1)(s5)) == s5

// Cada comparacion debe dar true.
val c1 = "agga".toList
val c2 = "gaatccagat".toList          // ejemplo del enunciado
val c3 = "t".toList
val c4 = "tttt".toList
val c5 = "cactg".toList
val c6 = "acgtacgtacgtacgt".toList    // n = 16, solo para el mejorado

// ---------------- Ingenuo paralelo (n pequeno: 4^n preguntas en el peor caso)
reconstruirCadenaIngenuoPar(10)(c1.length, crearOraculo(1)(c1)) == c1
reconstruirCadenaIngenuoPar(10)(c3.length, crearOraculo(1)(c3)) == c3   // 4 <= 10: usa la secuencial
reconstruirCadenaIngenuoPar(10)(c4.length, crearOraculo(1)(c4)) == c4
reconstruirCadenaIngenuoPar(10)(c5.length, crearOraculo(1)(c5)) == c5
reconstruirCadenaIngenuoPar(10)(c5.length, crearOraculo(1)(c5)) ==
  reconstruirCadenaIngenuo(c5.length, crearOraculo(1)(c5))              // misma respuesta que la secuencial

// ---------------- Mejorado paralelo
reconstruirCadenaMejoradoPar(4)(c1.length, crearOraculo(1)(c1)) == c1
reconstruirCadenaMejoradoPar(4)(c2.length, crearOraculo(1)(c2)) == c2
reconstruirCadenaMejoradoPar(4)(c3.length, crearOraculo(1)(c3)) == c3
reconstruirCadenaMejoradoPar(1000)(c2.length, crearOraculo(1)(c2)) == c2   // umbral alto: todo secuencial
reconstruirCadenaMejoradoPar(4)(c6.length, crearOraculo(1)(c6)) ==
  reconstruirCadenaMejorado(c6.length, crearOraculo(1)(c6))                // misma respuesta que la secuencial

// ---------------- Comparacion de tiempos
def tiempo[T](body: => T): Double = {
  val inicio = System.nanoTime
  body
  (System.nanoTime - inicio) / 1e6
}
val or6 = crearOraculo(1)(c6)
tiempo(reconstruirCadenaMejorado(c6.length, or6))
tiempo(reconstruirCadenaMejoradoPar(4)(c6.length, or6))

val or5 = crearOraculo(1)(c5)
tiempo(reconstruirCadenaIngenuo(c5.length, or5))
tiempo(reconstruirCadenaIngenuoPar(10)(c5.length, or5))