import Oraculo._
val sec = Seq('a','g','g','a')
val or  = crearOraculo(1)(sec)
or(Seq('g','g'))       // true
or(Seq('a','a'))       // false
or(Seq())              // true  (la cadena vacía λ es subcadena de todo)
or(sec)                // true