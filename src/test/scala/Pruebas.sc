import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._

// =====================================================================
// Casos extremos: 3 por función
// =====================================================================

def prueba(nombre: String, cadena: String)(f: (Int, Oraculo) => Seq[Char]): Boolean = {
  val c = cadena.toList
  val r = f(c.length, crearOraculo(1)(c))
  val bien = r == c
  println(s"${if (bien) "OK   " else "FALLA"} $nombre  [$cadena]")
  bien
}

val resultados: Seq[Boolean] = Seq(

  // ---------------- Secuenciales ----------------

  // Ingenuo
  prueba("Ingenuo", "a")(reconstruirCadenaIngenuo),
  prueba("Ingenuo", "tttt")(reconstruirCadenaIngenuo),
  prueba("Ingenuo", "gat")(reconstruirCadenaIngenuo),

  // Mejorado
  prueba("Mejorado", "t")(reconstruirCadenaMejorado),
  prueba("Mejorado", "aaaaaaaaaaaaaaaa")(reconstruirCadenaMejorado),
  prueba("Mejorado", "acgtgcatcgat")(reconstruirCadenaMejorado),

  // Turbo
  prueba("Turbo", "t")(reconstruirCadenaTurbo),
  prueba("Turbo", "tttttttt")(reconstruirCadenaTurbo),
  prueba("Turbo", "acgtgcat")(reconstruirCadenaTurbo),

  // Turbo Mejorada
  prueba("TurboMejorada", "ac")(reconstruirCadenaTurboMejorada),
  prueba("TurboMejorada", "acgtacgtacgtacgt")(reconstruirCadenaTurboMejorada),
  prueba("TurboMejorada", "acgtgcat")(reconstruirCadenaTurboMejorada),

  // Turbo Acelerada
  prueba("TurboAcelerada", "t")(reconstruirCadenaTurboAcelerada),
  prueba("TurboAcelerada", "ac")(reconstruirCadenaTurboAcelerada),
  prueba("TurboAcelerada", "acgtgcatacgtgcat")(reconstruirCadenaTurboAcelerada),

  // ---------------- Paralelas ----------------

  // IngenuoPar (umbral vs 4^n)
  prueba("IngenuoPar u=1", "a")(reconstruirCadenaIngenuoPar(1)),
  prueba("IngenuoPar u=1", "tttt")(reconstruirCadenaIngenuoPar(1)),
  prueba("IngenuoPar u=63", "gat")(reconstruirCadenaIngenuoPar(63)),   // 64 > 63: tareas
  prueba("IngenuoPar u=64", "gat")(reconstruirCadenaIngenuoPar(64)),   // 64 <= 64: secuencial

  // MejoradoPar
  prueba("MejoradoPar u=1", "t")(reconstruirCadenaMejoradoPar(1)),
  prueba("MejoradoPar u=1", "aaaaaaaaaaaaaaaa")(reconstruirCadenaMejoradoPar(1)),
  prueba("MejoradoPar u=1000", "aaaaaaaaaaaaaaaa")(reconstruirCadenaMejoradoPar(1000)),
  prueba("MejoradoPar u=1", "acgtgcatcgat")(reconstruirCadenaMejoradoPar(1)),
  prueba("MejoradoPar u=1000", "acgtgcatcgat")(reconstruirCadenaMejoradoPar(1000)),

  // TurboPar
  prueba("TurboPar u=1", "t")(reconstruirCadenaTurboPar(1)),
  prueba("TurboPar u=1", "tttttttt")(reconstruirCadenaTurboPar(1)),   // 1 >= 1: par
  prueba("TurboPar u=2", "tttttttt")(reconstruirCadenaTurboPar(2)),   // 1 < 2: secuencial
  prueba("TurboPar u=1", "acgtgcat")(reconstruirCadenaTurboPar(1)),
  prueba("TurboPar u=1000", "acgtgcat")(reconstruirCadenaTurboPar(1000)),

  // TurboMejoradaPar
  prueba("TurboMejoradaPar u=1", "ac")(reconstruirCadenaTurboMejoradaPar(1)),
  prueba("TurboMejoradaPar u=1", "acgtacgtacgtacgt")(reconstruirCadenaTurboMejoradaPar(1)),
  prueba("TurboMejoradaPar u=49", "acgtgcat")(reconstruirCadenaTurboMejoradaPar(49)),

  // TurboAceleradaPar (umbral vs |SC|, comparación estricta)
  prueba("TurboAceleradaPar u=0", "t")(reconstruirCadenaTurboAceleradaPar(0)),
  prueba("TurboAceleradaPar u=0", "aaaaaaaa")(reconstruirCadenaTurboAceleradaPar(0)),   // 1 > 0: par
  prueba("TurboAceleradaPar u=1", "aaaaaaaa")(reconstruirCadenaTurboAceleradaPar(1)),   // 1 > 1 falso: secuencial
  prueba("TurboAceleradaPar u=4", "acgtgcat")(reconstruirCadenaTurboAceleradaPar(4))
)

resultados.forall(identity)   // debe dar true