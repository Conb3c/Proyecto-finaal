/****
 Ejecución:
 sbt "Test/runMain Benchmark"                   -> todos los algoritmos
 sbt "Test/runMain Benchmark turboacelerada"    -> solo los que contengan ese nombre
 ******/
import org.scalameter.*
import Oraculo.*
import ReconstCadenas.*
import ReconstCadenasPar.*

import java.nio.file.{Files, Paths}
import scala.util.Random

object Benchmark {


  val retardo = 1        
  val semilla = 2026L    


  val medidor = config(
    Key.exec.minWarmupRuns := 1,
    Key.exec.maxWarmupRuns := 2,
    Key.exec.benchRuns     := 3,
    Key.verbose            := false
  ).withWarmer(new Warmer.Default)

  def medir(cuerpo: => Seq[Char]): Double = medidor.measure(cuerpo).value


  def cadenaAleatoria(n: Int): Seq[Char] = {
    val r = new Random(semilla + n)
    List.fill(n)(alfabeto(r.nextInt(alfabeto.length)))
  }


  case class Algoritmo(
                        nombre: String,
                        secuencial: (Int, Oraculo) => Seq[Char],
                        paralela: Int => (Int, Oraculo) => Seq[Char],
                        tamanos: Seq[Int],
                        umbrales: Seq[Int]
                      )


  val umbralesSC = Seq(1, 16, 64, 256, 4096)

  val algoritmos: List[Algoritmo] = List(

    Algoritmo("Ingenuo",
      (n, o) => reconstruirCadenaIngenuo(n, o),
      u => (n, o) => reconstruirCadenaIngenuoPar(u)(n, o),
      Seq(3, 4, 5, 6), Seq(1, 256, 100000)),
    Algoritmo("Mejorado",
      (n, o) => reconstruirCadenaMejorado(n, o),
      u => (n, o) => reconstruirCadenaMejoradoPar(u)(n, o),
      Seq(8, 16, 32, 64), umbralesSC),
    Algoritmo("Turbo",
      (n, o) => reconstruirCadenaTurbo(n, o),
      u => (n, o) => reconstruirCadenaTurboPar(u)(n, o),
      Seq(8, 16, 32, 64), umbralesSC),
    Algoritmo("Turbo Mejorada",
      (n, o) => reconstruirCadenaTurboMejorada(n, o),
      u => (n, o) => reconstruirCadenaTurboMejoradaPar(u)(n, o),
      Seq(16, 32, 64, 128, 256), umbralesSC),
    Algoritmo("Turbo Acelerada",
      (n, o) => reconstruirCadenaTurboAcelerada(n, o),
      u => (n, o) => reconstruirCadenaTurboAceleradaPar(u)(n, o),
      Seq(16, 32, 64, 128, 256), umbralesSC)
  )


  case class Fila(algoritmo: String, n: Int, umbral: Int,
                  tSeq: Double, tPar: Double, correcto: Boolean) {
    def speedup: Double = tSeq / tPar
  }

  def evaluar(a: Algoritmo): Seq[Fila] =
    for {
      n <- a.tamanos
      secreto = cadenaAleatoria(n)
      o       = crearOraculo(retardo)(secreto)
      okSeq   = a.secuencial(n, o) == secreto    
      tSeq    = medir(a.secuencial(n, o))
      u <- a.umbrales
    } yield {
      val okPar = a.paralela(u)(n, o) == secreto
      val fila  = Fila(a.nombre, n, u, tSeq, medir(a.paralela(u)(n, o)), okSeq && okPar)
      Console.err.println(f"  ${a.nombre}%-16s n=$n%-4d umbral=$u%-6d seq=${fila.tSeq}%9.1f ms  par=${fila.tPar}%9.1f ms")
      fila
    }


  def tabla(nombre: String, filas: Seq[Fila]): String = {
    val encabezado = Seq(
      s"### $nombre", "",
      "| n | umbral | secuencial (ms) | paralelo (ms) | speedup | correcto |",
      "|---:|---:|---:|---:|---:|:---:|")
    val cuerpo = for (f <- filas) yield
      f"| ${f.n} | ${f.umbral} | ${f.tSeq}%.1f | ${f.tPar}%.1f | ${f.speedup}%.2f | ${if (f.correcto) "sí" else "NO"} |"
    (encabezado ++ cuerpo).mkString("\n")
  }

  def csv(filas: Seq[Fila]): String =
    (Seq("algoritmo,n,umbral,secuencial_ms,paralelo_ms,speedup,correcto") ++
      filas.map(f => f"${f.algoritmo},${f.n},${f.umbral},${f.tSeq}%.3f,${f.tPar}%.3f,${f.speedup}%.3f,${f.correcto}"))
      .mkString("\n")

  def main(args: Array[String]): Unit = {
    def clave(s: String) = s.toLowerCase.replace(" ", "")
    val elegidos =
      if (args.isEmpty) algoritmos
      else algoritmos.filter(a => args.exists(x => clave(a.nombre).contains(clave(x))))

    println(s"Núcleos disponibles: ${Runtime.getRuntime.availableProcessors}")
    println(s"Java ${System.getProperty("java.version")} · retardo del oráculo: $retardo ms · semilla: $semilla")
    println("Cadenas: aleatorias uniformes sobre {a,c,g,t}, una por cada n (semilla + n)\n")

    val resultados = for (a <- elegidos) yield (a.nombre, evaluar(a))

    resultados.foreach { case (nombre, filas) => println(tabla(nombre, filas) + "\n") }

    Files.writeString(Paths.get("resultados_benchmark.csv"), csv(resultados.flatMap(_._2)))
    println("CSV guardado en resultados_benchmark.csv")
  }
}