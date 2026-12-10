/****
 Universidad del Valle
 Ingeniería de Sistemas
 Programación Funcional
 Taller 3

 Autores : JUAN DAVID SOLARTE CHAMORRO

 ******/
package object Oraculo {

  val alfabeto = Seq('a', 'c', 'g', 't')
  type Oraculo = Seq[Char] => Boolean

  def crearOraculo(delay: Int)(c: Seq[Char]): Oraculo = {
    def esSubcadena(s: Seq[Char]): Boolean = {
      Thread.sleep(delay)
      c.containsSlice(s)
    }

    esSubcadena
  }
}