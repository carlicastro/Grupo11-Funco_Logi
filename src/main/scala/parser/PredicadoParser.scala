package parser

import modelo.Predicado
import scala.collection.mutable.ListBuffer

object PredicadoParser {

  private def separarArgumentos(contenido: String): List[String] = {
    def recorrer(i: Int, profundidad: Int, dentroDeTexto: Boolean, inicio: Int, argumentos: List[String]): List[String] = {
      if (i >= contenido.length) {
        (contenido.substring(inicio).trim :: argumentos).reverse
      } else {
        val caracter = contenido(i)

        (caracter, dentroDeTexto, profundidad) match {
          case ('"', dentro, prof) =>
            recorrer(i + 1, prof, !dentro, inicio, argumentos)
          case ('(', false, prof) =>
            recorrer(i + 1, prof + 1, false, inicio, argumentos)
          case (')', false, prof) =>
            recorrer(i + 1, prof - 1, false, inicio, argumentos)
          case (',', false, 0) =>
            val argumento = contenido.substring(inicio, i).trim
            recorrer(i + 1, profundidad, dentroDeTexto, i + 1, argumento :: argumentos)
          case _ =>
            recorrer(i + 1, profundidad, dentroDeTexto, inicio, argumentos)
        }
      }
    }
    recorrer(0, 0, false, 0, Nil)
  }



  def parsear(texto: String): Predicado = {

    val limpio = texto.trim

    val posicionParentesis = limpio.indexOf("(")
    val nombre = limpio.substring(0, posicionParentesis)

    val contenido = limpio.substring(posicionParentesis + 1, limpio.length - 1)

    val argumentos = {
      contenido.trim match {
        case "" =>
          List()

        case _ =>
          separarArgumentos(contenido)
          .map(argumento => TerminoParser.parsear(argumento))
      }
    }

    Predicado(nombre, argumentos)
  }
}
