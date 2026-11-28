package parser

import modelo.{Clausula, Predicado}

import scala.annotation.tailrec

object ClausulaParser {


  private def separarCondiciones(texto: String): List[String] = {
    @tailrec
    def recorrer(i: Int, profundidad: Int, dentroDeTexto: Boolean, inicio: Int, resultado: List[String]): List[String] = {
      i >= texto.length match {
        case true =>
          (texto.substring(inicio).trim :: resultado).reverse

        case false =>
          val caracter = texto(i)

          (caracter, dentroDeTexto, profundidad) match {
            case ('"', dentro, prof) =>
              recorrer(i + 1, prof, !dentro, inicio, resultado)
            case ('(', false, prof) =>
              recorrer(i + 1, prof + 1, false, inicio, resultado)
            case (')', false, prof) =>
              recorrer(i + 1, prof - 1, false, inicio, resultado)
            case (',', false, 0) =>
              val condicion = texto.substring(inicio, i).trim
              recorrer(i + 1, profundidad, dentroDeTexto, i + 1, condicion :: resultado)
            case _ =>
              recorrer(i + 1, profundidad, dentroDeTexto, inicio, resultado)
          }
      }
    }
    recorrer(0, 0, false, 0, Nil)
  }


  def parsear(texto: String): Clausula = {
    val limpio = texto.trim
    val sinPunto = limpio.stripSuffix(".")
    sinPunto.split(":-",2).toList match {
      case textoCabeza :: textoCuerpo :: Nil =>
        val cabeza = PredicadoParser.parsear(textoCabeza)
        val condiciones = separarCondiciones(textoCuerpo)

        val cuerpo = condiciones.map {
          case "false" =>
            Predicado("false", List())

          case "true" =>
            Predicado("true", List())

          case condicion if condicion.contains("=") =>
            val partes = condicion.split("=", 2)
            val parteIzquierda = TerminoParser.parsear(partes(0).trim)
            val parteDerecha = TerminoParser.parsear(partes(1).trim)
            Predicado("=", List(parteIzquierda, parteDerecha))

          case condicion =>
            PredicadoParser.parsear(condicion)
        }

        Clausula(cabeza, cuerpo)

      case textoCabeza :: Nil =>
        val cabeza = PredicadoParser.parsear(sinPunto)
        Clausula(cabeza, List())

      case _ =>
        throw new IllegalArgumentException(s"Error: El formato de la clausula no es correcto: $texto")
    }
  }
}