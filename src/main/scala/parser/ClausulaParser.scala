package parser

import modelo.{Clausula, Predicado}

object ClausulaParser {

  private def parsearCondicion(condicion: String): Option[Predicado] = {
    condicion match {
      case "false" => Some(Predicado("false", List()))
      case "true" => Some(Predicado("true", List()))
      case _ => ParserAuxiliar.dividir(condicion, '=', soloPrimero = true) match {
          case List(izquierda, derecha) => TerminoParser.parsear(izquierda).flatMap { izq =>
              TerminoParser.parsear(derecha).map { der =>
                Predicado("=", List(izq, der))
              }
            }
          case _ => PredicadoParser.parsear(condicion)
        }
    }
  }

  def parsear(texto: String): Option[Clausula] = {
    val limpio = texto.trim
    val sinPunto = limpio.stripSuffix(".")
    sinPunto.split(":-", 2).toList match {
      case List(textoCabeza, textoCuerpo) => PredicadoParser.parsear(textoCabeza).flatMap { cabeza =>
          val condiciones = ParserAuxiliar.dividir(textoCuerpo, ',')
          ParserAuxiliar.combinarOpciones(condiciones.map(parsearCondicion)).map { cuerpo =>
            Clausula(cabeza, cuerpo)
          }
        }
      case _ => PredicadoParser.parsear(sinPunto).map { cabeza =>Clausula(cabeza, List())
        }
    }
  }
}