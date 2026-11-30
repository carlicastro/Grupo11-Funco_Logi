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
    val sinPunto = limpio.stripSuffix(".").trim
    sinPunto match {
      case "" => None
      case contenido =>
        ParserAuxiliar.dividirRegla(contenido) match {
          case Some((textoCabeza, textoCuerpo)) =>
            PredicadoParser.parsear(textoCabeza).flatMap { cabeza =>
              val condiciones = ParserAuxiliar.dividir(textoCuerpo, ',')
              ParserAuxiliar.combinarOpciones(condiciones.map(parsearCondicion)).map { cuerpo =>
                Clausula(cabeza, cuerpo)
              }
            }
          case None =>
            PredicadoParser.parsear(contenido).map { cabeza =>
              Clausula(cabeza, List())
            }
        }
    }
  }
}