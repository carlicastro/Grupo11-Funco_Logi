package parser

import modelo.Predicado

object PredicadoParser {

  def parsear(texto: String): Option[Predicado] = {
    val limpio = texto.trim
    limpio match {
      case "" => None
      case t if !t.contains("(") && !t.contains(")") => Some(Predicado(t, List()))
      case t if t.contains("(") && t.endsWith(")") =>
        val posicionParentesis = t.indexOf("(")
        val nombre = t.substring(0, posicionParentesis).trim
        val contenido = t.substring(posicionParentesis + 1, t.length - 1)
        nombre match {
          case "" => None
          case _ => contenido.trim match {
              case "" => Some(Predicado(nombre, List()))
              case _ =>
                val argsCrudos = ParserAuxiliar.dividir(contenido, ',')
                argsCrudos.contains("") match {
                  case true => None
                  case false => ParserAuxiliar.combinarOpciones(argsCrudos.map(TerminoParser.parsear)).map(args => Predicado(nombre, args))
                }
            }
        }
      case _ => None
    }
  }
}
