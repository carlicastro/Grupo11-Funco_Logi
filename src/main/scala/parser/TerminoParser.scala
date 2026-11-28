package parser

import modelo.{Atomo, Numero, Termino, Texto, Variable}

object TerminoParser {

  def parsear(texto: String): Option[Termino] = {
    val limpio = texto.trim
    limpio match {
      case "" => None
      case t if t.length >= 2 && t.startsWith("\"") && t.endsWith("\"") => Some(Texto(t.tail.init))
      case t if t.toIntOption.isDefined => t.toIntOption.map(Numero(_))
      case t if t.head.isUpper || t.head == '_' => Some(Variable(t))
      case t if t.contains("(") && t.endsWith(")") => PredicadoParser.parsear(t)
      case t if !t.contains("(") && !t.contains(")") && !t.contains("\"") => Some(Atomo(t))
      case _ => None
    }
  }
}
