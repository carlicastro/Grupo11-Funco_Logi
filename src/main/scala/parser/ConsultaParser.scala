package parser

import modelo.Predicado

object ConsultaParser {
  def parsear(texto: String): Option[Predicado] = {
    val sinPrefijo = texto.trim.stripPrefix("?-").trim
    val sinPunto = sinPrefijo.stripSuffix(".").trim
    sinPunto match {
      case "" => None
      case limpio => PredicadoParser.parsear(limpio)
    }
  }
}
