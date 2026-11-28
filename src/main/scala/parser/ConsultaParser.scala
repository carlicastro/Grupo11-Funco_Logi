package parser

import modelo.Predicado

object ConsultaParser {
  def parsear(texto: String): Option[Predicado] = {
    val limpio = texto.trim.stripSuffix(".")
    PredicadoParser.parsear(limpio)
}
}
