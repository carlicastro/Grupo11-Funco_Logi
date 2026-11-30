package parser

import modelo.Programa

object ProgramaParser {
  def parsear(lineas: List[String]): Programa = {
    val clausulas = lineas
      .map(_.trim)
      .filter(linea => linea.nonEmpty && !linea.startsWith("%"))
      .flatMap(linea => ClausulaParser.parsear(linea))
    Programa(clausulas)
  }
}
