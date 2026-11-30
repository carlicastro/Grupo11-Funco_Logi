package unificacion

import modelo._

case class Sustitucion(asignaciones: Map[String, Termino] = Map()) {

  def aplicar(termino: Termino): Termino = {
    termino match {

      case Variable(nombre) =>
        asignaciones.get(nombre) match {
          case Some(valor) => aplicar(valor)
          case None => termino
        }

      case p: Predicado =>
        aplicar(p)

      case otro => otro
    }
  }

  def aplicar(predicado: Predicado): Predicado = {
    Predicado(
      predicado.nombre,
      predicado.argumentos.map(aplicar)
    )
  }

  def agregar(variable: Variable, termino: Termino): Sustitucion = {
    Sustitucion(asignaciones + (variable.nombre -> termino))
  }

  def limpiarVariables(variablesConsulta: List[String]): List[(String, Termino)] = {
    val valores: List[(String, Termino)] = variablesConsulta.map { v =>
      v -> aplicar(Variable(v))
    }

    val representantes: Map[String, String] = valores
      .collect { case (vConsulta, Variable(vInterna)) => vInterna -> vConsulta }
      .groupBy(_._1)
      .map { case (vInterna, pares) => vInterna -> pares.last._2 }

    valores.flatMap {
      case (vConsulta, Variable(vInterna)) =>
        representantes.get(vInterna) match {
          case Some(rep) if rep != vConsulta => Some(vConsulta -> Variable(rep))
          case _ => None
        }
      case (vConsulta, terminoConcreto) => Some(vConsulta -> sustituirVariablesInternas(terminoConcreto, representantes))
    }
  }

  private def sustituirVariablesInternas(termino: Termino, representantes: Map[String, String]): Termino = termino match {
    case Variable(nombre) if nombre.contains("_fresh_") =>
      representantes.get(nombre) match {
        case Some(rep) => Variable(rep)
        case None => Variable(nombre.takeWhile(_ != '_'))
      }
    case p: Predicado => Predicado(p.nombre, p.argumentos.map(sustituirVariablesInternas(_, representantes)))
    case otro => otro
  }
}