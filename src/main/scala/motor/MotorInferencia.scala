package motor

import modelo.*
import operaciones_built_in.Operaciones
import unificacion.*

object MotorInferencia {
  private def renombrarVariables(clausula: Clausula, id: String): Clausula = {
    def variablesDe(termino: Termino): List[String] = termino match {
      case Variable(nombre) =>
        List(nombre)
      case p: Predicado =>
        p.argumentos.flatMap(variablesDe)
      case _ =>
        Nil
    }

    val nombresVariables = (variablesDe(clausula.cabeza) ++ clausula.cuerpo.flatMap(variablesDe)).distinct

    val variablesNuevas: Map[String, Variable] = nombresVariables.map { nombre =>
      nombre -> Variable(s"${nombre}_fresh_$id")
    }.toMap

    def renombrarTermino(termino: Termino): Termino = termino match {
      case Variable(nombre) => variablesNuevas(nombre)
      case p: Predicado => Predicado(p.nombre, p.argumentos.map(renombrarTermino))
      case otro => otro
    }

    def renombrarPredicado(predicado: Predicado): Predicado =
      Predicado(predicado.nombre, predicado.argumentos.map(renombrarTermino))

    val nuevaCabeza = renombrarPredicado(clausula.cabeza)
    val nuevoCuerpo = clausula.cuerpo.map(renombrarPredicado)
    Clausula(nuevaCabeza, nuevoCuerpo)
  }

  def evaluarConsultaBuiltIn(consulta: Predicado): Option[Either[String, Termino]] = {
    consulta match {
      case Predicado("not", List(interno: Predicado)) if !Operaciones.esBuiltIn(interno) => None
      case _ if Operaciones.esBuiltIn(consulta) => Some(Operaciones.evaluar(consulta))
      case _ => None
    }
  }

  def resolver(consulta: Predicado, programa: Programa): List[Sustitucion] = {
    resolverObjetivos(List(consulta), programa, Sustitucion(), Nil)
  }

  private def resolverObjetivos(objetivos: List[Predicado], programa: Programa, sigma: Sustitucion, camino: List[Int]): List[Sustitucion] = {
    objetivos match {
      case Nil => List(sigma)
      case objetivo :: resto => val objetivoAplicado = sigma.aplicar(objetivo)
        objetivoAplicado match {
          case Predicado("false", Nil) => Nil
          case Predicado("true", Nil) => resolverObjetivos(resto, programa, sigma, camino)
          case Predicado("=", List(parteIzquierda, parteDerecha)) =>
            parteDerecha match {
              case p: Predicado if Operaciones.esBuiltIn(p) =>
                Operaciones.evaluar(p) match {
                  case Right(resultado) =>
                    Unificador.unificarTerminos(parteIzquierda, resultado, sigma) match {
                      case Some(nuevaSigma) => resolverObjetivos(resto, programa, nuevaSigma, camino)
                      case None => Nil
                    }
                  case Left(_) => Nil
                }
              case _ =>
                Unificador.unificarTerminos(parteIzquierda, parteDerecha, sigma) match {
                  case Some(nuevaSigma) => resolverObjetivos(resto, programa, nuevaSigma, camino)
                  case None => Nil
                }
            }
          case Predicado("not", List(interno: Predicado)) if !Operaciones.esBuiltIn(interno) =>
            resolverObjetivos(List(interno), programa, sigma, camino) match {
              case Nil => resolverObjetivos(resto, programa, sigma, camino)
              case _   => Nil
            }
          case objetivo if Operaciones.esBuiltIn(objetivo) =>
            Operaciones.evaluar(objetivo) match {
              case Right(Atomo("true")) => resolverObjetivos(resto, programa, sigma, camino)
              case Right(_) => Nil
              case Left(_) => Nil
            }
          case _ =>
            programa.clausulas.zipWithIndex.flatMap {
              case (clausula, indice) =>
                val nuevoCamino = camino :+ indice
                val id = nuevoCamino.mkString("_")
                val clausulaNueva = renombrarVariables(clausula, id)
                Unificador.unificarPredicados(objetivoAplicado, clausulaNueva.cabeza, sigma).toList.flatMap { nuevaSigma =>
                  val cuerpoAplicado = clausulaNueva.cuerpo.map(nuevaSigma.aplicar)
                  val restoAplicado = resto.map(nuevaSigma.aplicar)
                  resolverObjetivos(cuerpoAplicado ++ restoAplicado, programa, nuevaSigma, nuevoCamino)
                }
            }
        }
    }
  }
}