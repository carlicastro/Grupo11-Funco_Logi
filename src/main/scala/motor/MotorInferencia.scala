package motor

import modelo._
import operaciones_built_in.Operaciones
import unificacion._

import scala.annotation.tailrec

object MotorInferencia {

  private case class EstadoBusqueda(objetivos: List[Predicado], sigma: Sustitucion, camino: List[Int])

  private def renombrarVariables(clausula: Clausula, id: String): Clausula = {
    def variablesDe(termino: Termino): List[String] =
      termino match {
        case Variable(nombre) => List(nombre)
        case p: Predicado => p.argumentos.flatMap(variablesDe)
        case _ => Nil
      }

    val nombresVariables = (variablesDe(clausula.cabeza) ++ clausula.cuerpo.flatMap(variablesDe)).distinct

    val variablesNuevas: Map[String, Variable] = nombresVariables.map { nombre =>
      nombre -> Variable(s"${nombre}_fresh_$id")
    }.toMap

    def renombrarTermino(termino: Termino): Termino =
      termino match {
        case Variable(nombre) => variablesNuevas(nombre)
        case p: Predicado =>
          Predicado(p.nombre, p.argumentos.map(renombrarTermino))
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
      case Predicado("not", List(interno: Predicado))
        if !Operaciones.esBuiltIn(interno) =>
        None
      case _ if Operaciones.esBuiltIn(consulta) =>
        Some(Operaciones.evaluar(consulta))
      case _ =>
        None
    }
  }

  def resolver(consulta: Predicado, programa: Programa): LazyList[Sustitucion] = {
    val estadoInicial = EstadoBusqueda(List(consulta), Sustitucion(), Nil)
    buscarSoluciones(programa, List(estadoInicial), 0)
  }

  private def buscarSoluciones(programa: Programa, fronteraInicial: List[EstadoBusqueda], siguienteIdInicial: Int): LazyList[Sustitucion] = {
    @tailrec
    def buscarSiguiente(frontera: List[EstadoBusqueda], siguienteId: Int): Option[(Sustitucion, (List[EstadoBusqueda], Int))] = {
      frontera match {
        case Nil =>
          None
        case estado :: pendientes =>
          estado.objetivos match {
            case Nil =>
              Some((estado.sigma, (pendientes, siguienteId)))
            case objetivo :: resto =>
              val objetivoAplicado =
                estado.sigma.aplicar(objetivo)
              objetivoAplicado match {
                case Predicado("false", Nil) =>
                  buscarSiguiente(pendientes, siguienteId)
                case Predicado("true", Nil) =>
                  val nuevoEstado = estado.copy(objetivos = resto)
                  buscarSiguiente(pendientes :+ nuevoEstado, siguienteId)
                case Predicado("=", List(izquierda, derecha)) =>
                  val resultado = derecha match {
                    case p: Predicado
                      if Operaciones.esBuiltIn(p) =>
                      Operaciones.evaluar(p) match {
                        case Right(valor) =>
                          Unificador.unificarTerminos(izquierda, valor, estado.sigma)
                        case Left(_) =>
                          None
                      }
                    case _ =>
                      Unificador.unificarTerminos(izquierda, derecha, estado.sigma)
                  }
                  resultado match {
                    case Some(nuevaSigma) =>
                      val nuevoEstado = EstadoBusqueda(resto, nuevaSigma, estado.camino)
                      buscarSiguiente(pendientes :+ nuevoEstado, siguienteId)
                    case None =>
                      buscarSiguiente(pendientes, siguienteId)
                  }

                case Predicado("not", List(interno: Predicado))
                  if !Operaciones.esBuiltIn(interno) && resolver(interno, programa).isEmpty =>
                  val nuevoEstado = estado.copy(objetivos = resto)
                  buscarSiguiente(pendientes :+ nuevoEstado, siguienteId)

                case Predicado("not", List(interno: Predicado))
                  if !Operaciones.esBuiltIn(interno) =>
                  buscarSiguiente(pendientes, siguienteId)

                case objetivo if Operaciones.esBuiltIn(objetivo) =>
                  Operaciones.evaluar(objetivo) match {
                    case Right(Atomo("true")) =>
                      val nuevoEstado = estado.copy(objetivos = resto)
                      buscarSiguiente(pendientes :+ nuevoEstado, siguienteId)
                    case _ =>
                      buscarSiguiente(pendientes, siguienteId)
                  }

                case _ =>
                  val (nuevosEstados, nuevoId) =
                    programa.clausulas.zipWithIndex.foldLeft(
                      (List.empty[EstadoBusqueda], siguienteId)
                    ) {
                      case ((acumulados, idActual), (clausula, indice)) =>
                        val clausulaNueva = renombrarVariables(clausula, idActual.toString)
                        val resultado = Unificador.unificarPredicados(objetivoAplicado, clausulaNueva.cabeza, estado.sigma)
                        val nuevosAcumulados = resultado match {
                          case Some(nuevaSigma) =>
                            val cuerpoAplicado = clausulaNueva.cuerpo.map(nuevaSigma.aplicar)
                            val restoAplicado = resto.map(nuevaSigma.aplicar)
                            val nuevoEstado = EstadoBusqueda(cuerpoAplicado ++ restoAplicado, nuevaSigma, estado.camino :+ indice)
                            acumulados :+ nuevoEstado
                          case None =>
                            acumulados
                        }

                        (nuevosAcumulados, idActual + 1)
                    }

                  buscarSiguiente(pendientes ++ nuevosEstados, nuevoId)
              }
          }
      }
    }

    LazyList.unfold((fronteraInicial, siguienteIdInicial)) {
      case (frontera, siguienteId) =>
        buscarSiguiente(frontera, siguienteId)
    }
  }
}
