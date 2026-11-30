import modelo.{Atomo, Programa, Variable}
import motor.MotorInferencia
import parser.*
import unificacion.Sustitucion

object Main {
  def main(args: Array[String]): Unit = {
    args match {
      case Array(archivoConocimiento, archivoConsultas) =>
        archivoConocimiento match {
          case nombre if !nombre.endsWith(".pl") =>
            System.err.println("Error: El archivo de conocimiento debe terminar en .pl")
            System.exit(1)
          case _ =>
        }

        val archivo = new java.io.File(archivoConocimiento)
        archivo.exists() match {
          case false =>
            System.err.println(s"Error: No se encontró el archivo $archivoConocimiento")
            System.exit(1)
          case true =>
        }

        val archivoEntrada = new java.io.File(archivoConsultas)
        archivoEntrada.exists() match {
          case false =>
            System.err.println(s"Error: No se encontró el archivo $archivoConsultas")
            System.exit(1)
          case true =>
        }

        val conocimiento = scala.io.Source.fromFile(archivo).getLines().toList
        val programa = ProgramaParser.parsear(conocimiento)

        scala.io.Source.fromFile(archivoEntrada).getLines().foreach { consulta =>
          println(procesarConsulta(consulta.trim, programa))
        }

      case _ =>
        System.err.println("Uso: sbt \"run <base_de_conocimientos.pl> <consultas.txt>\"")
        System.exit(1)
    }
  }

  def procesarConsulta(consulta: String, conocimiento: List[String]): String =
    procesarConsulta(consulta, ProgramaParser.parsear(conocimiento))

  def procesarConsulta(consulta: String, programa: Programa): String = {
    ConsultaParser.parsear(consulta) match {
      case None => "false"
      case Some(consultaParseada) =>
        MotorInferencia.evaluarConsultaBuiltIn(consultaParseada) match {
          case Some(Right(Atomo("true"))) => "true"
          case Some(Right(Atomo("false"))) => "false"
          case Some(Right(valor)) => FormatoSalida.mostrarTermino(valor)
          case Some(Left(_)) => "false"
          case None =>
            val variables: List[String] = FormatoSalida.obtenerVariables(consultaParseada).distinct
            val resultados: LazyList[Sustitucion] = MotorInferencia.resolver(consultaParseada, programa)
            (variables, resultados) match {
              case (_, LazyList()) => "false"
              case (Nil, _) => "true"
              case (_, _) =>
                val solucionesFormateadas = resultados
                  .map { sigma =>
                    val enlaces = sigma.limpiarVariables(variables)
                    val asignaciones = enlaces.map { case (nombre, valor) =>
                      s"$nombre=${FormatoSalida.mostrarTermino(valor)}"
                    }
                    asignaciones match {
                      case Nil => ""
                      case _ => "(" + asignaciones.mkString(";") + ")"
                    }
                  }
                  .filter(_.nonEmpty)
                  .distinct

                solucionesFormateadas match {
                  case LazyList() => "true"
                  case _ => "true [" + solucionesFormateadas.mkString(",") + "]"
                }
            }
        }
    }
  }
}
