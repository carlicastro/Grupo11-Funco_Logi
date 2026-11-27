import modelo.Variable
import motor.MotorInferencia
import parser.*
import unificacion.Sustitucion

object Main {
  def main(args: Array[String]): Unit = {
    args match {
      case Array(archivoConocimiento, archivoConsultas) =>
        archivoConocimiento match {
          // Verificar que el archivo de conocimiento existe y termina en .pl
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

        // Cargar el archivo de conocimiento
        val conocimiento = scala.io.Source.fromFile(archivo).getLines().toList

        // Procesar las consultas línea por línea: una respuesta por cada consulta
        scala.io.Source.fromFile(archivoEntrada).getLines().foreach { consulta =>
          println(procesarConsulta(consulta.trim, conocimiento))
        }

      case _ =>
        System.err.println("Uso: sbt \"run <base_de_conocimientos.pl> <consultas.txt>\"")
        System.exit(1)
    }
  }

  def procesarConsulta(consulta: String, conocimiento: List[String]): String = {
    val programa = ProgramaParser.parsear(conocimiento)
    val consultaParseada = ConsultaParser.parsear(consulta)
    val variables: List[String] = FormatoSalida.obtenerVariables(consultaParseada)
    val resultados: List[Sustitucion] = MotorInferencia.resolver(consultaParseada, programa)
    (variables, resultados) match{
      case (_, Nil) =>
        "false"
      case (Nil, _) =>
        "true"
      case (_, _) =>
        val solucionesFormateadas =
          resultados.map { sigma =>
            
             val asignaciones = 
               variables.map { nombre =>
                 
                 val valor = 
                   sigma.aplicar(Variable(nombre))
                   
                 s"$nombre=${FormatoSalida.mostrarTermino(valor)}"
               }
             "(" + asignaciones.mkString(";") + ")"
          }
        "true [" + solucionesFormateadas.mkString(",") + "]"
     }
  }
}
