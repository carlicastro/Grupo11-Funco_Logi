package parser

object ParserAuxiliar {
  def dividir(texto: String, delimitador: Char, soloPrimero: Boolean = false): List[String] = {
    def recorrer(i: Int, profundidad: Int, dentroDeTexto: Boolean, inicio: Int, resultado: List[String]): List[String] = {
      i >= texto.length match {
        case true =>
          (texto.substring(inicio).trim :: resultado).reverse
        case false =>
          (texto(i), dentroDeTexto, profundidad) match {
            case ('"', dentro, prof) =>
              recorrer(i + 1, prof, !dentro, inicio, resultado)
            case ('(', false, prof) =>
              recorrer(i + 1, prof + 1, false, inicio, resultado)
            case (')', false, prof) =>
              recorrer(i + 1, prof - 1, false, inicio, resultado)
            case (c, false, 0) if c == delimitador && soloPrimero =>
              val parte = texto.substring(inicio, i).trim
              (texto.substring(i + 1).trim :: parte :: resultado).reverse
            case (c, false, 0) if c == delimitador =>
              val parte = texto.substring(inicio, i).trim
              recorrer(i + 1, 0, false, i + 1, parte :: resultado)
            case _ =>
              recorrer(i + 1, profundidad, dentroDeTexto, inicio, resultado)
          }
      }
    }

    recorrer(0, 0, false, 0, Nil)
  }

  def combinarOpciones[A](lista: List[Option[A]]): Option[List[A]] = {
    lista.foldRight(Some(Nil): Option[List[A]]) {
      case (Some(x), Some(acc)) => Some(x :: acc)
      case _ => None
    }
  }

  def dividirRegla(texto: String): Option[(String, String)] = {
    def recorrer(i: Int, profundidad: Int, dentroDeTexto: Boolean): Option[(String, String)] = {
      (i + 1 >= texto.length) match {
        case true => None
        case false =>
          val c = texto(i)
          (c, dentroDeTexto, profundidad) match {
            case ('"', dentro, prof) => recorrer(i + 1, prof, !dentro)
            case ('(', false, prof) => recorrer(i + 1, prof + 1, false)
            case (')', false, prof) => recorrer(i + 1, prof - 1, false)
            case (':', false, 0) if texto(i + 1) == '-' =>
              Some((texto.substring(0, i).trim, texto.substring(i + 2).trim))
            case _ => recorrer(i + 1, profundidad, dentroDeTexto)
          }
      }
    }

    recorrer(0, 0, false)
  }
}

