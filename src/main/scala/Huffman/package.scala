import Huffman.{ArbolH, combinar, hastaQue, listaDeHojasOrdenadas, listaUnitaria, ocurrencias}

import scala.annotation.tailrec

package object Huffman {

  abstract class ArbolH
  case class Nodo(izq: ArbolH, der: ArbolH, cars: List[Char], peso: Int) extends ArbolH
  case class Hoja(car: Char, peso: Int) extends ArbolH

  // Parte 1: Funciones esenciales y sencillas
  /** Devuelve el peso total del árbol */
  def peso(arbol: ArbolH): Int = arbol match {
    // IMPLEMENTA usando pattern matching
    case Hoja(_, p)           => p
    case Nodo(_, _, _, p)     => p
  }

  /** Devuelve la lista de caracteres (en hojas) que codifica el árbol */
  def cars(arbol: ArbolH): List[Char] = arbol match {
    // IMPLEMENTA usando pattern matching
    case Hoja(c, _)           => List(c)
    case Nodo(_, _, cs, _)    => cs
  }

  /** Crea un nodo interno a partir de dos subárboles (ya te dan la fórmula) */
  def hacerNodoArbolH(izq: ArbolH, der: ArbolH): ArbolH =
    Nodo(izq, der, cars(izq) ::: cars(der), peso(izq) + peso(der))

  // Parte 2: Construyendo árboles de Huffman

  /** Convierte una cadena en lista de chars (tal cual el enunciado) */
  def cadenaALista(cad: String): List[Char] = cad.toList

  /** Cuenta ocurrencias de cada caracter */
  def ocurrencias(cs: List[Char]): List[(Char, Int)] = {
    // SUGERENCIA: agrupa por identidad y mapea a (char, tamaño del grupo), preserva orden estable si quieres
    def inc(c: Char, frecs: List[(Char, Int)]): List[(Char, Int)] = frecs match {
      case Nil => (c, 1) :: Nil
      case (x, n) :: xs if x == c => (x, n + 1) :: xs
      case h :: t => h :: inc(c, t)
    }

    cs match {
      case Nil => Nil
      case h :: t => inc(h, ocurrencias(t))
    }
  }

  /** Crea lista de hojas ordenadas ascendentemente por frecuencia */
  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = {
    def ins(h: Hoja, hs: List[Hoja]): List[Hoja] = hs match {
      case Nil => h :: Nil
      case x :: xs if h.peso <= x.peso => h :: hs
      case x :: xs => x :: ins(h, xs)
    }

    frecs match {
      case Nil => Nil
      case (c, f) :: xs => ins(Hoja(c, f), listaDeHojasOrdenadas(xs))
    }
  }

  /** ¿La lista de árboles es unitaria? (exactamente 1) */
  def listaUnitaria(arboles: List[ArbolH]): Boolean = arboles match {
    case _ :: Nil => true
    case _ => false
  }

  /** Combina los dos árboles de menor peso en uno y mantiene la lista ordenada */
  def combinar(arboles: List[ArbolH]): List[ArbolH] = {
    def insA(a: ArbolH, as: List[ArbolH]): List[ArbolH] = as match {
      case Nil => a :: Nil
      case x :: xs if peso(a) <= peso(x) => a :: as
      case x :: xs => x :: insA(a, xs)
    }

    arboles match {
      case a :: b :: rest =>
        val nuevo = hacerNodoArbolH(a, b) // crea Nodo combinando a y b
        insA(nuevo, rest) // reinsertar manteniendo orden
      case _ => arboles
    }
  }

  /** Aplica mezclar repetidamente hasta que cond se cumpla */
  @tailrec
  def hastaQue(
                cond: List[ArbolH] => Boolean,
                mezclar: List[ArbolH] => List[ArbolH]
              )(listaOrdenadaArboles: List[ArbolH]): List[ArbolH] =
    if (cond(listaOrdenadaArboles)) listaOrdenadaArboles
    else hastaQue(cond, mezclar)(mezclar(listaOrdenadaArboles))


  /** Construye el árbol de Huffman óptimo para el texto (una sola línea con funciones anteriores) */
  def crearArbolDeHuffman(cs: List[Char]): ArbolH = {

    val hojas = listaDeHojasOrdenadas(ocurrencias(cs))
    val listaFinal = hastaQue(listaUnitaria, combinar)(hojas)
    listaFinal.head
  }


  // ---------------------------
  // Parte 3: Decodificación
  // ---------------------------
  type Bit = Int

  /** Decodifica una lista de bits usando el árbol dado */
  def decodificar(arbol: ArbolH, bits: List[Bit]): List[Char] = {
    @annotation.tailrec
    def loop(actual: ArbolH, rem: List[Bit], accRev: List[Char]): List[Char] = actual match {
      // Si alcanzamos una hoja, emitimos su caracter y reiniciamos en la raíz
      case Hoja(c, _) =>
        val nuevoAcc = c :: accRev
        rem match {
          case Nil => nuevoAcc.reverse
          case _   => loop(arbol, rem, nuevoAcc) // reiniciar desde la raíz con los bits que quedan
        }

      // Si estamos en un nodo, consumimos el siguiente bit y bajamos por la rama correspondiente
      case Nodo(izq, der, _, _) => rem match {
        case Nil         => accRev.reverse                 // no quedan bits: terminamos
        case 0 :: tail   => loop(izq, tail, accRev)         // 0 -> izquierda
        case 1 :: tail   => loop(der, tail, accRev)         // 1 -> derecha
        case _           => accRev.reverse                 // bit inválido: terminamos (defensivo)
      }
    }

    // Caso especial: si el árbol entero es una sola hoja.
    // Para evitar bucles infinitos, tratamos este caso explícitamente:
    arbol match {
      case Hoja(c, _) =>
        if (bits.isEmpty) List(c)
        else throw new IllegalArgumentException("No se puede decodificar: árbol tiene una sola hoja pero la lista de bits no está vacía")
      case _ =>
        loop(arbol, bits, Nil)
    }
  }


  // ---------------------------------------------
  // Parte 4a: Codificar recorriendo el árbol
  // ---------------------------------------------
  /** Codifica un texto recorriendo el árbol (menos eficiente) */
  def codificar(arbol: ArbolH)(texto: List[Char]): List[Bit] = {

    def buscar(c: Char, a: ArbolH): List[Bit] = a match {
      case Hoja(car, _) =>
        if (car == c) Nil
        else throw new IllegalArgumentException(s"Carácter $c no está en el árbol")

      case Nodo(izq, der, _, _) =>
        if (cars(izq).contains(c)) 0 :: buscar(c, izq)
        else if (cars(der).contains(c)) 1 :: buscar(c, der)
        else throw new IllegalArgumentException(s"Carácter $c no está en el árbol")
    }

    texto.flatMap(ch => buscar(ch, arbol))
  }


  // ---------------------------------------------------
  // Parte 4b: Codificar usando tabla de códigos
  // ---------------------------------------------------
  type TablaCodigos = List[(Char, List[Bit])]

  /** Devuelve el código en bits de un caracter según la tabla (currificada) */
  def codigoEnBits(tabla: TablaCodigos)(car: Char): List[Bit] = tabla match {
    case Nil => Nil
    case (c, bits) :: resto =>
      if (c == car) bits
      else codigoEnBits(resto)(car)
  }


  /** Mezcla tablas de códigos de subárbol izquierdo y derecho, agregando 0/1 como prefijos */
  def mezclarTablasDeCodigos(a: TablaCodigos, b: TablaCodigos): TablaCodigos = {
    val izqConPrefijo = a.map { case (c, bits) => (c, 0 :: bits) }
    val derConPrefijo = b.map { case (c, bits) => (c, 1 :: bits) }
    izqConPrefijo ::: derConPrefijo
  }


  /** Convierte un árbol en su tabla de códigos */
  def convertir(arbol: ArbolH): TablaCodigos = arbol match {
    case Hoja(c, _) => List((c, Nil))
    case Nodo(izq, der, _, _) =>
      mezclarTablasDeCodigos(convertir(izq), convertir(der))
  }


  /** Codificación rápida usando tabla (currificada) */
  def codificarRapido(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    val tabla = convertir(arbol)
    texto.flatMap(codigoEnBits(tabla))
  }

}

