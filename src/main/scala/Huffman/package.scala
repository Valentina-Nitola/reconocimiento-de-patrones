package object Huffman {

  // ---------------------------
  // Tipos y estructura del árbol
  // ---------------------------
  abstract class ArbolH
  case class Nodo(izq: ArbolH, der: ArbolH, cars: List[Char], peso: Int) extends ArbolH
  case class Hoja(car: Char, peso: Int) extends ArbolH

  // ---------------------------
  // Parte 1: Funciones esenciales
  // ---------------------------

  /** Devuelve el peso total del árbol */
  def peso(arbol: ArbolH): Int = arbol match {
    // IMPLEMENTA usando pattern matching
    // case Hoja(_, p) => p
    // case Nodo(_, _, _, p) => p
  }

  /** Devuelve la lista de caracteres (en hojas) que codifica el árbol */
  def cars(arbol: ArbolH): List[Char] = arbol match {
    // IMPLEMENTA usando pattern matching
    // case Hoja(c, _) => List(c)
    // case Nodo(_, _, cs, _) => cs

  }

  /** Crea un nodo interno a partir de dos subárboles (ya te dan la fórmula) */
  def hacerNodoArbolH(izq: ArbolH, der: ArbolH): ArbolH =
    Nodo(izq, der, cars(izq) ::: cars(der), peso(izq) + peso(der))

  // -------------------------------------------------
  // Parte 2: Construyendo árboles de Huffman
  // -------------------------------------------------

  /** Convierte una cadena en lista de chars (tal cual el enunciado) */
  def cadenaALista(cad: String): List[Char] = cad.toList

  /** Cuenta ocurrencias de cada caracter */
  def ocurrencias(cs: List[Char]): List[(Char, Int)] = {
    // SUGERENCIA: agrupa por identidad y mapea a (char, tamaño del grupo), preserva orden estable si quieres
    // p. ej. cs.groupBy(identity).toList.map{ case (c, l) => (c, l.size) }.sortBy(_._1)  (el orden final lo controlas luego)
    ???
  }

  /** Crea lista de hojas ordenadas ascendentemente por frecuencia */
  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = {
    // SUGERENCIA: frecs.sortBy(_._2).map{ case (c, f) => Hoja(c, f) }
    ???
  }

  /** ¿La lista de árboles es unitaria? (exactamente 1) */
  def listaUnitaria(arboles: List[ArbolH]): Boolean = {
    // SUGERENCIA: arboles match { case _ :: Nil => true; case _ => false }
    ???
  }

  /** Combina los dos árboles de menor peso en uno y mantiene la lista ordenada */
  def combinar(arboles: List[ArbolH]): List[ArbolH] = {
    // SUGERENCIA (pattern matching sobre lista ordenada por peso):
    // case a :: b :: rest => (hacerNodoArbolH(a, b) :: rest).sortBy(peso)
    // case _ => arboles
    ???
  }

  /** Aplica mezclar repetidamente hasta que cond se cumpla */
  def hastaQue(
                cond: List[ArbolH] => Boolean,
                mezclar: List[ArbolH] => List[ArbolH]
              )(listaOrdenadaArboles: List[ArbolH]): List[ArbolH] = {
    // SUGERENCIA: if (cond(listaOrdenadaArboles)) listaOrdenadaArboles else hastaQue(cond, mezclar)(mezclar(listaOrdenadaArboles))
    ???
  }

  /** Construye el árbol de Huffman óptimo para el texto (una sola línea con funciones anteriores) */
  def crearArbolDeHuffman(cs: List[Char]): ArbolH = {
    // SUGERENCIA:
    // val hojas = listaDeHojasOrdenadas(ocurrencias(cs))
    // val listaFinal = hastaQue(listaUnitaria, combinar)(hojas)
    // listaFinal.head
    ???
  }

  // ---------------------------
  // Parte 3: Decodificación
  // ---------------------------
  type Bit = Int

  /** Decodifica una lista de bits usando el árbol dado */
  def decodificar(arbol: ArbolH, bits: List[Bit]): List[Char] = {
    // SUGERENCIA: recorrer bits bajando por Nodo(izq/der) hasta Hoja => acumulas char y reinicias en raíz
    // Usa funciones auxiliares y pattern matching
    ???
  }

  // ---------------------------------------------
  // Parte 4a: Codificar recorriendo el árbol
  // ---------------------------------------------
  /** Codifica un texto recorriendo el árbol (menos eficiente) */
  def codificar(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    // SUGERENCIA: para cada caracter, busca su camino (0 izq, 1 der) desde la raíz
    // Puedes escribir una auxiliar buscar(c, arbol): List[Bit]
    ???
  }

  // ---------------------------------------------------
  // Parte 4b: Codificar usando tabla de códigos
  // ---------------------------------------------------
  type TablaCodigos = List[(Char, List[Bit])]

  /** Devuelve el código en bits de un caracter según la tabla (currificada) */
  def codigoEnBits(tabla: TablaCodigos)(car: Char): List[Bit] = {
    // SUGERENCIA: tabla.collectFirst{ case (c, bs) if c == car => bs }.getOrElse(Nil)
    ???
  }

  /** Mezcla tablas de códigos de subárbol izquierdo y derecho, agregando 0/1 como prefijos */
  def mezclarTablasDeCodigos(a: TablaCodigos, b: TablaCodigos): TablaCodigos = {
    // SUGERENCIA: a.map{ case (c, bs) => (c, 0 :: bs) } ::: b.map{ case (c, bs) => (c, 1 :: bs) }
    ???
  }

  /** Convierte un árbol en su tabla de códigos */
  def convertir(arbol: ArbolH): TablaCodigos = {
    // SUGERENCIA (pattern matching):
    // case Hoja(c, _) => List((c, Nil))
    // case Nodo(l, r, _, _) => mezclarTablasDeCodigos(convertir(l), convertir(r))
    ???
  }

  /** Codificación rápida usando tabla (currificada) */
  def codificarRapido(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    // SUGERENCIA: val tabla = convertir(arbol); texto.flatMap(codigoEnBits(tabla))
    ???
  }
}

