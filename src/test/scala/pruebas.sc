import Huffman._

// Utilidad para mostrar resultados claramente
def show[A](name: String, value: A): Unit = println(s"$name = $value")

// ================================
// Datos base de ejemplo
// ================================
val texto1 = cadenaALista("La vida es dura")
val texto2 = List('a','a','a','a','a','a','a','a','a','a','a','a','a','a','a',
  'b','b','b','b','b','b','b','b',
  'c','c','c','c','c',
  'd','d','d',
  'e','e','e','e','e','e','e','e','e','e','e',
  'f','f','f','f',
  'g',
  'h','h')

// ================================
// Pruebas Parte 1
// ================================
val hojaX = Hoja('x', 3)
val nodoEj = Nodo(Hoja('a', 1), Hoja('b', 2), List('a','b'), 3)

show("peso(Hoja('x',3))", peso(hojaX))             // esperado: 3
show("peso(Nodo(...))", peso(nodoEj))              // esperado: 3
show("cars(Hoja('x',3))", cars(hojaX))             // esperado: List('x')
show("cars(Nodo(...))", cars(nodoEj))              // esperado: List('a','b')

// ================================
// Pruebas Parte 2
// ================================
// ocurrencias
val occ1 = ocurrencias(texto1); show("ocurrencias(texto1)", occ1)

// listaDeHojasOrdenadas
val hojas1 = listaDeHojasOrdenadas(occ1); show("listaDeHojasOrdenadas(texto1)", hojas1)

// listaUnitaria
show("listaUnitaria(List(hojaX))", listaUnitaria(List(hojaX)))      // true
show("listaUnitaria(List(hojaX, hojaX))", listaUnitaria(List(hojaX, hojaX))) // false

// combinar (sobre una lista ordenada por peso)
val hojasComb = List(Hoja('r',1), Hoja('u',1), Hoja('s',1), Hoja('e',1), Hoja('i',1), Hoja('v',1), Hoja('L',1), Hoja('d',2), Hoja(' ',3), Hoja('a',3))
val comb1 = combinar(hojasComb)
show("combinar(hojasComb).head.peso", peso(comb1.head))

// hastaQue + crearArbolDeHuffman
val arbol1 = crearArbolDeHuffman(texto1); show("arbol1", arbol1)
val arbol2 = crearArbolDeHuffman(texto2); show("arbol2", arbol2)

// ================================
// Pruebas Parte 3 (decodificar)
// ================================
// Para probar, primero necesitas codificar o conocer manualmente un código:
type Bit = Huffman.Bit
// Cuando implementes codificar/codificarRapido, prueba round-trip:
def roundTrip(arbol: ArbolH, msg: List[Char]): Boolean = {
  val bits = codificarRapido(arbol)(msg)
  val back = decodificar(arbol, bits)
  back == msg
}

val msgA = List('a')
val msgAB = List('b')
val msgHola = List('h','o','l','a')  // 'o','l' quizá no estén en tabla según texto; ajusta al texto usado

// show("roundTrip(arbol2, List('a'))", roundTrip(arbol2, msgA))
// show("roundTrip(arbol2, List('b'))", roundTrip(arbol2, msgAB))

// ================================
// Pruebas Parte 4a/4b (codificar)
// ================================
// Si ya implementaste convertir y codificarRapido:
val tabla2 = convertir(arbol2); show("tabla(arbol2)", tabla2)
val codA  = codificarRapido(arbol2)(List('a')); show("codificarRapido(a)", codA)
val codB  = codificarRapido(arbol2)(List('b')); show("codificarRapido(b)", codB)

// Decodifica para verificar
// show("decodificar arbol2 codA", decodificar(arbol2, codA))
// show("decodificar arbol2 codB", decodificar(arbol2, codB))

// ================================
// Asserts (opcional) para validar automáticamente
// Descomenta cuando implementes:
// ================================
// assert(peso(hojaX) == 3)
// assert(cars(hojaX) == List('x'))
// assert(listaUnitaria(List(hojaX)))
// assert(!listaUnitaria(Nil))
// assert(roundTrip(arbol2, List('a','a','b','c')))
