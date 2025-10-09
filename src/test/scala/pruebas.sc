import Huffman._

// Árbol A (peso 4) — códigos: m->0 ; n->10 ; o->11
val arbolA =
  hacerNodoArbolH(
    Hoja('m',2),
    hacerNodoArbolH(Hoja('n',1), Hoja('o',1))
  )

// Árbol B (peso 8) — códigos: x->00 ; y->01 ; z->1
val arbolB =
  hacerNodoArbolH(
    hacerNodoArbolH(Hoja('x',1), Hoja('y',2)),
    Hoja('z',5)
  )

// Texto con frecuencias únicas: a3, b2, c4, d5, e7 (total 21)
val textoUnico: List[Char] =
  List.fill(3)('a') ::: List.fill(2)('b') ::: List.fill(4)('c') :::
    List.fill(5)('d') ::: List.fill(7)('e')

// Aux: ordenar listas para comparar visualmente
def ord[A: Ordering](xs: List[A]) = xs.sorted

// Aux: condiciones para probar hastaQue sin colgarse con Nil
val condSiempre: List[Huffman.ArbolH] => Boolean = _ => true
val condVaciaOUnitaria: List[Huffman.ArbolH] => Boolean = xs => xs.isEmpty || listaUnitaria(xs)


// =======================================
// peso
// =======================================
// T1
val p1 = peso(Hoja('k',1)); println(p1) // esperado: 1
// T2
val p2 = peso(arbolA); println(p2) // esperado: 4
// T3
val p3 = peso(arbolB); println(p3) // esperado: 8
// T4
val p4 = peso(hacerNodoArbolH(arbolA, arbolB)); println(p4) // esperado: 12
// T5
val p5 = peso(crearArbolDeHuffman(textoUnico)); println(p5) // esperado: 21


// =======================================
// cars
// =======================================
// T1
val c1 = cars(Hoja('q',7)); println(c1) // esperado: List(q)
// T2
val c2 = ord(cars(arbolA)); println(c2) // esperado: List(m, n, o)
// T3
val c3 = ord(cars(arbolB)); println(c3) // esperado: List(x, y, z)
// T4
val c4 = ord(cars(hacerNodoArbolH(arbolA, Hoja('p',1)))); println(c4) // esperado: List(m, n, o, p)
// T5
val c5 = cars(crearArbolDeHuffman(textoUnico)).toSet; println(c5) // esperado: Set(a, b, c, d, e)

// =======================================
// hacerNodoArbolH
// =======================================
// T1:
val hna1 = hacerNodoArbolH(Hoja('a',1), Hoja('b',2))
println(hna1)  // esperado: Nodo(Hoja(a,1),Hoja(b,2),List(a,b),3)

// T2:
val hna2 = hacerNodoArbolH(Hoja('p',1), arbolA)
println( (peso(hna2), cars(hna2).toSet) )  // esperado: (5, Set(p, m, n, o))

// T3:
val hna3 = hacerNodoArbolH(arbolA, arbolB)
println( (peso(hna3), cars(hna3).toSet) )  // esperado: (12, HashSet(m, n, o, x, y, z))

// T4:
val hna4 = hacerNodoArbolH(
  Hoja('k',3),
  hacerNodoArbolH(Hoja('l',1), Hoja('m',1))
)
println(hna4)  // esperado: Nodo(Hoja(k,3),Nodo(Hoja(l,1),Hoja(m,1),List(l,m),2),List(k,l,m),5)

// T5:
val hna5a = hacerNodoArbolH(Hoja('a',1), Hoja('b',1))
val hna5b = hacerNodoArbolH(Hoja('b',1), Hoja('a',1))
println( (hna5a == hna5b, peso(hna5a), cars(hna5a), peso(hna5b), cars(hna5b)) )
// esperado: (false, 2, List(a, b), 2, List(b, a))


// =======================================
// cadenaALista
// =======================================
// T1
val cl1 = cadenaALista("")
println(cl1)   // esperado: List()

// T2
val cl2 = cadenaALista("A")
println(cl2)   // esperado: List(A)

// T3
val cl3 = cadenaALista("a b")
println(cl3)   // esperado: List(a,  , b)

// T4
val cl4 = cadenaALista("AbC")
println(cl4)   // esperado: List(A, b, C)

// T5
val cl5 = cadenaALista("Hola!")
println(cl5)   // esperado: List(H, o, l, a, !)


// =======================================
// ocurrencias
// =======================================
// T1
val oc1 = ocurrencias(Nil); println(oc1)           // esperado: List()
// T2
val oc2 = ord(ocurrencias("abba".toList)); println(oc2)     // esperado: List((a,2), (b,2))
// T3
val oc3 = ord(ocurrencias("xyz".toList)); println(oc3)      // esperado: List((x,1), (y,1), (z,1))
// T4
val oc4 = ord(ocurrencias("aabccccddeeeeeee".toList)); println(oc4) // esperado: List((a,2),(b,1),(c,4),(d,2),(e,7))
// T5
val oc5 = ocurrencias(List.fill(10)('w')); println(oc5)     // esperado: List((w,10))


// =======================================
// listaDeHojasOrdenadas
// =======================================
// T1
val lho1 = listaDeHojasOrdenadas(Nil); println(lho1)        // esperado: List()
// T2
val lho2 = listaDeHojasOrdenadas(List(('a',3),('b',1),('c',2))); println(lho2)
// esperado: List(Hoja(b,1), Hoja(c,2), Hoja(a,3))
// T3
val lho3 = listaDeHojasOrdenadas(ocurrencias("aabbbbcc".toList)); println(lho3)
// esperado: List(Hoja(c,2), Hoja(a,2), Hoja(b,4)) (los de peso 2 pueden permutar entre sí)
// T4
val lho4 = listaDeHojasOrdenadas(List(('x',5))); println(lho4) // esperado: List(Hoja(x,5))
// T5
val lho5 = listaDeHojasOrdenadas(ocurrencias(textoUnico)).map(peso); println(lho5)
// esperado: List(2, 3, 4, 5, 7)


// =======================================
// listaUnitaria
// =======================================
// T1
val lu1 = listaUnitaria(Nil); println(lu1)                   // esperado: false
// T2
val lu2 = listaUnitaria(List(Hoja('a',1))); println(lu2)     // esperado: true
// T3
val lu3 = listaUnitaria(List(Hoja('a',1), Hoja('b',1))); println(lu3) // esperado: false
// T4
val lu4 = listaUnitaria(List(arbolA)); println(lu4)          // esperado: true
// T5
val lu5 = listaUnitaria(List(arbolA, arbolB)); println(lu5)  // esperado: false


// =======================================
// combinar  (entrada asumida ordenada por peso)
// =======================================
// T1
val cb1 = combinar(Nil); println(cb1) // esperado: List()
// T2
val cb2 = combinar(List(Hoja('a',1))); println(cb2) // esperado: List(Hoja(a,1))
// T3
val cb3 = combinar(List(Hoja('a',1), Hoja('b',2))); println(cb3)
// esperado: List(Nodo(Hoja(a,1),Hoja(b,2),List(a,b),3))
// T4
val cb4 = combinar(List(Hoja('a',1), Hoja('b',2), Hoja('c',5))); println(cb4)
// esperado: List(Nodo(Hoja(a,1),Hoja(b,2),List(a, b),3), Hoja(c,5))
// T5
val cb5 = combinar(List(Hoja('u',2), Hoja('v',3), Hoja('w',4), Hoja('x',10))); println(cb5)
// esperado: List(Hoja(w,4), Nodo(Hoja(u,2),Hoja(v,3),List(u, v),5), Hoja(x,10))


// =======================================
// hastaQue (cond = listaUnitaria, mezclar = combinar)
// =======================================

// T1
val hq1 = hastaQue(condVaciaOUnitaria, combinar)(Nil)
println(hq1) // esperado: List()

// T2
val hq2 = hastaQue(listaUnitaria, combinar)(List(Hoja('r',1)))
println(hq2) // esperado: List(Hoja(r,1))

// T3
val hq3 = hastaQue(listaUnitaria, combinar)(List(Hoja('a',1), Hoja('b',2)))
println(hq3) // esperado: List(Nodo(Hoja(a,1),Hoja(b,2),...,3))

// T4
val tmp4 = hastaQue(listaUnitaria, combinar)(List(Hoja('u',2), Hoja('v',3), Hoja('w',4)))
val hq4  = if (tmp4.nonEmpty) (peso(tmp4.head), cars(tmp4.head).toSet) else ("ERROR", tmp4)
println(hq4) // esperado: (9, Set(u, v, w))

// T5
val tmp5 = hastaQue(listaUnitaria, combinar)(listaDeHojasOrdenadas(ocurrencias(textoUnico)))
val hq5  = if (tmp5.nonEmpty) (peso(tmp5.head), cars(tmp5.head).toSet) else ("ERROR", tmp5)
println(hq5) // esperado: (21, Set(a, b, c, d, e))


// =======================================
// crearArbolDeHuffman
// =======================================
// T1
val caf1 = crearArbolDeHuffman(List('s')); println(caf1)     // esperado: Hoja(s,1)
// T2
val a2 = crearArbolDeHuffman("abbcccdddd".toList); println((peso(a2), cars(a2).toSet))
// esperado: (10, Set(a,b,c,d))
// T3
val a3 = crearArbolDeHuffman(textoUnico); println((peso(a3), cars(a3).toSet))
// esperado: (21, Set(a,b,c,d,e))
// T4
val a4 = crearArbolDeHuffman("zzzzzz".toList); println((peso(a4), cars(a4)))
// esperado: (6, List(z))
// T5
val a5 = crearArbolDeHuffman("abcabc".toList); println((peso(a5), cars(a5).toSet))
// esperado: (6, Set(a, b, c))


// =======================================
// decodificar
// =======================================
// T1
val de1 = decodificar(arbolA, Nil); println(de1) // esperado: List()
// T2
val de2 = decodificar(arbolA, List(0)); println(de2) // esperado: List(m)
// T3
val de3 = decodificar(arbolA, List(1,0, 1,1)); println(de3) // esperado: List(n, o)
// T4
val de4 = decodificar(arbolB, List(0,0, 0,1, 1)); println(de4) // esperado: List(x, y, z)
// T5
val de5 = decodificar(arbolB, List(1, 0,0, 1, 0,1)); println(de5) // esperado: List(z, x, z, y)


// =======================================
// codificar
// =======================================
// T1
val co1 = codificar(arbolA)(Nil); println(co1) // esperado: List()
// T2
val co2 = codificar(arbolA)(List('m')); println(co2) // esperado: List(0)
// T3
val co3 = codificar(arbolA)(List('n','o')); println(co3) // esperado: List(1,0, 1,1)
// T4
val co4 = codificar(arbolB)(List('x','y','z')); println(co4) // esperado: List(0,0, 0,1, 1)
// T5
val co5 = codificar(arbolB)(List('z','x','z','y')); println(co5) // esperado: List(1, 0,0, 1, 0,1)


// =======================================
// codigoEnBits
// =======================================
val tablaA  = convertir(arbolA)  // m->0, n->10, o->11
val tablaB  = convertir(arbolB)  // x->00, y->01, z->1
// T1
val ceb1 = codigoEnBits(tablaA)('m'); println(ceb1)          // esperado: List(0)
// T2
val ceb2 = codigoEnBits(tablaA)('o'); println(ceb2)          // esperado: List(1,1)
// T3
val ceb3 = codigoEnBits(tablaB)('x'); println(ceb3)          // esperado: List(0,0)
// T4
val ceb4 = codigoEnBits(tablaB)('z'); println(ceb4)          // esperado: List(1)
// T5
val ceb5 = List('m','n','o').map(codigoEnBits(tablaA)); println(ceb5)
// esperado: List(List(0), List(1,0), List(1,1))

// =======================================
// mezclarTablasDeCodigos
// =======================================
// T1
val mtc1 = mezclarTablasDeCodigos(List(('a',Nil)), List(('b',Nil))).toSet; println(mtc1)
// esperado: Set((a,List(0)), (b,List(1)))
// T2
val mtc2 = mezclarTablasDeCodigos(convertir(Hoja('r',9)), convertir(Hoja('s',1))).toSet; println(mtc2)
// esperado: Set((r,List(0)), (s,List(1)))
// T3
val izq = List(('u',List(1)),('v',List(0,1)))
val der = List(('w',List(0)))
val mtc3 = mezclarTablasDeCodigos(izq, der); println(mtc3)
// esperado: List((u,List(0,1)), (v,List(0,0,1)), (w,List(1,0)))
// T4
val mtc4 = mezclarTablasDeCodigos(Nil, List(('k',List(1)))); println(mtc4)
// esperado: List((k,List(1,1)))
// T5
val mtc5 = mezclarTablasDeCodigos(List(('k',List(0))), Nil); println(mtc5)
// esperado: List((k,List(0,0)))


// =======================================
// convertir
// =======================================
// T1
val conv1 = convertir(Hoja('t',3)); println(conv1) // esperado: List((t,List()))
// T2
val conv2 = convertir(arbolA).toSet; println(conv2)
// esperado: Set((m,List(0)), (n,List(1,0)), (o,List(1,1)))
// T3
val conv3 = convertir(arbolB).toSet; println(conv3)
// esperado: Set((x,List(0,0)), (y,List(0,1)), (z,List(1)))
// T4
val conv4 = convertir(hacerNodoArbolH(arbolA, arbolB)).toMap.keys.toSet; println(conv4)
// esperado: Set(x, n, y, m, o, z)
// T5
val conv5 = convertir(hacerNodoArbolH(Hoja('α',1), Hoja('β',2))).toSet; println(conv5)
// esperado: Set((α,List(0)), (β,List(1)))


// =======================================
// codificarRapido
// =======================================
// T1
val cr1 = codificarRapido(arbolA)(Nil); println(cr1)         // esperado: List()
// T2
val cr2 = codificarRapido(arbolA)(List('m','n','o')); println(cr2)
// esperado: List(0, 1,0, 1,1)
// T3
val cr3 = codificarRapido(arbolB)(List('z','y','x')); println(cr3)
// esperado: List(1, 0,1, 0,0)
// T4
val cr4 = codificarRapido(arbolB)(List('x','x','x')); println(cr4)
// esperado: List(0,0, 0,0, 0,0)
// T5
val cr5 = (codificarRapido(arbolA)(List('m')) == codificar(arbolA)(List('m'))); println(cr5)
// esperado: true

