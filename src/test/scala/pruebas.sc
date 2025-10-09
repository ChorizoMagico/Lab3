import Huffman._

// ---------- Árboles de prueba ----------
val hojaA = Hoja('a', 3)
val hojaB = Hoja('b', 2)
val hojaC = Hoja('c', 1)
val hojaEsp = Hoja(' ', 4)
val nodoAB = hacerNodoArbolH(hojaA, hojaB)
val nodoCEsp = hacerNodoArbolH(hojaC, hojaEsp)
val nodoFinal = hacerNodoArbolH(nodoAB, nodoCEsp)

// ============================================================
// CASOS DE PRUEBA
// ============================================================

// ---------- peso ----------
val peso1 = peso(hojaA)                         // 3
val peso2 = peso(nodoAB)                        // 5
val peso3 = peso(nodoCEsp)                      // 5
val peso4 = peso(nodoFinal)                     // 10
val peso5 = peso(Hoja('x', 0))                  // 0

// ---------- cars ----------
val cars1 = cars(hojaA)                         // List('a')
val cars2 = cars(nodoAB)                        // List('a','b')
val cars3 = cars(nodoCEsp)                      // List('c',' ')
val cars4 = cars(nodoFinal)                     // List('a','b','c',' ')
val cars5 = cars(Hoja('z', 9))                  // List('z')

// ---------- ocurrencias ----------
val oc1 = ocurrencias(List('a','a','a'))                   // List(('a',3))
val oc2 = ocurrencias(List('a','b','a','b','a'))           // ('a',3), ('b',2)
val oc3 = ocurrencias(List('a',' ','b',' ','a'))           // incluye espacio
val oc4 = ocurrencias(List())                              // vacío
val oc5 = ocurrencias("abcabc".toList)                     // ('a',2),('b',2),('c',2)

// ---------- listaDeHojasOrdenadas ----------
val lho1 = listaDeHojasOrdenadas(oc1)                      // una hoja ('a',3)
val lho2 = listaDeHojasOrdenadas(oc2)                      // hojas ordenadas por peso
val lho3 = listaDeHojasOrdenadas(oc3)
val lho4 = listaDeHojasOrdenadas(oc5)
val lho5 = listaDeHojasOrdenadas(List())                   // List()

// ---------- listaUnitaria ----------
val lu1 = listaUnitaria(List())                             // false
val lu2 = listaUnitaria(List(hojaA))                        // true
val lu3 = listaUnitaria(List(hojaA, hojaB))                 // false
val lu4 = listaUnitaria(List(hacerNodoArbolH(hojaA, hojaB)))// true
val lu5 = listaUnitaria(List(hojaA, hojaB, hojaC))          // false

// ---------- combinar ----------
val comb1 = combinar(List(hojaA, hojaB, hojaC))             // combina los dos primeros
val comb2 = combinar(List(hojaA, hojaB))                    // un único nodo
val comb3 = combinar(List(hojaA))                           // igual
val comb4 = combinar(List())                                // Nil
val comb5 = combinar(List(hojaA, hojaB, hojaC, hojaEsp))    // combina los dos primeros

// ---------- hastaQue ----------
val hasta1 = hastaQue(listaUnitaria, combinar)(List(hojaA)) // lista ya unitaria
val hasta2 = hastaQue(listaUnitaria, combinar)(List(hojaA, hojaB))
val hasta3 = hastaQue(listaUnitaria, combinar)(List(hojaA, hojaB, hojaC))
val hasta4 = hastaQue(listaUnitaria, combinar)(lho2)        // desde hojas de oc2
val hasta5 = hastaQue(listaUnitaria, combinar)(lho4)        // desde hojas de oc5

// ---------- crearArbolDeHuffman ----------
val arbol1 = crearArbolDeHuffman("a".toList)                // árbol con una sola hoja
val arbol2 = crearArbolDeHuffman("ab".toList)               // dos hojas
val arbol3 = crearArbolDeHuffman("aaabb".toList)            // pesos distintos
val arbol4 = crearArbolDeHuffman("a b a b a".toList)        // incluye espacio
val arbol5 = crearArbolDeHuffman("abcabcabcabc".toList)     // frecuencias iguales

// ---------- decodificar ----------
val ah = crearArbolDeHuffman("aaab".toList)
val codA = codificar(ah)(List('a'))
val codB = codificar(ah)(List('b'))
val seq = List('a','b','a')
val encodedSeq = codificar(ah)(seq)
val mensaje = "abaaba"
val ah2 = crearArbolDeHuffman(mensaje.toList)
val encodedMsg = codificar(ah2)(mensaje.toList)

val dec1 = decodificar(ah, codA)                            // List('a')
val dec2 = decodificar(ah, codB)                            // List('b')
val dec3 = decodificar(ah, encodedSeq)                 // List('a','b','a')
val decodedMsg = decodificar(ah2, encodedMsg)                // igual a mensaje.toList
val dec5 = decodificar(ah2, List())                          // List()

// ---------- codificar ----------
val cod1 = codificar(ah)(List('a'))
val cod2 = codificar(ah)(List('b'))
val cod3 = codificar(ah2)("abaaaba".toList)
val cod4 = codificar(ah2)("ab".toList)
val cod5 = codificar(ah2)(List())                            // List()

// ---------- codigoEnBits ----------
val tabla = convertir(ah)
val ah3 = crearArbolDeHuffman("aaabbc".toList)
val tabla3 = convertir(ah3)

val cbA = codigoEnBits(tabla)('a')
val cbB = codigoEnBits(tabla)('b')
val cbC = codigoEnBits(tabla3)('c')
val cbA3 = codigoEnBits(tabla3)('a')
val cbB3 = codigoEnBits(tabla3)('b')

// ---------- mezclarTablasDeCodigos ----------
val tabL: TablaCodigos = List(('x', List(0)), ('y', List(1, 0)))
val tabR: TablaCodigos = List(('z', List(1)))
val mez1 = mezclarTablasDeCodigos(tabL, tabR)
val mez2 = mezclarTablasDeCodigos(List(), tabR)
val mez3 = mezclarTablasDeCodigos(tabL, List())
val mez4 = mezclarTablasDeCodigos(List(('a', List())), List(('b', List())))
val mez5 = mezclarTablasDeCodigos(List(('p', List(0,1))), List(('q', List(1,1))))

// ---------- convertir ----------
val conv1 = convertir(ah)
val conv2 = convertir(ah2)
val conv3 = convertir(ah3)
val conv4 = convertir(arbol4)
val conv5 = convertir(arbol5)

// ---------- codificarRapido ----------
val cr1 = codificarRapido(ah)(List('a'))
val cr2 = codificarRapido(ah)(List('b'))
val cr3 = codificarRapido(ah2)("aba".toList)
val cr4 = codificarRapido(ah3)("abc".toList)
val cr5 = codificarRapido(arbol5)("abcabc".toList)


