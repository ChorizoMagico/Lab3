package object Huffman {

  /*
   *Clase padre, árbol de Huffman. Es un árbol que tiene la suma de los códigos de cada letra,
   * y a medida que va bajando va descomponiendo la suma en sus sumandos, los cuales cada uno corresponde
   * a  una letra. Consiste de hojas (una letra y su código) y nodos (dos hojas y la suma de sus dos códigos)
   * De ahora en adelante, letra = carácter, código/suma de los códigos = peso
   */
  abstract class ArbolH

  /*
   *  Dos hojas, la suma de sus dos códigos y una lista con las dos letras
   * @param izq hoja de la izquierda (árbol de huffman porque es recursivo)
   * @param der hoja de la derecha ( ""  "")
   * @param cars Lista de letras de ambas hojas
   * @param peso Suma de los dos códigos
   */
  case class Nodo(izq: ArbolH, der: ArbolH, cars: List[Char], peso: Int) extends ArbolH

  /*
   * Una letra y su códigp
   * @param car la letra
   * @param peso el código
   */
  case class Hoja(car: Char, peso: Int) extends ArbolH

  /*
   * Devuelve el código de un árbol de huffman. Lo retorna directamente si es una hoja
   * O se llama de nuevo para las dos hojas si es un nodo
   * @param arbol el árbol de huffman
   * @return la suma de los códigos del árbol de huffman
   */
  def peso(arbol: ArbolH): Int = arbol match {

    case arbol: Hoja => arbol.peso

    case arbol: Nodo => peso(arbol.izq) + peso(arbol.der)

  }

  /*
  Devuelve las letras del árbol de huffman. Retorna la letra directamente si es una hoja,
  o la concatenación de los dos códigos si es un nodo
   */

  def cars(arbol: ArbolH): List[Char] = arbol match {

    case arbol: Hoja => arbol.car :: Nil

    case arbol: Nodo => cars(arbol.izq) ++ cars(arbol.der) ++ Nil
  }


  /*
    Crea un nodo usando dos árboles, sus letras y sus códigos
     */
  def hacerNodoArbolH(izq: ArbolH, der: ArbolH) = {
    Nodo(izq, der, cars(izq) ::: cars(der), peso(izq) + peso(der))
  }

  /*
  Recibe una lista de caracteres y un par de caracter y entero. Si el primer elemento de la lista es igual al caracter,
  suma 1 al entero. Devuelve el caracter y la suma total
   */
  def contar(cars: List[Char], counterList: (Char, Int)): List[(Char, Int)] = {
    if (cars.isEmpty) List(counterList)
    else if (cars.head == counterList._1) contar(cars.tail, (cars.head, counterList._2 + 1))
    else contar(cars.tail, counterList)
  }

  /*
  Recibe una lista y un caracter y devuelve un booleano. Si el caracter aparece en la lista, devuelve true. Si no, false
   */
  def contiene(lista: List[Char], c: Char): Boolean = {
    if (lista.isEmpty) false
    else if (lista.head == c) true
    else contiene(lista.tail, c)
  }

  /*
  Reconocimiento de patrones (switch) que recibe una lista de caracteres y devuelve una lista con cada caracter y cuántas veces aparece.
  Si la lista está vacía devuelve vacío. Si el caracter no está repetido, lo cuenta y llama de nuevo a la función con la lista con un caracter menos.
  Si el caracter está repetido, lo ignora
   */
  def ocurrencias(cars: List[Char]): List[(Char, Int)] = {
    def aux(restantes: List[Char], procesados: List[Char]): List[(Char, Int)] = restantes match {
      case Nil => Nil
      case x :: xs =>
        if (contiene(procesados, x))
          aux(xs, procesados)
        else
          contar(cars, (x, 0)) ++ aux(xs, x :: procesados)
    }

    aux(cars, Nil)
  }

  type AlgoritmoOrd[T] = List[T] => (List[T], Int)
  type Comparador[T] = (T, T) => Boolean


  def insert[T](e: T, l: List[T], comp: Comparador[T]): (List[T], Int) = {

    def ordenar(e: T, l: List[T], comp: Comparador[T], counter: Int, prevList: List[T]): (List[T], Int) = {

      /*Recorre una lista, disminuyendo su tamaño de uno en uno y crea una lista en principio vacía que se la va
      * aumentando la lista recorrida. De esta manera, se forma la lista completa. Cuando la comparación indicada es verdad, se concatena el elemento
      * en ese espacio entre dos números, en donde la comparación es verdad y su posición es correcta.
      * T odo esto asumiendo que la lista original está correctamenta ordenada como dice el pdf
      * */

      if (l.isEmpty) {
        (prevList ++ (e :: l), counter + 1) // Caso base, si la lista a ordenar está vacía se le concatena el elemento que se quiere concatenar :p + la lista que va atrás del elemento (y se suma 1 al contador)
      } else {

        if (comp(e, l.head)) {
          (prevList ++ (e :: l), counter + 1) // Si la lista no está vacía y la comparación es verdad, se concatena el elemento atrás de lo que falte de lista y al frente de la lista ya recorrida
        } else {
          ordenar(e, l.tail, comp, counter + 1, prevList ++ List(l.head)) //Sino, sigue recorriendo la lista, quitándole un elemento a la original y poniéndole a la de atrás
        }

      }
    }

    ordenar(e, l, comp, 0, List()) //Se llama a la función con un elemento e cualquiera que se va a insertar en la lista ya ordenada l, con un comparador cualquiera comp, con un contador en 0 y una lista vacía que tendrá la lista de atrás hasta e
  }

  def insertionSort[T](comp: Comparador[T]): AlgoritmoOrd[T] = {

    //Generaliza el metodo anterior pero ahora para organizar una lista cualquiera desorganizada (usando insert)

    def AlgoritmoOrd(l: List[T]): (List[T], Int) = {
      //Crea una nueva lista vacía, a esta lista le va insertando poco a poco los elementos de la lista original (remaining list) en orden (es decir, usando insert())

      def ordenar(newList: List[T], remainingList: List[T], counter: Int): (List[T], Int) = {
        if (remainingList.isEmpty) (newList, counter + 1) // Caso base, si la lista está vacía, devuelve la lista construida más el contador
        else {
          val workingList = insert(remainingList.head, newList, comp) //Sino, inserta la cabeza de la lista original en una nueva lista (en su posición correcta gracias a insert(), en principio vacía

          ordenar(workingList._1, remainingList.tail, counter + workingList._2) //Ahora avanza en la lista original (le quita uno), y llama de nuevo a la función con: la nueva lista que se está ordenando (y que lleva un elemento más que antes), lo que falta de la lista original y el contador acumulado
        }
      }

      ordenar(List(), l, 0) //Se llama a la función con una lista vacía como nueva lista y la lista indicada como lista original
    }

    AlgoritmoOrd

  }

  /*
  Implementa el algoritmo de ordenamiento insertionSort para listas de tuplas de char y entero
   */
  def ordenarListas(l: List[(Char, Int)]): List[(Char, Int)] = {
    // Comparador: devuelve true si la frecuencia del primero es menor que la del segundo
    val compTuplas: Comparador[(Char, Int)] = (a, b) => a._2 < b._2

    // Obtiene el algoritmo de ordenamiento usando el comparador
    val algoritmo = insertionSort(compTuplas)

    // Ejecuta el algoritmo sobre la lista `l`
    val (listaOrdenada, _) = algoritmo(l)

    // Devuelve solo la lista ordenada (ignoramos el contador)
    listaOrdenada
  }

  /*
  Recibe una lista de tuplas de char y enteros, toma el primero y lo convierte en una hoja, añade esta hoja a una
  lista de hojas. Se llama de nuevo pero con un elemento menos en la lista. Finalmente, retorna la lista de hojas
  acumulada
   */
  def convertirHojas(frecs: List[(Char, Int)], listaHojas: List[Hoja]): List[Hoja] = {
    if (frecs.isEmpty) listaHojas.reverse
    else {
      convertirHojas(frecs.tail, Hoja(frecs.head._1, frecs.head._2) :: listaHojas)
    }
  }

  /*
  Reconocimiento de patrones para una lista de tuplas de pares y enteros no ordenadas.
  Si la lista no está vacía, las ordena y las convierte en hojas
   */
  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = frecs match {

    case Nil => Nil

    case x :: xs => convertirHojas(ordenarListas(frecs), Nil)

  }

  /*
  Recibe una lista de árboles de huffman. Devuelve true si la lista solo tiene un elemento concatenado a la lista vacía,
  false si no
   */
  def listaUnitaria(arboles: List[ArbolH]): Boolean = arboles match {
    case x :: Nil => true
    case x => false
  }

  /*
  Toma los dos primeros árboles de una lista y los combina. Si la lista está vacía, devuelve la lista vacía.
  Si solo hay un árbol, devuelve la lista así como estaba
   */
  def combinar(arboles: List[ArbolH]): List[ArbolH] = arboles match {

    case Nil => Nil

    case x :: Nil => arboles

    case x :: xs :: Nil => hacerNodoArbolH(x, xs) :: Nil

    case x :: xs :: xss => hacerNodoArbolH(x, xs) :: xss

  }

  /*
  Función con reconocimiento de patrones y curryficada que recibe una función cond que verifica una condición
  en una lista y devuelve un booleano, una función mezclar que reordena una lista y una lista de árboles de huffman,
  y devuelve la lista de arboles de huffman luego de mezclarla hasta que cumpla la condición.
  Hace reconocimiento de patrones con la lista. Si cumple la condición, la devuelve. Si no, la mezcla y vuelve
  a llamar a la función principal hastaQue, pero ahora con la lista mezclada.
   */
  def hastaQue(cond: List[ArbolH] => Boolean, mezclar: List[ArbolH] => List[ArbolH])
              (listaOrdenadaArboles: List[ArbolH]): List[ArbolH] = listaOrdenadaArboles match{

    case lista if cond(lista) => lista
    case lista => hastaQue(cond, mezclar)(mezclar(lista))

  }

  /*
  Recibe una lista de carácteres. Cuenta cuántas veces se repiten, los conviertes en hojas, va sumando las hojas de dos en dos
  y se detiene cuando solo queda una hoja, es decir, un único árbol. Devuelve ese árbol
   */
  def crearArbolDeHuffman(cars: List[Char]): ArbolH = {
    hastaQue(listaUnitaria, combinar) (listaDeHojasOrdenadas(ocurrencias(cars))).head
  }

  // Decodificando!!!

  type Bit = Int


  /*
  Recibe un árbol y una lista de unos (1) y ceros (0), es decir, bits. Devuelve la lista de carácteres
  que corresponde al decodificar el mensaje de los unos y ceros usando el árbol. Utiliza reconocimiento de patrones
  y una función auxiliar. Si el árbol es una hoja, concatena la letra de esa hoja a una llamada a la función
  desde el principio del árbol. Si el árbol es un nodo, revisa si hay un 0 o un 1 en la lista de bits. Si hay un
  0, tira por la izquierda y le resta un elemento a la lista de bits. Si es un 1, tira por la derecha.
  Cuando se acabe la lista de bits, devuelve la lista vacía.
   */
  def decodificar(arbol: ArbolH, bits: List[Bit]): List[Char] = {
    def decAux(actual: ArbolH, resto: List[Bit]): List[Char] = (actual, resto) match {
      case (actual: Hoja, xs) => actual.car :: decAux(arbol, xs)
      case (actual: Nodo, 0 :: xs) => decAux(actual.izq, xs)
      case (actual: Nodo, 1 :: xs) => decAux(actual.der, xs)
      case (_, Nil) => Nil
    }

    decAux(arbol, bits)
  }

  // Codificando!!!

/*
Recibe un árbol y un texto, devuelve una lista con el texto codificado en unos y ceros.
  La función se vale de una función auxiliar contieneChar. Esta recibe un árbol y un char. Si el árbol es una hoja
  y esta hoja tiene como letra el mismo char, devuelve true. Sino, devuelve false. Si el árbol es un nodo,
  verifica (llamándose de nuevo) si el árbo de la izquierda tiene como símbolo el mismo char o si el árbol
  de la derecha lo tiene. Devuelve true si uno de los dos lo tiene.

  Con esta función auxiliar se crea la función principal codificarChar. Esta recibe un árbol y un char.
  Realiza reconocimiento de patrones, en donde si el árbol es una hoja y esta hoja tiene como símbolo el mismo char,
  devuelve la lista vacía. Sino, devuelve un error (esto no debería ocurrir porque todos los mensajes se supone
  que son codificables). Si el árbol es un nodo y el char se encuentra en el árbol izquierdo del nodo, concatena
  un 0 y se llama de nuevo con el árbol izquierdo. Sino, hace lo mismo con el árbol derecho pero concatena un 1.
  Si ninguno de los dos se cumple, devuelve un error, pero esto no debería ocurrir.

  Finalmente, se hace un flatMap para aplicar esta función a cada elemento char de la lista texto y concatenar
  todas las sublistas resultantes.
 */
  def codificar(arbol: ArbolH)(texto: List[Char]): List[Bit] = {

    def codificarChar(arbol: ArbolH, c: Char): List[Bit] = arbol match {
      case Hoja(car, _) =>
        if (car == c) Nil
        else throw new IllegalArgumentException(s"Carácter no encontrado en el árbol de Huffman")

      case Nodo(izq, der, _, _) =>
        if (contieneChar(izq, c)) 0 :: codificarChar(izq, c)
        else if (contieneChar(der, c)) 1 :: codificarChar(der, c)
        else throw new IllegalArgumentException(s"Carácter no encontrado en el árbol de Huffman")
    }

    def contieneChar(arbol: ArbolH, c: Char): Boolean = arbol match {
      case Hoja(car, _) => car == c
      case Nodo(izq, der, _, _) => contieneChar(izq, c) || contieneChar(der, c)
    }

    texto.flatMap(c => codificarChar(arbol, c))
  }

  type TablaCodigos = List[(Char, List[Bit])]

  /*
  Recibe una tabla de códigos, consistente en pares de char y su código en bits, y un char. Devuelve
  el código correspondiente a ese char.

  Hace reconocimiento de patrones en una función auxiliar buscarCodigo. Si la tabla es una lista vacía,
  devuelve un error (esto no debería pasar). Si el primer elemento de la tabla es el char buscado, devuelve su código
  (segunda posición de ese primer elemento de la tabla). Sino, llama de nuevo a la función auxiliar pero
  con un elemento menos en la tabla
   */
  def codigoEnBits(tabla: TablaCodigos)(car: Char): List[Bit] = {

    def buscarCodigo(tabla: TablaCodigos)(car: Char): List[Bit] = (tabla, car) match{

      case (Nil, _) => throw new IllegalArgumentException(s"Código no encontrado para el carácter")

      case (x::xs, _) => {
        if(x._1 == car) x._2
        else buscarCodigo(xs)(car)
      }
    }

    buscarCodigo(tabla)(car)
  }

  /*
  Recibe dos tablas de códigos y las combina en una. Hace reconocimiento de patrones en los casos
  en que una tabla esté vacía. Si las dos son no vacías, le pone 0's a las listas de
   los bits de los pares de la tabla de la izquierda y 1's a los de la derecha. Lueog, concatena estas dos
  tablas y las retorna en una sola.
   */

  def mezclarTablasDeCodigos(a: TablaCodigos, b: TablaCodigos): TablaCodigos = (a,b) match {

    case (Nil, Nil) => Nil

    case (Nil, x) => x

    case (y, Nil) => y

    case (x, y) => {
      val izquierda = a.map { case (car, bits) => (car, 0 :: bits) }

      val derecha = b.map { case (car, bits) => (car, 1 :: bits) }

      izquierda ::: derecha
    }
  }

/*
Recibe un árbol y devuelve su equivalente en tabla de códigos. El reconocimiento de patrones es el siguiente:
  si es una hoja, devuelve la tabla (símbolo de la hoja, lista vacía (porque no se ha hecho un recorrido)).
  Si es un nodo, se llama a sí mismo con los árboles de la izquierda y derecha
  y usa la función mezclarTablasDeCodigos para unirlos en una sola tabla
 */
  def convertir(arbol: ArbolH): TablaCodigos = arbol match {
    case Hoja(car, _) => List((car, Nil))
    case Nodo(izq, der, _, _) =>
      mezclarTablasDeCodigos(convertir(izq), convertir(der))
  }

/*
Recibe un árbol y una lista de chars, devuelve la lista codificada en bits.
Primero, convierte el árbol en tabla de códigos. Luego, para cada char en la lista, busca su equivalencia
en la tabla, y concatena todas las sublistas en una lista de bits que es la que devolverá
 */
  def codificarRapido(arbol: ArbolH)(texto: List[Char]): List[Bit] = {
    val tabla = convertir(arbol)
    texto.flatMap(c => codigoEnBits(tabla)(c))
  }
}