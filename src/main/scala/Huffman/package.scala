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
  case class Nodo (izq: ArbolH, der: ArbolH, cars: List[Char], peso:Int) extends ArbolH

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

   case arbol: Hoja => arbol.car::Nil

   case arbol: Nodo => cars(arbol.izq)++cars(arbol.der)++Nil
   }


  /*
    Crea un nodo usando dos árboles, sus letras y sus códigos
     */
  def hacerNodoArbolH (izq: ArbolH, der: ArbolH) = {
    Nodo(izq, der, cars(izq) ::: cars(der), peso(izq) + peso(der))
  }

  /*
  Recibe una lista de caracteres y un par de caracter y entero. Si el primer elemento de la lista es igual al caracter,
  suma 1 al entero. Devuelve el caracter y la suma total
   */
  def contar(cars: List[Char], counterList: (Char, Int)): List[(Char, Int)] = {
    if(cars.isEmpty) List(counterList)
    else if (cars.head == counterList._1 ) contar( cars.tail, (cars.head, counterList._2 + 1))
    else contar (cars.tail, counterList)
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

  def menorQue(a:Int, b:Int): Boolean = a < b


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
    if(frecs.isEmpty) listaHojas
    else{
      convertirHojas(frecs.tail, Hoja(frecs.head._1, frecs.head._2)::listaHojas)
    }
  }

  /*
  Reconocimiento de patrones para una lista de tuplas de pares y enteros no ordenadas.
  Si la lista no está vacía, las ordena y las convierte en hojas
   */
  def listaDeHojasOrdenadas(frecs: List[(Char, Int)]): List[Hoja] = frecs match{

    case Nil => Nil

    case x::xs => convertirHojas(ordenarListas(frecs), Nil)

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
  def combinar(arboles: List[ArbolH]): List[ArbolH] = arboles match{

    case Nil => Nil

    case x::Nil => arboles

    case x::xs::Nil => hacerNodoArbolH(x, xs)::Nil

    case x::xs::xss => hacerNodoArbolH(x, xs)::xss

  }

}