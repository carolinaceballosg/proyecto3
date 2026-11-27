// Programa CON errores a proposito: argumentos, constructores, override, val e interpolacion.
// Cada linea marcada con ERROR deberia producir un mensaje (9 en total).

object Animal(val nombre: String) {
  sonido(): String = "..."
  comer(cantidad: Int): String = "$nombre come $cantidad"
}

object Perro extends Animal {
  override sonido(): String = "guau"
  override volar(): String = "no puedo"       // ERROR: ningun padre tiene volar
}

object Gato extends Animal {
  sonido(): String = "miau"                   // ERROR: falta override
}

method main {
  val p = new Perro("Rex")
  val g = new Gato("Michi", 3)                // ERROR: new Gato espera 1 argumento
  val h = new Perro(5)                        // ERROR: el argumento debe ser String
  println(p.comer("mucho"))                   // ERROR: comer espera Int
  p.comer(1, 2)                               // ERROR: comer espera 1 argumento
  val edad = 3
  edad = 4                                    // ERROR: edad es val
  println("Hola $noExiste")                   // ERROR: noExiste no esta declarada
  println("Suma: ${1 + true}")                // ERROR: no se puede sumar Int con Boolean
}
