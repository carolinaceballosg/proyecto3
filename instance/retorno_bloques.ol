// Prueba de la correccion del proyecto 3:
//  (a) el retorno de los metodos con cuerpo { ... } se compara con su tipo de retorno
//  (b) la cantidad de tipos genericos tambien se revisa cuando faltan los corchetes
// El valor de un bloque es su ultima sentencia. Si termina en print no se revisa (Snippet 2).
// Esperado: 7 errores (marcados con ERROR). Lo demas es valido.

object Animal
object Perro extends Animal
object Comida
object Caja[T](val contenido: T)

object Granja(val nombre: String, val edad: Int) {
  saludo(): String = {
    println("saludando")
    nombre                                  // valido: String
  }
  mascota(): Animal = {
    new Perro                               // valido: Perro es subtipo de Animal
  }
  anunciar(): String = {
    println("Granja " + nombre)             // valido: termina en print, no se revisa
  }
  anios(): String = {
    edad                                    // ERROR: edad es Int, no String
  }
  comida(): Animal = {
    new Comida                              // ERROR: Comida no es subtipo de Animal
  }
  etiqueta(): String = {
    if edad > 3 then "adulta" else 0        // ERROR: la rama else es Int
  }
  doble(): Int = {
    saludo()                                // ERROR: saludo devuelve String
  }
}

Granja.contar = method(): Int {
  edad                                      // valido: Int
}
Granja.nombreNumero = method(): Int {
  nombre                                    // ERROR: nombre es String, no Int
}

method main {
  val g = new Granja("La Esperanza", 5)
  val c1: Caja[Int] = new Caja[Int](1)      // valido
  val c2: Caja = new Caja[Int](2)           // ERROR: Caja espera 1 tipo generico, recibio 0
  val l: List[Int, String] = new List       // ERROR: List espera 1 tipo, recibio 2
  println(g.saludo())
}
