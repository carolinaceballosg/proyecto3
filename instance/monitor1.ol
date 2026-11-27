// Prueba 1 del monitor: argumentos de new y de metodos.
// Esperado: 5 errores
//  - new Perro("Rex"): espera 2 argumentos y recibio 1
//  - new Perro(123, "tres"): el argumento 1 debe ser String y el 2 debe ser Int
//  - p2.saludar(): espera 1 argumento y recibio 0
//  - p2.saludar(99): el argumento 1 debe ser String
object Perro(val nombre: String, val edad: Int) {
  saludar(otro: String): String = "hola " + otro
}
method main {
  val p1: Perro = new Perro("Rex")
  val p2: Perro = new Perro(123, "tres")
  p2.saludar()
  p2.saludar(99)
}
