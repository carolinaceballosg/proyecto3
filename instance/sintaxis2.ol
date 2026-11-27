// Prueba del PARSER con los casos que fallaban en la retroalimentacion del proyecto 2.
// El Checker no debe dar errores.

object Animal(val nombre: String) {
  val patas = 4
  saludar(): String = "hola"
}

object Dog extends Animal

object Hueso

object Caja[T](val contenido: T)

// Asignacion de metodo con nombre de clase (mayuscula)
Animal.hablar = method(): String {
  println("...")
}

// Asignacion de metodo sin cuerpo
Dog.correr = method(veces: Int): Int

method main {
  val d = new Dog("firulais")
  val p = new Hueso
  val lista: List[Hueso] = new List(new Hueso)
  val m = if 3 > 2 then 3 else 2
  d.hablar()
  new Hueso
  new Dog("rex").hablar()
  for (x in lista) println(x)
  val texto = "dijo \"hola\" y $m o ${ m + 1 }"
  val negate = 1
  val newton = 2
  val v = negate + newton
}
