// Prueba 2 del monitor (snippet 2): metodo asignado a una clase.
// Esperado: sin errores de tipo, y al ejecutarlo imprime: Cats meows
object Cat
Cat.talk = method() : String {
  print("Cats meows")
}
method main {
  val c: Cat = new Cat
  c.talk()
}
