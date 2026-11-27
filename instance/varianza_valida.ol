// Varianza CORRECTA: no debe dar errores de tipo.
object Animal
object Dog extends Animal
object Food
object DogFood extends Food
object Transformer[-In, +Out]
object Caja[T](val contenido: T)
method main {
  val t1: Transformer[Dog, Food] = new Transformer[Animal, DogFood]   // -In acepta Animal, +Out da DogFood
  val t2: Transformer[Animal, DogFood] = new Transformer[Animal, DogFood]
  val c1: Caja[Int] = new Caja[Int](5)
  val c2: Caja[Int] = new Caja(7)
}
