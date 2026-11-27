// Prueba 3 del monitor: genericos y varianza (Transformer[-In, +Out]).
// Esperado: 3 errores
//  - t1: Transformer[Dog, Food] no es subtipo de Transformer[Animal, DogFood]
//    (-In: Animal tendria que ser subtipo de Dog; +Out: Food tendria que ser subtipo de DogFood)
//  - t2: Transformer[Animal] tiene 1 tipo generico y Transformer pide 2
//  - t2: new Transformer[Animal, DogFood, Food] tiene 3 tipos genericos y Transformer pide 2
object Animal
object Dog extends Animal
object Food
object DogFood extends Food
object Transformer[-In, +Out]
method main {
  val t1: Transformer[Animal, DogFood] = new Transformer[Dog, Food]
  val t2: Transformer[Animal] = new Transformer[Animal, DogFood, Food]
}
