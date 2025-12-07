object Task1 extends App {
  
  trait Show[-A] {
    def show(a: A): String
  }

  sealed trait Cat {
    def name: String
  }
  case class VeryLittleCat(name: String) extends Cat
  case class LittleCat(name: String) extends Cat
  case class NormalCat(name: String) extends Cat
  case class BigCat(name: String) extends Cat
  case class VeryBigCat(name: String) extends Cat

  sealed trait Box[+A] {
    def value: A
  }
  case class BoxWith[+A](value: A) extends Box[A]
  case object EmptyBox extends Box[Nothing] {
    override def value: Nothing = throw new Exception("Empty box!")
  }

  object ShowInstance {
    implicit val catShow: Show[Cat] = new Show[Cat] {
      def show(cat: Cat): String = cat match {
        case VeryLittleCat(name) => s"очень маленький кот $name"
        case LittleCat(name) => s"маленький кот $name"
        case NormalCat(name) => s"кот $name"
        case BigCat(name) => s"большой кот $name"
        case VeryBigCat(name) => s"очень большой кот $name"
      }
    }

    implicit def boxShow[A](implicit showA: Show[A]): Show[Box[A]] = new Show[Box[A]] {
      def show(box: Box[A]): String = box match {
        case BoxWith(value) => showA.show(value) + " в коробке"
        case EmptyBox => "пустая коробка"
      }
    }
  }

  object ShowSyntax {
    implicit class ShowOps[A](val a: A) {
      def show(implicit show: Show[A]): String = show.show(a)
    }
  }


  import ShowInstance._
  import ShowSyntax._

  println("=== Задание 1: Тайп-класс Show ===")
  println()

  // 1.
  val veryLittleCat: Cat = VeryLittleCat("Мурзик")
  val littleCat: Cat = LittleCat("Барсик")
  val normalCat: Cat = NormalCat("Рыжик")
  val bigCat: Cat = BigCat("Том")
  val veryBigCat: Cat = VeryBigCat("Гарфилд")

  println("1. Демонстрация котов:")
  println(s"   - ${veryLittleCat.show}")
  println(s"   - ${littleCat.show}")
  println(s"   - ${normalCat.show}")
  println(s"   - ${bigCat.show}")
  println(s"   - ${veryBigCat.show}")

  // 2.
  println("\n2. Демонстрация котов в коробках:")
  val boxedNormalCat: Box[Cat] = BoxWith(normalCat)
  val boxedBigCat: Box[Cat] = BoxWith(bigCat)

  println(s"   - ${boxedNormalCat.show}")
  println(s"   - ${boxedBigCat.show}")
  println(s"   - ${EmptyBox.show}")

  // 3.
  println("\n3. Демонстрация контрвариантности Show[-A]:")
  val bigCatDirectly: BigCat = BigCat("Пушок")
  println(s"   BigCat напрямую: ${bigCatDirectly.show}")

  // 4.
  println("\n4. Дополнительные примеры:")
  val emptyBox: Box[Cat] = EmptyBox
  println(s"   Пустая коробка: ${emptyBox.show}")

  val doubleBox: Box[Box[Cat]] = BoxWith(BoxWith(normalCat))
  println(s"   Коробка в коробке: ${doubleBox.show}")

  println("\n=== Программа завершена ===")
}