// Лабораторна робота №1. Основи Scala: типи, методи, List, Array, Set
// Виконав: Бейзик Дмитро, група 51-291

import scala.util.Random

object Lab1 {

  def main(args: Array[String]): Unit = {
    section("1. Дані й методи")
    basics()

    section("2. Список чисел")
    numbers()

    section("3. Список рядків")
    subjects()

    section("4. Масив")
    arrays()

    section("5. Множини")
    sets()

    section("6. Граничні випадки")
    emptyCollections()
  }

  def section(title: String): Unit = println(s"\n=== $title ===")

  // ---------- методи ----------
  def sum(a: Int, b: Int): Int = a + b
  def maxOf(a: Int, b: Int): Int = if (a >= b) a else b
  def join(a: String, b: String): String = s"$a $b"

  def firstOrEmpty(list: List[String]): String =
    if (list.nonEmpty) list.head else "Empty"

  def basics(): Unit = {
    val count: Int = 42
    val pi: Double = 3.14159
    val ready: Boolean = true
    val text: String = "Scala"

    var counter = 0 // var можна переприсвоїти
    counter += 5
    // count = 1   // помилка: val не переприсвоюється

    val piFloat: Float = pi.toFloat
    println(s"Int: $count, Boolean: $ready, String: $text, counter: $counter")
    println(s"Double $pi -> Float $piFloat (${piFloat.getClass.getSimpleName})")
    println(s"sum(7, 8) = ${sum(7, 8)}")
    println(s"maxOf(3, 9) = ${maxOf(3, 9)}")
    println(s"join = ${join("Hello", "Scala")}")
  }

  def numbers(): Unit = {
    val nums: List[Int] = (1 to 20).toList

    print("for:     ")
    for (n <- nums) print(s"$n ")
    println()
    print("foreach: ")
    nums.foreach(n => print(s"$n "))
    println()
    println("mkString: " + nums.mkString(", "))

    val byFor = for (n <- nums if n % 2 == 0 && n > 5 && n < 15) yield n
    val byFilter = nums.filter(n => n % 2 == 0 && n > 5 && n < 15)
    println(s"for/yield: $byFor")
    println(s"filter:    $byFilter")
    println(s"Результати збігаються: ${byFor == byFilter}")
  }

  def subjects(): Unit = {
    val list = List("Scala", "Microeconomics", "Web")
    println(s"head: ${list.head}")
    println(s"tail: ${list.tail}")
    println(s"firstOrEmpty(list) = ${firstOrEmpty(list)}")
    println(s"firstOrEmpty(Nil)  = ${firstOrEmpty(Nil)}")
  }

  def arrays(): Unit = {
    var arr: Array[Int] = Array.fill(10)(Random.nextInt(100))
    println(s"Масив: ${arr.mkString(", ")}")
    println(s"min = ${arr.min}, max = ${arr.max}")

    arr +:= 20 // на початок
    arr :+= 30 // у кінець
    println(s"Після додавання: ${arr.mkString(", ")}")
    println(s"Довжина: ${arr.length}")

    val squares = Array.tabulate(5)(i => (i + 1) * (i + 1))
    println(s"tabulate: ${squares.mkString(", ")}")
  }

  def sets(): Unit = {
    val a = Set(1, 2, 3, 4, 5)
    val b = Set(4, 5, 6, 7, 8)

    println(s"Об'єднання: ${(a ++ b).toList.sorted}")
    println(s"Перетин:    ${(a intersect b).toList.sorted}")
    println(s"find 3:     ${a.find(_ == 3)}")
    println(s"find 9:     ${a.find(_ == 9)}")
    println(s"є кратне 3: ${a.exists(_ % 3 == 0)}")
  }

  def emptyCollections(): Unit = {
    val words = List.empty[String]
    val arr = Array.empty[Int]
    val set = Set.empty[Int]

    println(if (words.nonEmpty) s"head: ${words.head}" else "List порожній: head/tail недоступні")
    println(if (arr.nonEmpty) s"max: ${arr.max}" else "Array порожній: min/max недоступні")
    println(if (set.nonEmpty) s"min: ${set.min}" else "Set порожня: min/max недоступні")
  }
}
