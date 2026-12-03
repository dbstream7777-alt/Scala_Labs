// Лабораторна робота №3. Трейти, оператори, фабрика об'єктів
// Виконав: Бейзик Дмитро, група 51-291

import scala.util.Random

class Address(private val _country: String, private val _city: String) {
  def country: String = _country
  def city: String = _city
  override def toString: String = s"$country, $city"
}

class Token(private var _amount: Int, private val _symb: String) {
  require(_amount >= 0, "Кількість токенів має бути невід'ємною")

  def amount: Int = _amount
  def symb: String = _symb

  // змінює поточний об'єкт
  def addAmount(value: Int): Unit = {
    require(value >= 0, "Сума поповнення має бути невід'ємною")
    _amount += value
  }

  // повертають новий Token, операнди не змінюються
  def +(other: Token): Token = {
    checkSymbol(other)
    new Token(amount + other.amount, symb)
  }

  def -(other: Token): Token = {
    checkSymbol(other)
    require(amount >= other.amount, s"Недостатньо токенів: $amount < ${other.amount}") // було ==
    new Token(amount - other.amount, symb)
  }

  private def checkSymbol(other: Token): Unit =
    require(symb == other.symb, s"Різні символи: $symb і ${other.symb}")

  override def toString: String = s"$amount $symb"
}

trait Trading {
  def sell(amount: Token): Unit
  def buy(amount: Token): Unit
}

class Human(private val _name: String, private val _age: Int, private var _balance: Token, private val _address: Address)
    extends Trading {

  require(_age >= 0, "Вік не може бути від'ємним")

  def name: String = _name
  def age: Int = _age
  def address: Address = _address
  def balance: Token = _balance

  // при винятку в + або - присвоєння не відбувається, баланс зберігається
  def deposit(value: Token): Unit = _balance = _balance + value
  def withdraw(value: Token): Unit = _balance = _balance - value

  override def buy(amount: Token): Unit = deposit(amount)
  override def sell(amount: Token): Unit = withdraw(amount)

  def show(): String = s"$name ($age), $address, balance: $balance"
}

class Student(name: String, age: Int, private val _group: String, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  private val _grade: Int = Random.nextInt(5) + 1

  def group: String = _group
  def grade: Int = _grade

  override def show(): String = s"  * ${super.show()}, group $group, grade $grade"
}

class Teacher(name: String, age: Int, private val _salary: Int, private val _limit: Int, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  require(_salary >= 0 && _limit >= 0, "Зарплата і ліміт мають бути невід'ємні")

  private var _students: List[Student] = Nil

  def salary: Int = _salary
  def limit: Int = _limit
  def students: List[Student] = _students
  def studentCount: Int = _students.size

  def addStudent(s: Student): Unit = {
    require(studentCount < limit, "Досягнуто ліміту студентів")
    _students = _students :+ s
  }

  override def show(): String =
    (s"Teacher ${super.show()}, salary $salary, students $studentCount/$limit" :: students.map(_.show()))
      .mkString("\n")
}

class DataList {
  private var _teachers: List[Teacher] = Nil

  def teachers: List[Teacher] = _teachers
  def addTeacher(t: Teacher): Unit = _teachers = _teachers :+ t
  def printAll(): Unit = teachers.foreach(t => println(t.show()))

  def findTeachers(count: Int): List[Teacher] = teachers.filter(_.studentCount > count)
  def sortByStudentCount(): List[Teacher] = teachers.sortBy(-_.studentCount)
}

// Абстрактна фабрика: створює сімейство пов'язаних об'єктів університету
trait UnivFactory {
  def createAddress(): Address
  def createToken(amount: Int): Token
  def createStudent(name: String, age: Int, group: String): Student
  def createTeacher(name: String, age: Int, salary: Int, limit: Int): Teacher
}

// Спільна реалізація, конкретна фабрика задає лише місто та символ токена
abstract class BaseFactory(city: String, symbol: String) extends UnivFactory {
  override def createAddress(): Address = new Address("Ukraine", city)
  override def createToken(amount: Int): Token = new Token(amount, symbol)

  override def createStudent(name: String, age: Int, group: String): Student =
    new Student(name, age, group, createToken(0), createAddress())

  override def createTeacher(name: String, age: Int, salary: Int, limit: Int): Teacher =
    new Teacher(name, age, salary, limit, createToken(0), createAddress())
}

class KhersonStateUniversityFactory extends BaseFactory("Kherson", "e-EDU")
class LvivUniversityFactory extends BaseFactory("Lviv", "L-EDU")

object Lab3 {

  // тіло не залежить від конкретної фабрики
  def createUniversityData(f: UnivFactory): DataList = {
    val students = List(
      f.createStudent("Oleh", 19, "51-291"),
      f.createStudent("Maksym", 20, "51-291"),
      f.createStudent("Nazar", 19, "51-292"),
      f.createStudent("Bohdan", 21, "51-292"),
      f.createStudent("Yaryna", 19, "51-291")
    )
    val serhii = f.createTeacher("Serhii", 42, 21000, 10)
    val taras = f.createTeacher("Taras", 50, 25000, 10)

    students.take(2).foreach(serhii.addStudent)
    students.drop(2).foreach(taras.addStudent)

    (serhii :: taras :: students).foreach(_.deposit(f.createToken(100)))

    val data = new DataList
    data.addTeacher(serhii)
    data.addTeacher(taras)
    data
  }

  def attempt(label: String)(action: => Unit): Unit =
    try { action; println(s"$label: OK") }
    catch { case e: IllegalArgumentException => println(s"$label: ${e.getMessage}") }

  def main(args: Array[String]): Unit = {
    val ksu = new KhersonStateUniversityFactory
    val lviv = new LvivUniversityFactory

    val ksuData = createUniversityData(ksu)
    val lvivData = createUniversityData(lviv)

    println("=== Kherson ===")
    ksuData.printAll()
    println("\n=== Lviv ===")
    lvivData.printAll()

    // 1. Операції Token
    println("\n=== Token ===")
    val a = ksu.createToken(100)
    val b = ksu.createToken(40)
    println(s"a + b = ${a + b}, a - b = ${a - b}, a = $a")
    a.addAmount(10)
    println(s"після a.addAmount(10): a = $a")
    println(s"списання всього балансу: ${ksu.createToken(100) - ksu.createToken(100)}")

    // 2. Операції та помилки
    println("\n=== Помилки ===")
    val h = ksuData.teachers.head
    h.buy(ksu.createToken(50))
    h.sell(ksu.createToken(40))
    println(s"100 + 50 - 40 = ${h.balance}")
    attempt("Token(-1)")(new Token(-1, "e-EDU"))
    attempt("addAmount(-5)")(a.addAmount(-5))
    attempt("Інший символ")(h.buy(lviv.createToken(10)))
    attempt("Списання 1000")(h.sell(ksu.createToken(1000)))
    println(s"Баланс після помилок: ${h.balance}")

    // 3. Поліморфізм Trading
    println("\n=== List[Trading] ===")
    val student = ksuData.teachers.head.students.head
    val traders: List[Trading] = List(student, h)
    traders.foreach(_.buy(ksu.createToken(5)))
    println(s"${student.name}: ${student.balance}, ${h.name}: ${h.balance}")

    // 5. Пошук і сортування для обох фабрик
    println("\n=== Пошук / сортування ===")
    for ((title, d) <- List("Kherson" -> ksuData, "Lviv" -> lvivData)) {
      val found = d.findTeachers(2).map(_.name).mkString(", ")
      val sorted = d.sortByStudentCount().map(t => s"${t.name}:${t.studentCount}").mkString(", ")
      println(s"$title -> findTeachers(2): $found; sort: $sorted")
    }

    // 6. Стан і посилання
    println("\n=== Посилання ===")
    val old = student.balance
    student.deposit(ksu.createToken(15))
    println(s"old = $old, новий balance = ${student.balance}, той самий об'єкт: ${old eq student.balance}")
  }
}
