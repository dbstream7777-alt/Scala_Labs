// Лабораторна робота №2. Класи, інкапсуляція, наслідування, списки об'єктів
// Виконав: Бейзик Дмитро, група 51-291

import scala.util.Random

class Address(private val _country: String, private val _city: String) {
  def country: String = _country
  def city: String = _city
  override def toString: String = s"$country, $city"
}

class Human(private val _name: String, private val _age: Int, private val _address: Address) {
  require(_age >= 0, "Вік не може бути від'ємним")

  def name: String = _name
  def age: Int = _age
  def address: Address = _address

  def show(): String = s"Name: $name | Age: $age | Address: $address"
}

class Student(name: String, age: Int, private val _group: String, address: Address)
    extends Human(name, age, address) {

  // оцінка генерується один раз при створенні
  private val _grade: Int = Random.nextInt(5) + 1

  def group: String = _group
  def grade: Int = _grade

  override def show(): String = s"[Student] ${super.show()} | Group: $group | Grade: $grade"
}

class Teacher(name: String, age: Int, private val _salary: Int, private val _limit: Int, address: Address)
    extends Human(name, age, address) {

  require(_salary >= 0, "Зарплата не може бути від'ємною")
  require(_limit >= 0, "Ліміт студентів не може бути від'ємним")

  private var _students: List[Student] = Nil

  def salary: Int = _salary
  def limit: Int = _limit
  def students: List[Student] = _students
  def studentCount: Int = _students.size

  def addStudent(s: Student): Unit = {
    require(studentCount < limit, s"$name: досягнуто ліміту студентів ($limit)")
    _students = _students :+ s
  }

  def studentsInfo: String =
    if (students.isEmpty) "  (немає студентів)"
    else students.map(s => s"  * ${s.name}, grade ${s.grade}").mkString("\n")

  override def show(): String =
    s"[Teacher] ${super.show()} | Salary: $salary | Students: $studentCount/$limit\n$studentsInfo"
}

class DataList {
  private var _teachers: List[Teacher] = Nil

  def teachers: List[Teacher] = _teachers
  def addTeacher(t: Teacher): Unit = _teachers = _teachers :+ t

  def printAll(): Unit = teachers.foreach(t => println(t.show()))

  // строга нерівність: більше ніж count
  def findTeachers(count: Int): List[Teacher] = teachers.filter(_.studentCount > count)

  def sortByStudentCount(): List[Teacher] = teachers.sortBy(-_.studentCount)

  def findTeachersByCity(city: String): List[Teacher] =
    teachers.filter(_.address.city.equalsIgnoreCase(city))
}

object Lab2 {

  def names(list: List[Teacher]): String =
    if (list.isEmpty) "-" else list.map(t => s"${t.name}(${t.studentCount})").mkString(", ")

  def main(args: Array[String]): Unit = {
    val kherson = new Address("Ukraine", "Kherson")
    val lviv = new Address("Ukraine", "Lviv")

    val students = List(
      new Student("Oleh", 19, "51-291", kherson),
      new Student("Maksym", 20, "51-291", kherson),
      new Student("Nazar", 19, "51-292", lviv),
      new Student("Bohdan", 21, "51-292", kherson),
      new Student("Yaryna", 19, "51-291", lviv),
      new Student("Sofiia", 20, "51-292", kherson)
    )

    // 1. Власний набір даних: 0, 2 і 4 студенти при лімітах 1, 2 і 5
    val olena = new Teacher("Olena", 35, 18000, 1, lviv)
    val serhii = new Teacher("Serhii", 42, 21000, 2, kherson)
    val taras = new Teacher("Taras", 50, 25000, 5, kherson)

    students.take(2).foreach(serhii.addStudent)
    students.drop(2).foreach(taras.addStudent)

    val data = new DataList
    List(olena, serhii, taras).foreach(data.addTeacher)

    println("=== Усі викладачі ===")
    data.printAll()

    // 2. Пошук і сортування
    println("\n=== Пошук і сортування ===")
    println(s"findTeachers(1): ${names(data.findTeachers(1))}")
    println(s"findTeachers(4): ${names(data.findTeachers(4))}")
    println(s"За спаданням:    ${names(data.sortByStudentCount())}")
    println(s"Початковий порядок: ${names(data.teachers)}")

    // 3. Пошук за містом
    println("\n=== Пошук за містом ===")
    println(s"Kherson: ${names(data.findTeachersByCity("Kherson"))}")
    println(s"Odesa:   ${names(data.findTeachersByCity("Odesa"))}")

    // 4. Поліморфізм: show викликається для фактичного класу
    println("\n=== List[Human] ===")
    val people: List[Human] = List(students.head, olena, students.last)
    people.foreach(p => println(p.show().takeWhile(_ != '\n')))

    // 5. Перевірки даних
    println("\n=== Перевірки ===")
    olena.addStudent(students.head)
    try olena.addStudent(students(1))
    catch { case e: IllegalArgumentException => println(s"Помилка: ${e.getMessage}") }
    println(s"У Olena залишилось студентів: ${olena.studentCount}")

    try new Student("Test", -1, "0", kherson)
    catch { case e: IllegalArgumentException => println(s"Помилка: ${e.getMessage}") }

    // 6. Порожні списки
    println("\n=== Порожній DataList ===")
    val empty = new DataList
    println(s"findTeachers(0): ${empty.findTeachers(0)}, sort: ${empty.sortByStudentCount()}")
  }
}
