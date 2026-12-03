// Лабораторна робота №5. Моделювання освітнього процесу та токеноміки університету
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
  def copy: Token = new Token(amount, symb)

  def addAmount(value: Int): Unit = {
    require(value >= 0, "Сума поповнення має бути невід'ємною")
    _amount = Math.addExact(_amount, value)
  }

  def +(other: Token): Token = {
    require(symb == other.symb, "Символи токенів мають збігатися")
    new Token(Math.addExact(amount, other.amount), symb)
  }

  def -(other: Token): Token = {
    require(symb == other.symb, "Символи токенів мають збігатися")
    require(amount >= other.amount, "Недостатньо токенів")
    new Token(amount - other.amount, symb)
  }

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
  def balance: Token = _balance.copy

  def deposit(value: Token): Unit = _balance = _balance + value
  def withdraw(value: Token): Unit = _balance = _balance - value

  override def buy(amount: Token): Unit = deposit(amount)
  override def sell(amount: Token): Unit = withdraw(amount)

  def show(): String = s"$name ($age), $address, balance $balance"
}

class Student(name: String, age: Int, private val _group: String, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  private var _grade: Int = 0
  private var _scholarship: Int = 0

  def group: String = _group
  def grade: Int = _grade
  def scholarship: Int = _scholarship

  def setGrade(value: Int): Unit = {
    require(value >= 1 && value <= 5, "Оцінка має бути від 1 до 5")
    _grade = value
  }

  def setScholarship(value: Int): Unit = {
    require(value >= 0, "Стипендія не може бути від'ємною")
    _scholarship = value
  }

  def row: String = f"$name%-8s grade $grade  scholarship $scholarship%4d  balance $balance"
}

class Course(private val _title: String, private val _price: Token, private val _start: Int, private val _end: Int) {
  require(_start >= 1 && _start <= _end, "Некоректний період курсу")

  private var _students: List[Student] = Nil

  def title: String = _title
  def price: Token = _price
  def start: Int = _start
  def end: Int = _end
  def students: List[Student] = _students

  def addStudent(s: Student): Unit = {
    require(!_students.contains(s), "Студент вже записаний")
    _students = _students :+ s
  }

  // межі включно
  def isActive(month: Int): Boolean = month >= start && month <= end

  def gradeStudents(): Unit = students.foreach(_.setGrade(Random.nextInt(5) + 1))

  override def toString: String = s"$title ($start-$end, $price)"
}

class Teacher(name: String, age: Int, private val _salary: Int, private val _maxCourses: Int, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  require(_salary >= 0 && _maxCourses >= 0, "Зарплата і ліміт мають бути невід'ємні")

  private var _courses: List[Course] = Nil

  def courses: List[Course] = _courses
  def students: List[Student] = _courses.flatMap(_.students).distinct
  def studentCount: Int = students.size

  def addCourse(c: Course): Unit = {
    require(_courses.size < _maxCourses, "Досягнуто ліміту курсів")
    require(!_courses.contains(c), "Курс вже доданий")
    _courses = _courses :+ c
  }

  override def show(): String =
    (s"Teacher ${super.show()}, salary ${_salary}, courses: ${courses.mkString("; ")}" ::
      students.map("  " + _.row)).mkString("\n")
}

class DataList {
  private var _teachers: List[Teacher] = Nil

  def teachers: List[Teacher] = _teachers

  def addTeacher(t: Teacher): Unit = {
    require(!_teachers.contains(t), "Викладач вже доданий")
    _teachers = _teachers :+ t
  }

  def courses: List[Course] = teachers.flatMap(_.courses).distinct
  def printAll(): Unit = teachers.foreach(t => println(t.show()))

  def findTeachers(count: Int): List[Teacher] = teachers.filter(_.studentCount > count)
  def sortByStudentCount(): List[Teacher] = teachers.sortBy(-_.studentCount)
}

trait UnivFactory {
  def createAddress(): Address
  def createToken(amount: Int): Token
  def createStudent(name: String, age: Int, group: String): Student
  def createTeacher(name: String, age: Int, salary: Int, maxCourses: Int): Teacher
}

class KhersonStateUniversityFactory extends UnivFactory {
  override def createAddress(): Address = new Address("Ukraine", "Kherson")
  override def createToken(amount: Int): Token = new Token(amount, "e-EDU")

  override def createStudent(name: String, age: Int, group: String): Student =
    new Student(name, age, group, createToken(0), createAddress())

  override def createTeacher(name: String, age: Int, salary: Int, maxCourses: Int): Teacher =
    new Teacher(name, age, salary, maxCourses, createToken(0), createAddress())
}

object Platform {
  private var fund: Token = new Token(1000000, "e-EDU")
  private var data: Option[DataList] = None

  def init(university: DataList): Unit = data = Some(university)
  def balance: Token = fund.copy

  private def university: DataList =
    data.getOrElse(throw new IllegalStateException("Платформу не ініціалізовано"))

  def activeCourses(month: Int): List[Course] = university.courses.filter(_.isActive(month))

  def rate(grade: Int): Double = grade match {
    case 5 => 1.1
    case 4 => 1.0
    case 3 => 0.9
    case 2 => 0.8
    case 1 => 0.7
    case _ => 0.0
  }

  def scholarship(grade: Int, price: Int): Int = math.round(price * rate(grade)).toInt

  def sendScholarship(month: Int): Unit =
    for (course <- activeCourses(month); student <- course.students) {
      val payment = new Token(scholarship(student.grade, course.price.amount), fund.symb)
      fund = fund - payment
      student.deposit(payment)
      student.setScholarship(payment.amount)
    }

  // якщо токенів не вистачає, студент докуповує різницю
  def tuitionFee(month: Int): Unit =
    for (course <- activeCourses(month); student <- course.students) {
      val price = course.price
      val missing = price.amount - student.balance.amount
      if (missing > 0) {
        student.buy(new Token(missing, price.symb))
        println(s"  ${student.name} докупив $missing ${price.symb}")
      }
      student.withdraw(price)
      fund = fund + price
    }

  def teaching(months: Int): Unit = {
    require(months > 0, "Кількість місяців має бути додатною")

    for (month <- 1 to months) {
      println(s"\n--- Місяць $month ---")
      val courses = activeCourses(month)
      courses.foreach(_.gradeStudents())
      sendScholarship(month)
      tuitionFee(month)
      courses.foreach { c =>
        println(s"${c.title}:")
        c.students.foreach(s => println("  " + s.row))
      }
      println(s"Фонд платформи: $balance")
    }
  }
}

object Exchange extends Trading {
  private var fiat: Double = 0.0
  private var token: Option[Token] = None

  def init(fiat: Double, start: Token): Unit = {
    require(token.isEmpty, "Обмінник вже ініціалізований")
    require(fiat > 0 && !fiat.isInfinity && start.amount > 0, "Резерви мають бути додатними")
    this.fiat = fiat
    token = Some(start.copy)
  }

  private def reserve: Token = token.getOrElse(throw new IllegalStateException("Обмінник не ініціалізовано"))

  def get(): (Double, String) = (fiat, reserve.toString)
  def getTokenPrice(): Double = fiat / reserve.amount

  override def buy(amount: Token): Unit = {
    require(amount.amount < reserve.amount, "Недостатньо токенів")
    val price = getTokenPrice()
    token = Some(reserve - amount)
    fiat += amount.amount * price
  }

  override def sell(amount: Token): Unit = {
    val nextFiat = fiat - amount.amount * getTokenPrice()
    require(nextFiat > 0, "Недостатньо фіатних коштів")
    token = Some(reserve + amount)
    fiat = nextFiat
  }
}

object Lab5 {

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

    val scalaCourse = new Course("Scala", f.createToken(100), 1, 30)
    val webCourse = new Course("Semantic Web", f.createToken(150), 1, 45)

    students.take(2).foreach(scalaCourse.addStudent)
    students.drop(2).foreach(webCourse.addStudent)
    serhii.addCourse(scalaCourse)
    taras.addCourse(webCourse)

    (serhii :: taras :: students).foreach(_.deposit(f.createToken(100)))

    val data = new DataList
    data.addTeacher(serhii)
    data.addTeacher(taras)
    data
  }

  def main(args: Array[String]): Unit = {
    val ksu = new KhersonStateUniversityFactory
    val data = createUniversityData(ksu)

    println("=== UNIVERSITY ===")
    data.printAll()

    Platform.init(data)
    println(s"Фонд на старті: ${Platform.balance}")

    Platform.teaching(10)

    println("\n=== AFTER TEACHING ===")
    data.printAll()
    println(s"Фонд у кінці: ${Platform.balance}")

    Exchange.init(10000.0, ksu.createToken(1000))
    println(s"\nExchange: ${Exchange.get()}")
    println(s"Token price: ${Exchange.getTokenPrice()}")

    // перевірки з таблиці завдання
    println("\n=== Перевірки ===")
    println(s"Оцінка 5, курс 100 -> ${Platform.scholarship(5, 100)}")
    println(s"Оцінка 1, курс 100 -> ${Platform.scholarship(1, 100)}")
    println(s"Курс 1-30 у місяці 31 активний: ${new Course("Scala", ksu.createToken(100), 1, 30).isActive(31)}")
    try ksu.createToken(100) - ksu.createToken(150)
    catch { case e: IllegalArgumentException => println(s"100 - 150: ${e.getMessage}") }
  }
}
