// Лабораторна робота №4. Освітня платформа: object, Option, match, вкладені колекції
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
    _amount = Math.addExact(_amount, value) // ArithmeticException при переповненні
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
  def balance: Token = _balance

  def deposit(value: Token): Unit = _balance = _balance + value
  def withdraw(value: Token): Unit = _balance = _balance - value

  override def buy(amount: Token): Unit = deposit(amount)
  override def sell(amount: Token): Unit = withdraw(amount)
}

class Student(name: String, age: Int, private val _group: String, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  private val _grade: Int = Random.nextInt(5) + 1

  def group: String = _group
  def grade: Int = _grade
}

class Course(private val _title: String, private val _price: Token, private val _start: Int, private val _end: Int) {
  require(_start <= _end, "Некоректний період курсу")

  private var _students: List[Student] = Nil

  def title: String = _title
  def price: Token = _price
  def start: Int = _start
  def end: Int = _end
  def students: List[Student] = _students
  def studentCount: Int = _students.size

  def addStudent(s: Student): Unit = {
    require(!_students.contains(s), s"${s.name} вже записаний на $title")
    _students = _students :+ s
  }

  override def toString: String = s"$title ($start-$end, $price)"
}

class Teacher(name: String, age: Int, private val _salary: Int, private val _maxCourses: Int, startBalance: Token, address: Address)
    extends Human(name, age, startBalance, address) {

  require(_salary >= 0 && _maxCourses >= 0, "Зарплата і ліміт мають бути невід'ємні")

  private var _courses: List[Course] = Nil

  def salary: Int = _salary
  def maxCourses: Int = _maxCourses
  def courses: List[Course] = _courses
  def coursesCount: Int = _courses.size

  // flatMap "розгортає" List[List[Student]], distinct прибирає повтори
  def students: List[Student] = _courses.flatMap(_.students).distinct
  def studentCount: Int = students.size

  def addCourse(c: Course): Unit = {
    require(coursesCount < maxCourses, "Досягнуто ліміту курсів")
    require(!_courses.contains(c), "Курс вже доданий")
    _courses = _courses :+ c
  }

  def show(): String =
    s"""$name, balance $balance, courses $coursesCount/$maxCourses, unique students $studentCount
       |  courses:  ${courses.mkString("; ")}
       |  students: ${students.map(s => s"${s.name}(${s.grade}) ${s.balance}").mkString(", ")}""".stripMargin
}

class DataList {
  private var _teachers: List[Teacher] = Nil

  def teachers: List[Teacher] = _teachers
  def addTeacher(t: Teacher): Unit = _teachers = _teachers :+ t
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

  def balance: Token = fund.copy // назовні віддається копія

  def rate(grade: Int): Double = grade match {
    case 5 => 1.1
    case 4 => 1.0
    case 3 => 0.9
    case 2 => 0.8
    case 1 => 0.7
    case _ => 0.0
  }

  def scholarship(grade: Int, price: Int): Double = price * rate(grade)

  private def university: DataList =
    data.getOrElse(throw new IllegalStateException("Платформу не ініціалізовано"))

  // Стипендія за кожен курс студента; спільний курс обробляється один раз за виклик.
  // Повторний виклик нараховує стипендію ще раз.
  def sendScholarship(): Unit = {
    val courses = university.teachers.flatMap(_.courses).distinct

    val plan: List[(Student, Int)] = for {
      course <- courses
      student <- course.students
    } yield {
      require(course.price.symb == fund.symb, s"Курс ${course.title}: інший символ токена")
      val sum = math.round(scholarship(student.grade, course.price.amount))
      require(sum >= 0 && sum <= Int.MaxValue, "Сума поза межами Int")
      (student, sum.toInt)
    }

    val total = plan.foldLeft(0)((acc, p) => Math.addExact(acc, p._2))
    require(total <= fund.amount, s"У фонді недостатньо коштів: потрібно $total")

    plan.foreach { case (student, sum) =>
      val payment = new Token(sum, fund.symb)
      fund = fund - payment
      student.deposit(payment)
    }
    println(s"Нараховано стипендій: ${plan.size}, разом $total ${fund.symb}")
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

  def tokenReserve: Token = reserve.copy // копія захищає внутрішній резерв
  def get(): (Double, String) = (fiat, reserve.toString)
  def getTokenPrice(): Double = fiat / reserve.amount

  // користувач купує токени: резерв токенів зменшується, фіат зростає
  override def buy(amount: Token): Unit = {
    require(amount.amount < reserve.amount, "Недостатньо токенів у резерві")
    val price = getTokenPrice()
    token = Some(reserve - amount)
    fiat += amount.amount * price
  }

  // користувач продає токени: резерв токенів зростає, фіат зменшується
  override def sell(amount: Token): Unit = {
    val nextFiat = fiat - amount.amount * getTokenPrice()
    require(nextFiat > 0, "Недостатньо фіатних коштів")
    token = Some(reserve + amount)
    fiat = nextFiat
  }
}

object Lab4 {

  def createUniversityData(f: UnivFactory): DataList = {
    val List(oleh, maksym, nazar, bohdan, yaryna) = List(
      f.createStudent("Oleh", 19, "51-291"),
      f.createStudent("Maksym", 20, "51-291"),
      f.createStudent("Nazar", 19, "51-292"),
      f.createStudent("Bohdan", 21, "51-292"),
      f.createStudent("Yaryna", 19, "51-291")
    )
    val serhii = f.createTeacher("Serhii", 42, 21000, 3)
    val taras = f.createTeacher("Taras", 50, 25000, 3)

    val scalaCourse = new Course("Scala", f.createToken(100), 1, 30)
    val web = new Course("Semantic Web", f.createToken(150), 1, 45)
    val fp = new Course("Functional Programming", f.createToken(120), 1, 20)

    List(oleh, maksym).foreach(scalaCourse.addStudent)
    List(nazar, bohdan, yaryna).foreach(web.addStudent)
    List(nazar, oleh).foreach(fp.addStudent) // спільні студенти

    serhii.addCourse(scalaCourse)
    serhii.addCourse(fp)
    taras.addCourse(web)
    taras.addCourse(fp) // один екземпляр курсу у двох викладачів

    List(oleh, maksym, nazar, bohdan, yaryna, serhii, taras).foreach(_.deposit(f.createToken(100)))

    val data = new DataList
    data.addTeacher(serhii)
    data.addTeacher(taras)
    data
  }

  def attempt(label: String)(action: => Unit): Unit =
    try { action; println(s"$label: OK") }
    catch { case e: RuntimeException => println(s"$label: ${e.getClass.getSimpleName} - ${e.getMessage}") }

  def main(args: Array[String]): Unit = {
    val ksu = new KhersonStateUniversityFactory
    val data = createUniversityData(ksu)

    println("=== UNIVERSITY ===")
    data.printAll()
    println(s"findTeachers(3): ${data.findTeachers(3).map(_.name)}")
    println(s"sort: ${data.sortByStudentCount().map(t => s"${t.name}:${t.studentCount}")}")

    println("\n=== Коефіцієнти ===")
    println((5 to 0 by -1).map(g => s"$g -> ${scholarship(g)}").mkString(", "))

    attempt("sendScholarship до init")(Platform.sendScholarship())

    println("\n=== SCHOLARSHIP ===")
    Platform.init(data)
    Platform.sendScholarship()
    data.printAll()
    println(s"Фонд: ${Platform.balance}")

    println("\n=== EXCHANGE ===")
    attempt("get до init")(Exchange.get())
    Exchange.init(10000.0, ksu.createToken(1000))
    println(s"Старт: ${Exchange.get()}, ціна ${Exchange.getTokenPrice()}")
    Exchange.buy(ksu.createToken(100))
    println(f"buy(100):  ${Exchange.get()}, ціна ${Exchange.getTokenPrice()}%.4f")
    Exchange.sell(ksu.createToken(100))
    println(f"sell(100): ${Exchange.get()}, ціна ${Exchange.getTokenPrice()}%.4f")
    attempt("buy(1000)")(Exchange.buy(ksu.createToken(1000)))
    attempt("повторний init")(Exchange.init(1.0, ksu.createToken(1)))

    println("\n=== Граничні випадки ===")
    attempt("Курс 10-5")(new Course("Bad", ksu.createToken(1), 10, 5))
    attempt("Ліміт курсів")(data.teachers.head.addCourse(new Course("Extra1", ksu.createToken(1), 1, 2)))
    attempt("Ліміт курсів ще раз")(data.teachers.head.addCourse(new Course("Extra2", ksu.createToken(1), 1, 2)))
    val limit = new Token(Int.MaxValue, "e-EDU")
    attempt("Переповнення")(limit.addAmount(1))
    println(s"limit залишився: ${limit.amount}")

    val copy = Exchange.tokenReserve
    copy.addAmount(500)
    println(s"Копія: $copy, реальний резерв: ${Exchange.get()._2}")
  }

  def scholarship(grade: Int): Double = Platform.scholarship(grade, 100)
}
