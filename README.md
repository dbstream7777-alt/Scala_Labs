# Функціональне та логічне програмування — лабораторні роботи (Scala)

Бейзик Дмитро Ігорович, група 51-291

| № | Тема | Файл |
|---|------|------|
| 1 | Основи Scala: змінні, методи, List, Array, Set | [lab1/Lab1.scala](lab1/Lab1.scala) |
| 2 | Класи, інкапсуляція, наслідування | [lab2/Lab2.scala](lab2/Lab2.scala) |
| 3 | Трейти, оператори, абстрактна фабрика | [lab3/Lab3.scala](lab3/Lab3.scala) |
| 4 | Освітня платформа: object, Option, match | [lab4/Lab4.scala](lab4/Lab4.scala) |
| 5 | Моделювання освітнього процесу та токеноміки | [lab5/Lab5.scala](lab5/Lab5.scala) |

## Запуск

Кожна лабораторна — окремий файл з об'єктом `LabN` і методом `main`.

```bash
# scala-cli
scala-cli run lab1/Lab1.scala

# або scalac
scalac -d out lab1/Lab1.scala
scala -cp out Lab1
```

Код не використовує процедурного синтаксису `def f() { ... }`, тому підходить і для Scala 2, і для Scala 3.
