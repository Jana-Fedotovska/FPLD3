import scala.annotation.tailrec
import scala.concurrent._
import scala.concurrent.duration._
import scala.concurrent.ExecutionContext.Implicits.global

object Main {
  def main(args: Array[String]): Unit = {

    // 1. uzdevums - Fibonači virkne bez var
    @tailrec
    def fibs(ct: Int, n1: Int = 0, n2: Int = 1,
             acc: Vector[Int] = Vector.empty[Int]): Vector[Int] = {
      if (ct <= 0) acc
      else fibs(ct - 1, n2, n1 + n2, acc :+ (n1 + n2))
    }

    val result1 = fibs(10)

    // 2. uzdevums - for izteiksme ar flatMap un map
    case class Address(street: String, city: String, state: String, zipCode: String)
    case class Person(first: String, last: String, address: Option[Address])

    val p1 = Some(Person("Fred", "Bloggs", None))
    val p2 = Some(Person("Simon", "Jones",
      Some(Address("123 Main", "Fakesville", "AZ", "12345"))))
    val p3: Option[Person] = None

    val optPeople = Some(Seq(p1, p2, p3))

    val result2 = optPeople.toSeq.flatMap(people =>
      people.flatMap(personOpt =>
        personOpt.toSeq.flatMap(person =>
          person.address.toSeq.map(address => address.zipCode)
        )
      )
    )

    // 3. uzdevums - Scala 2 atgriešanas tips ir Any (None vai Int)
    def safeDiv(n: Int, d: Int) =
      if (d == 0) None else n / d

    val result3 = List(0, 1, 2).map(safeDiv(5, _))

    // 4. uzdevums - jāatgriež Some, lai tips būtu Option[Int]
    def safeDivFixed(n: Int, d: Int): Option[Int] =
      if (d == 0) None else Some(n / d)

    val result4 = List(0, 1, 2).map(safeDivFixed(5, _)).flatten

    // 5. uzdevums - match ar nosacījumiem
    def describeSign(n: Int): String = n match {
      case 0 => "Zero"
      case x if x > 0 => "Positive"
      case _ => "Negative"
    }

    val result5 = List(-5, 0, 5).map(describeSign)

    // 6. uzdevums - asinhroni aprēķini ar Future
    val a = Future(1)
    val b = Future(2)
    val c = Future(3)
    val s = Future("The answer is")

    val sum = for {
      x <- a
      y <- b
      z <- c
    } yield x + y + z

    val result6 = for {
      message <- s
      total <- sum
    } yield s"$message $total"

    println("1. uzdevums: " + result1)
    println("2. uzdevums: " + result2)
    println("3. uzdevums (Any): " + result3)
    println("4. uzdevums: " + result4)
    println("5. uzdevums: " + result5)
    println("6. uzdevums: " + Await.result(result6, 10.seconds))
  }
}
