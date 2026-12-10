enum SimpleList[+A] derives CanEqual:
  case Empty
  case Node(override val value: A, override val next: SimpleList[A])

  def value: A = this match
    case Empty          => throw new NoSuchElementException("Empty list has no value")
    case Node(value, _) => value

  def next: SimpleList[A] = this match
    case Empty         => throw new NoSuchElementException("Empty list has no next")
    case Node(_, next) => next

  def apply(index: Int): A =
    if index < 0 then throw new IndexOutOfBoundsException("Index cannot be negative")
    this match
      case Empty             => throw new IndexOutOfBoundsException("Index out of bounds")
      case Node(value, next) =>
        var current = this
        var i = index
        while i > 0 do
          current = current.next
          i -= 1
        current.value

object Fixtures:
  val myList: SimpleList[Int] =
    import SimpleList.*
    Node(1, Node(2, Node(3, Empty)))

  val myLength: Int = 3

  val myArray: Array[Int] = Array(1, 2, 3)

/** Checks list access and manual traversal. */
class SimpleListTest extends munit.FunSuite:

  test("SimpleList Node should contain the correct value"):
    val node = SimpleList.Node(42, SimpleList.Empty)
    assertEquals(node.value, 42)

  test("SimpleList Node should have correct next element"):
    val list = SimpleList.Node(1, SimpleList.Node(2, SimpleList.Empty))
    assertEquals(list.next.value, 2)

  test("Empty list should throw NoSuchElementException when accessing value"):
    intercept[NoSuchElementException]:
      SimpleList.Empty.value

  test("Empty list should throw NoSuchElementException when accessing next"):
    intercept[NoSuchElementException]:
      SimpleList.Empty.next

  test("Complex list structure should work correctly"):
    import Fixtures.myList
    assertEquals(myList.value, 1)
    assertEquals(myList.next.value, 2)
    assertEquals(myList.next.next.value, 3)
    assertEquals(myList.next.next.next, SimpleList.Empty)

  test("Manual iteration through the list should work correctly"):
    import Fixtures.myList
    var curr = myList
    var sum = 0
    while curr != SimpleList.Empty do
      sum += curr.value
      curr = curr.next
    assertEquals(sum, 6) // 1 + 2 + 3 = 6

  test("Iteration using numeric index and get method should work correctly"):
    import Fixtures.{myList, myLength}
    var sum = 0
    var index = 0
    while index < myLength do
      sum += myList(index)
      index += 1
    assertEquals(sum, 6) // 1 + 2 + 3 = 6
    assertEquals(index, 3) // There are 3 elements in the list

  test("Iteration using numeric index over array should work correctly"):
    import Fixtures.myArray
    var sum = 0
    var index = 0
    while index < myArray.size do
      sum += myArray(index)
      index += 1
    assertEquals(sum, 6) // 1 + 2 + 3 = 6
    assertEquals(index, 3) // There are 3 elements in the array

trait MyIterator[+A]:
  def hasNext: Boolean
  def next(): A

class SimpleListIterator[A](private var current: SimpleList[A]) extends MyIterator[A]:
  def hasNext: Boolean = current != SimpleList.Empty
  def next(): A =
    if !hasNext then throw new NoSuchElementException("Iterator exhausted")
    val value = current.value
    current = current.next
    value

class ArrayIterator[A](private val array: Array[A]) extends MyIterator[A]:
  private var index = 0

  def hasNext: Boolean = index < array.length
  def next(): A =
    if !hasNext then throw new NoSuchElementException("Iterator exhausted")
    val value = array(index)
    index += 1
    value

/** Checks traversal through the shared iterator interface. */
class MyIteratorTest extends munit.FunSuite:

  test("Iteration using SimpleList iterator should work correctly"):
    import Fixtures.myList
    val iterator = SimpleListIterator(myList)
    var sum = 0
    while iterator.hasNext do sum += iterator.next()
    assertEquals(sum, 6) // 1 + 2 + 3 = 6

  test("Iteration using Array iterator should work correctly"):
    import Fixtures.myArray
    val iterator = ArrayIterator(myArray)
    var sum = 0
    while iterator.hasNext do sum += iterator.next()
    assertEquals(sum, 6) // 1 + 2 + 3 = 6
