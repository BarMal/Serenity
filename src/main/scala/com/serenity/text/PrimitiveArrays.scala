package com.serenity.text

/** Fills, searches and comparisons of the Float and Int arrays caret stops are kept in, without boxing an element.
  * `IArray.tabulate`, `exists`, `indexWhere` and `sameElements` are generic, so each Float or Int they touch is boxed;
  * on the typing path that was most of the Floats allocated. The functions here take `Int => Float` and
  * `Float => Boolean`, which Scala compiles to specialised function classes, so calling them boxes nothing either.
  */
object PrimitiveArrays:

  def floats(length: Int)(at: Int => Float): IArray[Float] =
    val out = new Array[Float](length)
    @annotation.tailrec
    def fill(index: Int): Unit =
      if index < length then
        out(index) = at(index)
        fill(index + 1)
    fill(0)
    IArray.unsafeFromArray(out)

  def indexWhere(xs: IArray[Float])(holds: Float => Boolean): Int =
    @annotation.tailrec
    def from(index: Int): Int =
      if index >= xs.length then -1
      else if holds(xs(index)) then index
      else from(index + 1)
    from(0)

  def exists(xs: IArray[Float])(holds: Float => Boolean): Boolean = indexWhere(xs)(holds) >= 0

  /** `==` element by element, as `sameElements` compares: zero equals negative zero, and NaN equals nothing. */
  def sameFloats(a: IArray[Float], b: IArray[Float]): Boolean =
    @annotation.tailrec
    def from(index: Int): Boolean = index >= a.length || (a(index) == b(index) && from(index + 1))
    a.length == b.length && from(0)

  def sameInts(a: IArray[Int], b: IArray[Int]): Boolean =
    @annotation.tailrec
    def from(index: Int): Boolean = index >= a.length || (a(index) == b(index) && from(index + 1))
    a.length == b.length && from(0)
