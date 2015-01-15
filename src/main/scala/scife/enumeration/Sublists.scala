package scife
package enumeration

import util.Math._

class Sublists[T] extends Finite[Traversable[T]] {

  override def size = coll.size

  override def apply(ind: Int) = coll(ind)

}

object WrapArray {

  def apply[@specialized T](stream: IndexedSeq[T])(implicit ct: ClassTag[T]) =
    new WrapArray(stream.toArray)

  def apply[@specialized T](array: Array[T]) =
    new WrapArray(array)

  def apply[@specialized T](args: T*)(implicit ct: ClassTag[T]) =
    new WrapArray(Array(args: _*))

}
