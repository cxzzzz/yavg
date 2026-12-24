package yavg.rtl.lib

import scala.Dynamic
import scala.collection.mutable

import spinal.core._

final class BundleAssign[T <: Bundle] private[lib] (
    dst: T,
    requireAll: Boolean
) extends Dynamic {
  def applyDynamicNamed(name: "apply")(args: (String, Data)*): T = {
    BundleAssign.applyFields(dst, args, requireAll)
    dst
  }
}

object BundleAssign {
  private[lib] def applyFields(
      dst: Data,
      args: Seq[(String, Data)],
      requireAll: Boolean
  ): Unit = {
    val fields = dst match {
      case b: MultiData => b.elements.toMap
      case other =>
        throw new IllegalArgumentException(
          s"Named assignment requires a Bundle, got ${other.getClass.getSimpleName}"
        )
    }
    val seen = mutable.HashSet[String]()
    for ((name, value) <- args) {
      require(name.nonEmpty, "Named assignment requires 'field = value' arguments")
      require(seen.add(name), s"Duplicate field '$name' in named assignment")
      val target = fields.getOrElse(
        name,
        throw new IllegalArgumentException(
          s"Unknown field '$name' in named assignment (valid: ${fields.keys.mkString(", ")})"
        )
      )
      target.assignFrom(value)
    }
    if (requireAll) {
      val missing = fields.keySet -- seen
      require(missing.isEmpty, s"Missing field(s) in named assignment: ${missing.mkString(", ")}")
    }
  }

  implicit class BundleAssignExt[T <: Bundle](val self: T) extends AnyVal {
    def assign: BundleAssign[T] = new BundleAssign(self, requireAll = true)
    def assignSome: BundleAssign[T] = new BundleAssign(self, requireAll = false)
  }
}
