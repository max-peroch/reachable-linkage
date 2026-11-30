package reachablelinkage.linkage

/** Which classes a virtual or interface call can land in. */
sealed abstract class Dispatch extends Product with Serializable {
  def ordinal: Int
}

object Dispatch {

  /** Class hierarchy analysis: the override in any class that has been reached. */

  case object Cha extends Dispatch { def ordinal: Int = 0 }

  /** Rapid type analysis: only classes something has instantiated (`new` in reached code, a constructor reference, a class the application, a service file, a
    * keep rule or reflection by constant name builds), as the target is looked up from the instantiated class, so an inherited method counts. Fewer targets
    * than CHA, so more conflicts are Latent; it cannot see an instance made some way not listed (`Unsafe.allocateInstance`). Reached code that builds a class
    * by a name computed at run time makes it fall back to CHA, unless a class-load log of a real run says which classes were built (see [[ComputedNames]]);
    * `ServiceLoader` and `DriverManager` build the providers the classpath lists. A conflict it turns Latent that CHA reaches is marked as demoted.
    */

  case object Rta extends Dispatch { def ordinal: Int = 1 }
  val values: Array[Dispatch]             = Array(Cha, Rta)
  def fromOrdinal(ordinal: Int): Dispatch = values(ordinal)
}
