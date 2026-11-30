package reachablelinkage.linkage

/** What RTA does when reached code builds a class by a name computed at run time. */
sealed abstract class ComputedNames extends Product with Serializable

object ComputedNames {

  /** Any class may be built, so every reached class dispatches, as under CHA. */
  case object FallBack extends ComputedNames

  /** A class-load log of a real run says which classes were loaded, and each of those counts as built: RTA stays, and is exact for what the run exercised. */
  case object FromLog extends ComputedNames
}
