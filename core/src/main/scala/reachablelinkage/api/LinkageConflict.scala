package reachablelinkage.api

/** One broken reference. `usedBy` and `existsIn` are classpath entry names; `existsIn` is `<unknown>` if absent. `label` says whether the application can reach
  * the method holding the reference.
  */
final case class LinkageConflict(
    category: ConflictCategory,
    dependency: Dependency,
    usedBy: String,
    existsIn: String,
    reason: String,
    label: ConflictLabel,
    /** The methods that lead from the application to the one holding the reference, as `pkg.Class.method`, first to last; a virtual call that could land in
      * several methods is a step of its own, the method the call names followed by `  (any implementation)`, and the method it landed in is the step after it.
      * Empty unless the request asked for routes and the conflict fails.
      */
    route: java.util.List[String] = java.util.Collections.emptyList[String](),
    /** Under `METHOD_RTA`: class hierarchy analysis reaches this conflict and RTA does not, so it is labelled `LATENT` only because nothing the walk sees
      * builds the class that would make it reachable. A class made by reflection or a service lookup the walk cannot follow would bring it back.
      */
    demotedByRta: Boolean = false
)
