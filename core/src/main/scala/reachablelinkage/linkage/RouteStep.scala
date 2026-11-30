package reachablelinkage.linkage

import reachablelinkage.symbols.ClassId

/** One method on the route from the application to a conflict: method number `method` of class `inClass`. `alternatives` is more than one for the step that is
  * a virtual call the analysis could not narrow: the method the call names, with how many methods with a body it could land in. The step after it is the one
  * the route goes through, so that a route says where the program makes a choice at run time, not only which way this route went.
  */
final case class RouteStep(inClass: ClassId, method: Int, alternatives: Int = 1)
