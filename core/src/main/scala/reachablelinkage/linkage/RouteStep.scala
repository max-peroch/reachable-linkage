package reachablelinkage.linkage

import reachablelinkage.symbols.ClassId

/** One method on the route from the application to a conflict: method number `method` of class `inClass`. `alternatives` is how many methods the call into it
  * could have landed in: more than one when it was a virtual call that class hierarchy analysis or RTA could not narrow, so that step stands for a choice the
  * program makes at run time, not for a call the code makes.
  */
final case class RouteStep(inClass: ClassId, method: Int, alternatives: Int = 1)
