package reachablelinkage.linkage

import reachablelinkage.symbols.ClassId

/** What a check found, and the class (if any) whose computed build made `MethodRta` dispatch like `Method`. */
final case class Analysis(findings: Vector[Finding], rtaDegradedBy: Option[ClassId])
