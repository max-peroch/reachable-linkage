package reachablelinkage.linkage

import reachablelinkage.symbols.ClassId

/** What a check found, and the reached classes that build by a computed name (the first of them made `MethodRta` dispatch like `Method`). */
final case class Analysis(findings: Vector[Finding], rtaDegradedBy: Vector[ClassId])
