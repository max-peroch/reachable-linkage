package reachablelinkage.classfile

/** Calls that reach code by a name given as a string, which the parser notes so the call graph can follow them. */
private[reachablelinkage] object ReflectionCalls {

  /** A call that looks a method up by the name just loaded: `Class.getMethod`, a `MethodHandles.Lookup` find. */
  def isMemberLookup(owner: String, name: String): Boolean =
    (owner == "java/lang/Class" && (name == "getMethod" || name == "getDeclaredMethod")) ||
      (owner == "java/lang/invoke/MethodHandles$Lookup" && (name == "findVirtual" || name == "findStatic" || name == "findSpecial"))

  /** A call into the JDK that builds instances of classes it finds by name: the `ServiceLoader` lookups, and the `DriverManager` calls that find a driver,
    * which loads the drivers the service files list.
    */
  def buildsProvidersByName(owner: String, name: String): Boolean =
    (owner == "java/sql/DriverManager" && (name == "getConnection" || name == "getDriver" || name == "getDrivers")) ||
      (owner == "java/util/ServiceLoader" && name.startsWith("load"))

  /** Does the class load run the class's static initialiser? `Class.forName(name)` and `forName(name, true, loader)` do; `forName(name, false, loader)`,
    * `loadClass` and `findClass` do not. `initializeIsFalse` says whether the second argument of the three-argument `forName` is the constant `false`.
    */
  def initializes(owner: String, name: String, argc: Int, initializeIsFalse: Boolean): Boolean =
    owner == "java/lang/Class" && !(argc == 3 && initializeIsFalse)

  /** A call on a `Class` that only reads it: its name, or a resource beside it. It does not build an instance of the class. */
  def isClassRead(owner: String, name: String): Boolean =
    owner == "java/lang/Class" &&
      (name == "getResource" || name == "getResourceAsStream" || name == "getName" || name == "getSimpleName" || name == "getTypeName" || name == "getPackage")

  /** `Class.getName()`: on a class literal it gives a constant. */
  def isClassGetName(owner: String, name: String, desc: String): Boolean =
    owner == "java/lang/Class" && name == "getName" && desc == "()Ljava/lang/String;"

  /** A call that loads a class by the name it is given: `Class.forName`, `ClassLoader.loadClass`, a `Lookup.findClass`. */
  def isClassLoad(owner: String, name: String): Boolean =
    (owner == "java/lang/Class" && name == "forName") ||
      (owner == "java/lang/ClassLoader" && name == "loadClass") ||
      (owner == "java/lang/invoke/MethodHandles$Lookup" && name == "findClass")
}
