package reachablelinkage.classfile

import java.nio.file.Files

import reachablelinkage.fixture.JavaFixture.compile
import reachablelinkage.symbols.Symbols

/** A class that builds instances of classes the walk cannot name says so (`Probe.ComputedBuild`): a class loaded under a name that is not a constant given to
  * the call, and the JDK lookups that build providers by name. A name that is a constant is already followed, so it does not count.
  */
class ComputedBuildSuite extends munit.FunSuite:

  private val sources = Map(
    "p/Constant.java" -> "package p; public class Constant { static Object f() throws Exception { return Class.forName(\"p.Other\"); } }",
    "p/ConstantThree.java" -> "package p; public class ConstantThree { static Object f(ClassLoader l) throws Exception { return Class.forName(\"p.Other\", true, l); } }",
    "p/ConstantLoad.java" -> "package p; public class ConstantLoad { static Object f(ClassLoader l) throws Exception { return l.loadClass(\"p.Other\"); } }",
    "p/Parameter.java"    -> "package p; public class Parameter { static Object f(String name) throws Exception { return Class.forName(name); } }",
    "p/ParameterLoad.java" -> "package p; public class ParameterLoad { static Object f(ClassLoader l, String name) throws Exception { return l.loadClass(name); } }",
    "p/Joined.java" -> "package p; public class Joined { static Object f(String name) throws Exception { return Class.forName(\"p.\" + name); } }",
    // A constant is loaded and thrown away: it is not the name the call gets.
    "p/Stale.java" -> "package p; public class Stale { static Object f(String name) throws Exception { Object unused = \"p.Other\"; return Class.forName(name); } }",
    "p/Loader.java"  -> "package p; public class Loader { static Object f() { return java.util.ServiceLoader.load(Runnable.class); } }",
    "p/Driver.java"  -> "package p; public class Driver { static Object f() throws Exception { return java.sql.DriverManager.getConnection(\"jdbc:x\"); } }",
    "p/Timeout.java" -> "package p; public class Timeout { static void f() { java.sql.DriverManager.setLoginTimeout(1); } }",
    "p/Plain.java"   -> "package p; public class Plain { static String f(String s) { return s + \"p.Other\"; } }"
  )

  private val dir = compile(sources)

  private def computed(name: String): Boolean =
    val info = ClassParser.parse(Files.readAllBytes(dir.resolve(s"p/$name.class")), new Symbols).toOption.get
    info.probes.contains(Probe.ComputedBuild)

  test("a class loaded under a constant name does not count, whatever the overload") {
    assert(!computed("Constant"))
    assert(!computed("ConstantThree"))
    assert(!computed("ConstantLoad"))
  }

  test("a class loaded under a name that is a parameter, or is put together, counts") {
    assert(computed("Parameter"))
    assert(computed("ParameterLoad"))
    assert(computed("Joined"))
  }

  test("a constant that is not the name the call gets does not make it one") {
    assert(computed("Stale"))
  }

  test("the JDK lookups that build providers by name count, the other calls on DriverManager do not") {
    assert(computed("Loader"))
    assert(computed("Driver"))
    assert(!computed("Timeout"))
  }

  test("a class that loads nothing by name does not count") {
    assert(!computed("Plain"))
  }
