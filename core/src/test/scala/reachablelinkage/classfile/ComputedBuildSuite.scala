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
    "p/LiteralName.java" -> "package p; public class LiteralName { static Object f() throws Exception { return Class.forName(Other.class.getName()); } }",
    "p/LiteralNameThree.java" -> "package p; public class LiteralNameThree { static Object f(ClassLoader l) throws Exception { return Class.forName(Other.class.getName(), true, l); } }",
    "p/Described.java" -> "package p; public class Described { static String d(Class<?> c) { return c.getName(); } static Object f() throws Exception { return Class.forName(d(Other.class)); } }",
    "p/ResourceOnly.java" -> "package p; public class ResourceOnly { static Object f(String name) throws Exception { return Class.forName(name).getResourceAsStream(\"x\"); } }",
    "p/LoaderRead.java" -> "package p; public class LoaderRead { static Object f(ClassLoader l, String name) throws Exception { return l.loadClass(name).getResourceAsStream(\"x\"); } }",
    "p/NameOnly.java" -> "package p; public class NameOnly { static Object f(ClassLoader l, String name) throws Exception { return Class.forName(name, false, l).getName(); } }",
    "p/InitializingName.java" -> "package p; public class InitializingName { static Object f(ClassLoader l, String name) throws Exception { return Class.forName(name, true, l).getName(); } }",
    "p/Builds.java" -> "package p; public class Builds { static Object f(String name) throws Exception { return Class.forName(name).getDeclaredConstructor().newInstance(); } }",
    "p/Stored.java" -> "package p; public class Stored { static Object f(String name) throws Exception { Class<?> c = Class.forName(name); c.getResource(\"x\"); return c.getDeclaredConstructor().newInstance(); } }",
    "p/Mixed.java" -> "package p; public class Mixed { static Object f(String a, String b) throws Exception { Object r = Class.forName(a).getResource(\"x\"); return Class.forName(b).getDeclaredConstructor().newInstance(); } }",
    "p/Other.java" -> "package p; public class Other { }",
    "p/Plain.java" -> "package p; public class Plain { static String f(String s) { return s + \"p.Other\"; } }"
  )

  private val dir = compile(sources)

  private def probed(name: String, probe: Probe): Boolean =
    val info = ClassParser.parse(Files.readAllBytes(dir.resolve(s"p/$name.class")), new Symbols).toOption.get
    info.probes.contains(probe)

  private def computed(name: String): Boolean  = probed(name, Probe.ComputedBuild)
  private def providers(name: String): Boolean = probed(name, Probe.ProviderBuild)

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

  test("the JDK lookups that build providers are told apart from a computed name, and the other calls on DriverManager do not count") {
    assert(providers("Loader") && !computed("Loader"))
    assert(providers("Driver") && !computed("Driver"))
    assert(!providers("Timeout"))
  }

  test("the name of a class literal is a constant, and names the class; the name of a class passed through a call is not") {
    assert(!computed("LiteralName"))
    assert(!computed("LiteralNameThree"))
    assert(probed("LiteralName", Probe.ClassName("p/Other")))
    assert(computed("Described"))
  }

  test("a class loaded under a computed name without running its initialiser, and only read (its resources, its name), builds nothing") {
    assert(!computed("LoaderRead"))
    assert(!computed("NameOnly"))
  }

  test("a load that runs the initialiser counts even if the class is only read: the initialiser is code nothing names") {
    assert(computed("ResourceOnly"))
    assert(computed("InitializingName"))
  }

  test("a class loaded under a computed name that is built, kept for later, or one of two loads of which one builds, counts") {
    assert(computed("Builds"))
    assert(computed("Stored"))
    assert(computed("Mixed"))
  }

  test("a class that loads nothing by name does not count") {
    assert(!computed("Plain"))
  }
