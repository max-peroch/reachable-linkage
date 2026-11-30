package reachablelinkage.api

import java.nio.file.Path
import scala.jdk.CollectionConverters.*

import reachablelinkage.fixture.GoneLibrary
import reachablelinkage.fixture.JavaFixture.compile

/** What RTA turns latent that class hierarchy analysis reaches is said: the conflict says so, and the result has a warning that counts them. */
class RtaDemotionSuite extends munit.FunSuite:

  private val lib = Map(
    "lib/Shape.java"  -> "package lib; public abstract class Shape { public abstract void area(); }",
    "lib/Circle.java" -> "package lib; public class Circle extends Shape { public void area() { Gone.x(); } }",
    "lib/Square.java" -> "package lib; public class Square extends Shape { public void area() { } }"
  )

  private def check(body: String, precision: CheckPrecision, more: Map[String, String] = Map.empty, loaded: Set[String] = Set.empty): LinkageResult =
    val (v1, v2) = GoneLibrary.build(lib)
    val app      = compile(Map("app/Main.java" -> s"package app; public class Main { public static void run() { $body } }") ++ more, Seq(v1))
    Linkage.check(
      LinkageRequest
        .builder()
        .withProjectClasses(java.util.List.of(app))
        .withClasspath(java.util.List.of(ClasspathEntry("lib", v2)))
        .withPrecision(precision)
        .withLoadedClasses(loaded.asJava)
        .build()
    )

  private val neverBuilt = "lib.Shape s = new lib.Square(); s.area(); boolean c = s instanceof lib.Circle;"

  test("a conflict RTA calls latent and class hierarchy analysis reaches is marked, and the result says how many") {
    val result = check(neverBuilt, CheckPrecision.METHOD_RTA)
    val found  = result.conflicts.asScala.toList
    assertEquals(found.map(c => (c.label, c.demotedByRta)), List((ConflictLabel.LATENT, true)))
    assert(result.warnings.asScala.exists(_.contains("left 1 conflict latent")), result.warnings.toString)
  }

  test("class hierarchy analysis reaches it, so nothing is marked and nothing is said") {
    val result = check(neverBuilt, CheckPrecision.METHOD)
    assertEquals(result.conflicts.asScala.map(c => (c.label, c.demotedByRta)).toList, List((ConflictLabel.REACHABLE, false)))
    assertEquals(result.warnings.size, 0)
  }

  test("a conflict nothing reaches under either analysis is latent and not marked") {
    val result = check("lib.Shape s = new lib.Square(); s.area();", CheckPrecision.METHOD_RTA)
    assertEquals(result.conflicts.asScala.toList.map(c => (c.label, c.demotedByRta)), Nil)
    assertEquals(result.warnings.size, 0)
  }

  test("a conflict that is reachable under RTA is not marked") {
    val result = check("lib.Shape s = new lib.Circle(); s.area();", CheckPrecision.METHOD_RTA)
    assertEquals(result.conflicts.asScala.toList.map(c => (c.label, c.demotedByRta)), List((ConflictLabel.REACHABLE, false)))
  }

  private val computed = "try { Class.forName(System.getProperty(\"plugin\")); } catch (ClassNotFoundException e) { }"

  private def degradations(result: LinkageResult): List[String] = result.notes.asScala.toList.filter(_.contains("found nothing to narrow"))

  test("a computed class name ends RTA's precision, and a note says so without naming any class") {
    val result = check(neverBuilt + computed, CheckPrecision.METHOD_RTA)
    assertEquals(result.conflicts.asScala.map(c => (c.label, c.demotedByRta)).toList, List((ConflictLabel.REACHABLE, false)))
    assertEquals(degradations(result).size, 1)
    assert(!degradations(result).head.contains("app."), degradations(result).head)
    assert(!result.warnings.asScala.exists(_.contains("found nothing to narrow")), "an explanation is a note, not a warning")
  }

  test("a ServiceLoader or DriverManager use does not end it, and METHOD has nothing to degrade from") {
    val providers = "java.util.ServiceLoader.load(Runnable.class); try { java.sql.DriverManager.getDrivers(); } catch (Exception e) { }"
    assertEquals(degradations(check(neverBuilt + providers, CheckPrecision.METHOD_RTA)), Nil)
    assertEquals(degradations(check(neverBuilt + computed, CheckPrecision.METHOD)), Nil)
  }

  test("however many reached classes build by a computed name there is one note, and a class that only reads the class it loads does not make one") {
    val second =
      "app/Second.java" -> "package app; public class Second { public static void f() { try { Class.forName(System.getProperty(\"b\")); } catch (ClassNotFoundException e) { } } }"
    val quiet =
      "app/Quiet.java" -> "package app; public class Quiet { public static Object f(String n) throws Exception { return Thread.currentThread().getContextClassLoader().loadClass(n).getResourceAsStream(\"x\"); } }"
    val builders = check(neverBuilt + computed + " app.Second.f();", CheckPrecision.METHOD_RTA, Map(second))
    assertEquals(degradations(builders).size, 1)
    val reader = check(neverBuilt + " try { app.Quiet.f(\"x\"); } catch (Exception e) { }", CheckPrecision.METHOD_RTA, Map(quiet))
    assertEquals(degradations(reader), Nil)
  }

  test("a class-load log resolves computed names: RTA stays, the logged classes count as built, and nothing is said to be degraded") {
    val body    = neverBuilt + computed
    val without = check(body, CheckPrecision.METHOD_RTA)
    assertEquals(without.conflicts.asScala.map(_.label).toList, List(ConflictLabel.REACHABLE))
    assertEquals(degradations(without).size, 1)

    val logged = check(body, CheckPrecision.METHOD_RTA, loaded = Set("app.Main", "lib.Shape", "lib.Square"))
    assertEquals(logged.conflicts.asScala.map(c => (c.label, c.demotedByRta)).toList, List((ConflictLabel.LATENT, true)))
    assertEquals(degradations(logged), Nil)

    val builtByRun = check(body, CheckPrecision.METHOD_RTA, loaded = Set("app.Main", "lib.Shape", "lib.Circle"))
    assert(builtByRun.conflicts.asScala.forall(c => c.label == ConflictLabel.REACHABLE || c.label == ConflictLabel.REFLECTIVE), builtByRun.conflicts.toString)
    assertEquals(degradations(builtByRun), Nil)
  }

  test("a log changes nothing at Method precision") {
    val result = check(neverBuilt + computed, CheckPrecision.METHOD, loaded = Set("app.Main", "lib.Square"))
    assertEquals(result.conflicts.asScala.map(c => (c.label, c.demotedByRta)).toList, List((ConflictLabel.REACHABLE, false)))
  }
