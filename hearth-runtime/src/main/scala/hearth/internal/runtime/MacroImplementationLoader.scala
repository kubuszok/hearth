package hearth
package internal
package runtime

/** Finds the implementations of hearth-runtime's macros, which live in hearth-compiletime.
  *
  * hearth-runtime cannot refer to them directly: hearth-compiletime depends on hearth-runtime, and applications should
  * be able to leave hearth-compiletime out of their runtime classpath. So each group of macros is described by an
  * interface here, and hearth-compiletime registers its factory as a `java.util.ServiceLoader` service.
  */
private[runtime] object MacroImplementationLoader {

  private val runtimeArtifact = "hearth-runtime"
  private val compileTimeArtifact = "hearth-compiletime"

  /** Loads the only factory of `services`, or explains which dependency is missing.
    *
    * Callers look the service up in the class loader of the factory's interface - the macro class loader, which sees
    * the whole compile classpath - not in the thread's context class loader, which build tools set to something else.
    * They call `ServiceLoader.load` themselves, because Scala Native accepts only a `classOf` literal as its argument.
    */
  def load[Factory](macrosOf: String)(services: => java.util.ServiceLoader[Factory]): Either[String, Factory] =
    try {
      val factories = services.iterator()
      if (!factories.hasNext) Left(missingCompileTimeModule(macrosOf))
      else {
        val factory = factories.next()
        versionMismatch(factory).toLeft(factory)
      }
    } catch {
      case error: java.util.ServiceConfigurationError => Left(brokenCompileTimeModule(macrosOf, error))
      case error: LinkageError                        => Left(brokenCompileTimeModule(macrosOf, error))
    }

  /** Creates the macro implementation, turning a missing dependency of hearth-compiletime into an explanation. */
  def instantiate[Factory, Macros](factory: Either[String, Factory], macrosOf: String)(
      create: Factory => Macros
  ): Either[String, Macros] = factory.flatMap { loaded =>
    try Right(create(loaded))
    catch {
      case error: LinkageError => Left(brokenCompileTimeModule(macrosOf, error))
    }
  }

  private def missingCompileTimeModule(macrosOf: String): String =
    s"""The macros of $macrosOf are implemented in $compileTimeArtifact, which is not on the compile classpath.
       |Add "com.kubuszok" %% "$compileTimeArtifact" % "<hearth version>" % Provided (or depend on "hearth", which brings both $runtimeArtifact and $compileTimeArtifact) to the dependencies of this module - it is not needed at runtime.""".stripMargin

  private def brokenCompileTimeModule(macrosOf: String, error: Throwable): String =
    s"""The macros of $macrosOf are implemented in $compileTimeArtifact, which is on the compile classpath, but cannot be loaded: $error
       |Make sure that the dependencies of $compileTimeArtifact (hearth-micro-fp, hearth-better-printers) are on the compile classpath too, e.g. by depending on "hearth".""".stripMargin

  // Versions can differ when a build tool evicts only one of the two artifacts. Inside one build (class directories
  // instead of jars) the versions cannot be told, and they are always the same.
  private def versionMismatch(factory: Any): Option[String] =
    for {
      runtimeVersion <- artifactVersion(this, runtimeArtifact)
      compileTimeVersion <- artifactVersion(factory, compileTimeArtifact)
      if runtimeVersion != compileTimeVersion
    } yield s"""$runtimeArtifact $runtimeVersion and $compileTimeArtifact $compileTimeVersion are on the compile classpath, but their versions have to be the same.
               |Depend on the same version of both (or only on "hearth" in that version).""".stripMargin

  private[runtime] def artifactVersion(classFrom: Any, artifact: String): Option[String] =
    LibraryJar.nameOf(classFrom).flatMap(versionInJarName(_, artifact))

  // e.g. hearth-runtime_3-0.5.0.jar, hearth-runtime_sjs1_2.13-0.5.0-RC1.jar, hearth-runtime_native0.5_3-0.5.0.jar
  private[runtime] def versionInJarName(jarName: String, artifact: String): Option[String] = {
    val pattern = (java.util.regex.Pattern.quote(artifact) + "(?:_[^_-]+)+-(.+)\\.jar").r
    jarName match {
      case pattern(version) => Some(version)
      case _                => None
    }
  }
}
