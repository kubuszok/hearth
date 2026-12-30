package hearth
package internal
package runtime

final class MacroImplementationLoaderSpec extends Suite {

  group("MacroImplementationLoader.versionInJarName") {

    test("reads the version from the jar names of every platform") {
      MacroImplementationLoader.versionInJarName("hearth-runtime_3-0.5.0.jar", "hearth-runtime") ==> Some("0.5.0")
      MacroImplementationLoader.versionInJarName("hearth-runtime_2.13-0.5.0-RC1.jar", "hearth-runtime") ==>
        Some("0.5.0-RC1")
      MacroImplementationLoader.versionInJarName("hearth-compiletime_sjs1_3-0.5.0.jar", "hearth-compiletime") ==>
        Some("0.5.0")
      MacroImplementationLoader.versionInJarName(
        "hearth-compiletime_native0.5_2.13-0.5.0-12-abcdef12-SNAPSHOT.jar",
        "hearth-compiletime"
      ) ==> Some("0.5.0-12-abcdef12-SNAPSHOT")
    }

    test("finds nothing in the jar of another artifact") {
      MacroImplementationLoader.versionInJarName("hearth_3-0.4.7.jar", "hearth-runtime") ==> None
      MacroImplementationLoader.versionInJarName("hearth-compiletime_3-0.5.0.jar", "hearth-runtime") ==> None
      MacroImplementationLoader.versionInJarName("my-hearth-runtime_3-0.5.0.jar", "hearth-runtime") ==> None
    }
  }
}
