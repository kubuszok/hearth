#!/usr/bin/env bash
# Compiles the smoke-test macros with the Cross-Quotes plugin, then code expanding them, with a raw Scala 3 compiler
# (`dotc`), and runs the result. A raw compiler accepts any version, also nightlies that build tools refuse.
#
# usage: run.sh <scala 3 version> <hearth version> [plugin JAR]
#   The plugin JAR defaults to hearth-cross-quotes_3:<hearth version>; the hearth version has to be resolvable from
#   Maven Central, the Sonatype snapshots repository or the local Ivy repository (after `publishLocal`).
#   MACRO_SCALAC_OPTIONS (e.g. "-P:hearth.cross-quotes:typed=false") are passed when compiling the macros.
set -euo pipefail

SCALA_VERSION="$1"
HEARTH_VERSION="$2"
HERE="$(cd "$(dirname "$0")" && pwd)"
REPOSITORIES=(-r central -r ivy2Local -r https://central.sonatype.com/repository/maven-snapshots
              -r https://repo.scala-lang.org/artifactory/maven-nightlies)

PLUGIN="${3:-$(cs fetch "${REPOSITORIES[@]}" --intransitive "com.kubuszok:hearth-cross-quotes_3:$HEARTH_VERSION")}"
CLASSPATH="$(cs fetch "${REPOSITORIES[@]}" --classpath "org.scala-lang:scala3-library_3:$SCALA_VERSION" \
  "com.kubuszok:hearth_3:$HEARTH_VERSION")"
OUT="$(mktemp -d)"
mkdir -p "$OUT/macros" "$OUT/usage"

dotc() {
  cs launch "${REPOSITORIES[@]}" "org.scala-lang:scala3-compiler_3:$SCALA_VERSION" -M dotty.tools.dotc.Main -- "$@"
}

echo "Compiling the macros with Scala $SCALA_VERSION and $PLUGIN"
# shellcheck disable=SC2086
dotc -classpath "$CLASSPATH" -Xplugin:"$PLUGIN" ${MACRO_SCALAC_OPTIONS:-} -d "$OUT/macros" "$HERE"/macros/*.scala
echo "Compiling the code that expands them"
dotc -classpath "$CLASSPATH:$OUT/macros" -d "$OUT/usage" "$HERE"/usage/*.scala
echo "Running it"
java -cp "$CLASSPATH:$OUT/macros:$OUT/usage" smoke.SmokeTest
