#!/bin/sh
# Usage: tests/run.sh [Class...]   (default: every tests/*.java except Bench)
# Compiles each test for Java 8 and diffs jvm8's output against
# tests/expected/<Class>.txt if present (Java 8 specific output), otherwise
# against a reference JVM on PATH.
# JAVA8=<jre>/bin/java runs the tests through that OpenJDK 8 launcher with
# zig-out/lib/libjvm.so (-XXaltjvm) instead of the jvm8 executable.
cd "$(dirname "$0")"
JVM=${JVM:-../zig-out/bin/jvm8}
mkdir -p out
classes=${*:-$(ls *.java | sed 's/\.java$//' | grep -v '^Bench$')}
fail=0
for cls in $classes; do
    javac --release 8 -Xlint:-options -nowarn -d out "$cls.java" 2>&1 | grep -v "Picked up"
    if [ -f "expected/$cls.txt" ]; then
        cp "expected/$cls.txt" "out/$cls.expected"
    else
        env -u JAVA_TOOL_OPTIONS -u _JAVA_OPTIONS java -Dfile.encoding=UTF-8 -Dstdout.encoding=UTF-8 \
            -Dstderr.encoding=UTF-8 -cp out "$cls" > "out/$cls.expected" 2>&1
    fi
    if [ -n "$JAVA8" ]; then
        env -u JAVA_TOOL_OPTIONS -u _JAVA_OPTIONS "$JAVA8" -XXaltjvm="$(cd ../zig-out/lib && pwd)" \
            -Xmx32m -cp out "$cls" > "out/$cls.actual" 2>&1
    else
        "$JVM" -rt ../jre/lib/rt.jar -Xmx32m -cp out "$cls" > "out/$cls.actual" 2>&1
    fi
    if diff "out/$cls.expected" "out/$cls.actual" > "out/$cls.diff"; then
        echo "PASS $cls"
    else
        echo "FAIL $cls"; cat "out/$cls.diff"; fail=1
    fi
done
exit $fail
