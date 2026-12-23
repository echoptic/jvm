#!/bin/sh
# Usage: tests/run.sh [Class...]   (default: every tests/*.java except Bench)
# Compiles the tests for Java 8 and diffs the VM's output against
# tests/expected/<Class>.txt if present (Java 8 specific output), otherwise
# against a reference JVM on PATH. Each test runs six times: normally,
# only interpreted, compiled from the first call, compiled after a few
# calls, which mixes both kinds of frames the most, without compiling in
# the background, and with a collection every 8 KB, which moves whatever is
# not where the collector looks.
# JVM=<path> tests another executable, MODES=... other options (a comma
# separates those of one run).
cd "$(dirname "$0")" || exit 1
JVM=${JVM:-../target/release/jvm8}
MODES=${MODES:-"-Xmx32m -Xint -Xcomp -XX:CompileThreshold=3 -Xbatch -Xcomp,-Xmn8k"}
mkdir -p out
classes=${*:-$(ls *.java | sed 's/\.java$//' | grep -v '^Bench$')}
for cls in $classes; do sources="$sources $cls.java"; done
javac --release 8 -Xlint:-options -nowarn -d out $sources 2>&1 | grep -v "Picked up"

expect() {
    if [ -f "expected/$1.txt" ]; then
        cp "expected/$1.txt" "out/$1.expected"
    else
        env -u JAVA_TOOL_OPTIONS -u _JAVA_OPTIONS java -Dfile.encoding=UTF-8 -Dstdout.encoding=UTF-8 \
            -Dstderr.encoding=UTF-8 -cp out "$1" > "out/$1.expected" 2>&1
    fi
}
check() {
    out="out/$1$2"
    timeout 120 "$JVM" -rt ../jre/lib/rt.jar -Xmx32m $(echo "$2" | tr , ' ') -cp out "$1" > "$out.actual" 2>&1
    if diff "out/$1.expected" "$out.actual" > "$out.diff"; then
        echo "PASS $1 $2"
    else
        echo "FAIL $1 $2"
        cat "$out.diff"
        touch out/failed
    fi
}
rm -f out/failed
for cls in $classes; do expect "$cls" & done
wait
for mode in $MODES; do
    for cls in $classes; do check "$cls" "$mode" & done
    wait
done
[ ! -e out/failed ]
