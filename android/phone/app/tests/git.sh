#!/bin/sh
set -eu
deps=${1:-work/deps}
app=$(cd "$(dirname "$0")/.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/notes"
javac --release 11 -cp "$deps/*" -d "$tmp" "$app/NotesGit.java" "$app/tests/NotesGitTest.java"
java -Duser.home="$tmp" -cp "$tmp:$deps/*" dev.ckg.orgphone.NotesGitTest "$tmp/notes"
javac --release 11 -cp "$deps/*" -d "$tmp" "$app/LifeGit.java" "$app/tests/LifeGitTest.java"
java -Duser.home="$tmp" -cp "$tmp:$deps/*" dev.ckg.orgphone.LifeGitTest "$tmp"
