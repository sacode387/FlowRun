#!/usr/bin/env bash
# Builds the editor and copies it (JS, CSS, vendor files) into docs/static, which GitHub Pages serves.
# The Pages workflow runs this on every deploy; the JS is not committed.
# Run it from a normal clone: sbt-git can't load the build inside a git worktree.
set -euo pipefail
cd "$(dirname "$0")/.."

sbt demo/fullLinkJS

public=demo/src/main/public
mkdir -p docs/static/scripts
cp demo/target/scala-*/demo-opt/main.js demo/target/scala-*/demo-opt/main.js.map docs/static/scripts/
# no local paths in the source map
perl -pi -e "s|(file://)?\Q$PWD\E/||g" docs/static/scripts/main.js.map
cp "$public/flowrun.css" docs/static/
cp "$public"/vendor/* docs/static/vendor/

# the editor's HTML has to match the JS
sed -n '/<template id="flowrun-template">/,/<\/template>/p' "$public/index.html" > docs/_includes/flowrun-template.html
