#!/bin/sh
# Run the DistillIrrep tests. Optional arguments: TestID prefixes, e.g.
#   ./run_tests.sh project groups
# The last line printed is "N of N tests passed." when everything passes.
DIR=$(cd "$(dirname "$0")" && pwd)
WS=${WOLFRAMSCRIPT:-wolframscript}
if [ $# -gt 0 ]; then
  FILTER="testFilter = {$(printf '"%s",' "$@" | sed 's/,$//')};"
else
  FILTER=""
fi
"$WS" -code "$FILTER Get[\"$DIR/tests.wl\", CharacterEncoding -> \"UTF8\"]"
