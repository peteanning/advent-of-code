#!/usr/bin/env bash
# Create Aoc/DayNN.lean from the template and register it with Aoc.lean.
# If AOC_SESSION holds your adventofcode.com session cookie, the input is downloaded too.
#
#   ./scripts/scaffold.sh 3
set -euo pipefail

YEAR=2025
cd "$(dirname "$0")/.."

if [[ $# -ne 1 || ! $1 =~ ^[0-9]+$ ]]; then
  echo "usage: $0 <day>" >&2
  exit 1
fi
day=$((10#$1))
nn=$(printf '%02d' "$day")
file="Aoc/Day$nn.lean"
input="data/inputs/$nn.txt"

if [[ -e $file ]]; then
  echo "$file already exists" >&2
  exit 1
fi

sed "s/DayNN/Day$nn/g" scripts/template/DayNN.lean > "$file"
perl -pi -e "s/^(-- scaffold:imports)/import Aoc.Day$nn\n\$1/" Aoc.lean
perl -pi -e "s/^(\s*)(-- scaffold:days)/\$1($day, Day$nn.solution) ::\n\$1\$2/" Aoc.lean
echo "Created $file"

if [[ -e $input ]]; then
  echo "Input $input already exists"
elif [[ -n ${AOC_SESSION:-} ]]; then
  curl --fail --silent --show-error \
    --cookie "session=$AOC_SESSION" \
    --user-agent "aoc-lean-scaffold (personal use)" \
    "https://adventofcode.com/$YEAR/day/$day/input" -o "$input"
  echo "Downloaded $input"
else
  touch "$input"
  echo "Created empty $input; paste your input from https://adventofcode.com/$YEAR/day/$day/input"
fi

echo "Next: open $file, paste the example into \`sample\`, then run \`lake test\` and \`lake exe aoc2025 $day\`"
