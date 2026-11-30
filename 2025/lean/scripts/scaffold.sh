#!/usr/bin/env bash
# Create Aoc/DayNN.lean from the template and register it with Aoc.lean.
# The input is downloaded too if your adventofcode.com session cookie is in AOC_SESSION
# or in ~/.config/aoc/session (AOC_SESSION wins if both are set).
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
  # Leave the day alone, but still fetch a missing input (useful after a failed download).
  echo "$file already exists; leaving it unchanged"
else
  sed "s/DayNN/Day$nn/g" scripts/template/DayNN.lean > "$file"
  perl -pi -e "s/^(-- scaffold:imports)/import Aoc.Day$nn\n\$1/" Aoc.lean
  perl -pi -e "s/^(\s*)(-- scaffold:days)/\$1($day, Day$nn.solution) ::\n\$1\$2/" Aoc.lean
  echo "Created $file"
fi

session=${AOC_SESSION:-}
session_file="${XDG_CONFIG_HOME:-$HOME/.config}/aoc/session"
if [[ -z $session && -r $session_file ]]; then
  session=$(tr -d '[:space:]' < "$session_file")
fi

if [[ -e $input ]]; then
  echo "Input $input already exists"
elif [[ -n $session ]]; then
  # Pass the cookie on stdin so it does not appear in the process list.
  if printf 'Cookie: session=%s\n' "$session" | curl --fail --silent --show-error \
      --header @- \
      --user-agent "aoc-lean-scaffold (personal use)" \
      "https://adventofcode.com/$YEAR/day/$day/input" -o "$input"; then
    echo "Downloaded $input"
  else
    rm -f "$input"
    echo "Download failed; your session cookie may have expired. Update it and run this again." >&2
  fi
else
  touch "$input"
  echo "Created empty $input; paste your input from https://adventofcode.com/$YEAR/day/$day/input"
  echo "(Put your session cookie in $session_file to download inputs automatically.)"
fi

echo "Next: open $file, paste the example into \`sample\`, then run \`lake test\` and \`lake exe aoc2025 $day\`"
