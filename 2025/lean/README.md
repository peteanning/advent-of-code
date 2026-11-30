# aoc2025

Advent of Code 2025 in Lean 4, laid out like the Rust template used for 2021 and 2022.

## Commands

| Command | What it does |
|---|---|
| `./scripts/scaffold.sh 3` | Creates `Aoc/Day03.lean` from the template, registers it and creates `data/inputs/03.txt` |
| `lake test` | Builds every day, which runs every `#guard` test against the example inputs |
| `lake exe aoc2025 3` | Runs both parts of day 3 against `data/inputs/03.txt` and prints the answers with timings |

To download inputs automatically, save the value of the `session` cookie from adventofcode.com in `~/.config/aoc/session`:

```bash
mkdir -p ~/.config/aoc && chmod 700 ~/.config/aoc
pbpaste > ~/.config/aoc/session && chmod 600 ~/.config/aoc/session
```

The `AOC_SESSION` environment variable, if set, is used instead of the file. The cookie expires after a while; if downloads start failing, copy it again.

## Layout

- `Aoc/DayNN.lean`: one file per day, holding the example input, `partOne`, `partTwo` and the tests.
- `Aoc/Util.lean`: shared parsing helpers (`lines`, `blocks`, `words`, `nats`).
- `Aoc.lean`: imports each day and lists them for `Main`. The scaffold script edits it.
- `data/inputs/`: puzzle inputs. These are not committed.

## Workflow for a day

1. Run `./scripts/scaffold.sh N`.
2. Paste the example from the puzzle page into `sample`.
3. Change the first `#guard` to the expected answer, for example `#guard partOne sample = some 24000`.
4. Write `partOne`. Use `#eval partOne sample` to see results in the editor as you type.
5. When the guard passes, run `lake exe aoc2025 N` for the real answer. Repeat for part two.
