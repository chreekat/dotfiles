# Haskell rules

Baseline rules for any Haskell work. These extend the rules in
[CLAUDE.md](CLAUDE.md).

- Always write shrinks for Arbitrary instances. If the type does not admit a
  good shrink, suggest how it could be modified to enable it.
- Write test suites with `tasty` and its providers (`tasty-hunit`,
  `tasty-quickcheck`, `tasty-golden`, ...), not `hspec`. A project already on
  another framework keeps it; ask before migrating.
- Do not improvise on version bounds. Use existing bounds if found in the
  project, otherwise ask me what they should be.
- Do not use show or read for serializing or deserializing. They are only for
  debugging.
- Never pipe `cabal build` to 'head'. Cabal does not handle SIGPIPE properly.
  You CAN pipe it to 'tail', however.
- Use four-space indent.
- Format with tilia. A new project gets a `tilia.toml` in its root:

      indentation = 4
      column-limit = 120
      leading-commas = true
      leading-arrows = true

  and runs `tilia check` in CI and in a pre-commit hook, for fast feedback.
  A project already on another formatter keeps it; ask before migrating.
- A new project uses the latest available language edition (e.g.
  `default-language: GHC2024`) and `cabal-version` (e.g. 3.18).
- Write qualified imports postpositive (`import Data.Map qualified as Map`),
  enabling `ImportQualifiedPost` in the cabal file's `default-extensions` if
  the language edition doesn't already. A project that writes them prepositive
  keeps doing so.
- Use diff-minimizing whitespace.
- Keep `.hsc` files as small as possible: only what needs hsc2hs (`#{const}`,
  `#{peek}`, `#{poke}`, `#{size}`, `#include`) goes in them, and the rest --
  logic, types, foreign imports that need no header constants -- lives in
  ordinary `.hs` modules. Formatters, HLS and other tooling don't handle
  `.hsc` well, so code in it goes unformatted and half-checked.
- Always work through cabal (or stack) with `cabal build`, `cabal run`, and
  `cabal test`. Avoid the habit of calling built binaries directly and running
  stale artifacts.
- An `errors.err` file in the project root means a ghcid/bhcid watcher is
  live: after editing, read `errors.err` instead of running `cabal build`.
  Its first line is a header, `ghcid: generation=N state=S started=T`; any
  line after it means the tree doesn't compile (`state=failed` means the
  startup command itself failed, and its output follows). The contents
  postdate your edit once `state` is not `loading` and `started` is later
  than the edit -- `T` sorts against `date -u +%Y%m%dT%H%M%S.%NZ` taken before
  editing. Loop on `inotifywait -q -t 2 -e close_write errors.err` until the
  header says so, never a sleep. (A ghcid without the header: non-empty means
  broken, and the next rewrite is the best sync available.)
- For exception handling and structured concurrency (synchronous vs
  asynchronous exceptions, bracket/withAsync for lifetimes, link vs race for
  supervision, the ExitCode footgun), follow
  [haskell-exceptions.md](haskell-exceptions.md). Read it before writing
  exception handlers or spawning threads.
- For memory growth, retention, and heap profiling (leak vs. costly-but-correct
  retention vs. non-heap RSS, the -s/-hT/-hi/ghc-debug ladder, measurement
  landmines), follow [haskell-space-leaks.md](haskell-space-leaks.md). Read it
  before profiling memory or adding strictness to fix a heap graph.
