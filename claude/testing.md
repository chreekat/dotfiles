# Testing rules

How tests earn their keep. These extend the rules in [CLAUDE.md](CLAUDE.md).

## Test the library, not a harness

A test is worth what it tells you about production code. The commonest way to
waste one is to build a harness -- a fake server, a simulated terminal, a
scripted driver, a mock of our own module -- and end up testing the harness.

- Call library functions directly: plain values in, plain values out. The ideal
  test is a few lines -- build an input, call the function, compare the result.
- Before writing any test infrastructure, ask what function you would call if
  it existed. If it doesn't, the missing seam is the finding: change the library
  to expose it (pull the decision out as a pure function; take the clock,
  filesystem or socket as an argument) instead of building scaffolding to reach
  code buried behind IO. Hard-to-test code is an architecture problem, not a
  tooling problem.
- Fakes stand in only for systems outside our control, and stay dumb: a recorded
  response, an in-memory store. Never mock our own code -- that removes the
  thing under test. A fake with logic of its own is untested code every test
  trusts.
- Smell test: would the test still pass if the code under it were stubbed out?
  If its assertions mostly read the harness's own state, or most of the diff is
  harness, stop and find the seam.
- Expected values come from the spec -- literals, a simpler oracle, a property
  -- never from re-running the algorithm under test inside the test.
- The shape this pushes toward: a pure core with light wiring at the very top.
  The wiring gets an integration test; everything else gets focused unit tests.

## Weighing a test

- A test is a cost as well as an asset: it runs on every change and pins
  whatever it asserts. Prefer few tests that each cover a distinct path. Prune
  or lighten one that duplicates coverage or ossifies a refactor; don't add one
  per message/variant when an existing test already covers the path.
- A test that drives TDD is the spec: write it as one, not as a probe of the
  implementation you're about to write.
- A test for a bug fix must fail on the unfixed code and pass on the fix --
  check both directions. A regression guard can justify more weight (a heavier
  setup, a slower repro) than a spec test, since it pins something that
  actually broke.
- Regression tests clustering in one region mark a fragile hotspot worth
  architectural attention.
- Judge a suite by orthogonality, library seams, few and light integration
  tests, and Arbitrary/shrink quality.

## Integration tests

- "Integration test" is reserved for testing the system's interaction with
  systems outside our direct control. Keep them few. When a behavior is
  reachable only through one, add the seam and move the test down.
- The best integration test is real usage and good logging.
- The final tests for a task, including integration tests, SHOULD be scripted
  and included in the repo.

## Mechanics

- Never use a fixed sleep/timer to synchronize a test. Sync on an observable
  event (await/poll with a bounded deadline). A timeout used as a deadline (fail
  if X hasn't happened by T) is fine; a sleep used as a guess is not.
- Synchronize on exactly what the assertion reads (the notice on screen, the
  trap installed), not on a nearby proxy flag that can land first.
- Every test must be parallelizable. A test that needs sequential execution is
  an emergency on par with flakiness (it usually IS latent flakiness: hidden
  shared state). Fix the test -- private dirs, scoped namespaces, injected
  clocks -- or question whether it belongs (wall-clock assertions are
  benchmarks, not tests); never just mark it sequential and move on.
- Capping a test's inputs (size, case count, concurrency) to make it faster is
  usually a smell: find out whose work is slow first. Make quadratic test
  construction linear, fix a production quadratic in production, and keep the
  full-size test as the proof.
- Pin complexity with an allocation bound ("under 32 MB for a 32 KB line"),
  not wall-clock time; it holds under any load.
- A generator's cost should be linear in QuickCheck's size, so a slow
  property's time is the code's, measurable per case.
- Measure the runner apart from the suite: `cabal test` spent 3.5s
  re-checking an up-to-date suite before the first test ran.
