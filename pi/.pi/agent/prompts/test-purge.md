---
description: Purge slow, flaky, and low-value tests using CI/session history, mu3 test-health upkeep, and before/after benchmarks
---
The tests in this repo are slow, flaky, and full of junk. I want a purge. I bet half of them could go and nobody would notice.

Use the `mu3-ultracode` pattern (load the `mu3` skill and follow `recipes/orchestrator-loop.md`, `recipes/test-health.md`, and `recipes/adversarial-review.md`) to track tasks in a unit DAG, run parallel delegates, and refute every trim/delete before shipping.

1. **Baseline first:** measure total test time, CI wall time, and how often CI fails for no good reason. Run the full suite 10 times to catch flakes.
2. **Protect valuable tests:** hunt through CI failures on real PRs and my local agent history (using the `museum` skill) over the last 30 days. Find tests that actually caught mistakes or prevented regressions and flag them as "good tests".
3. **Classify the rest:** use a wave of small, cheap agents to mark remaining tests as keep, trim, or delete — then run adversarial refutation on each trim/delete. Delete tests that can't fail, repeat what the types already prove, test the framework instead of our code, or check that a removed feature is still gone.

Don't come back until you have one PR with before and after numbers. If CI wall time didn't drop, find out what's holding it up and fix that too.
