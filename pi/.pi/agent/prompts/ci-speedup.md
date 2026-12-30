---
description: Speed up CI by 2x-4x via parallelization, caching, and runner evaluation, filing ranked "CI Win" PRs
---
I am tired of our CI being so slow. I know we can make it at least 2x faster. Aim for 4x.

Use the `mu3-ultracode` pattern (load the `mu3` skill and follow `recipes/orchestrator-loop.md` and `recipes/adversarial-review.md`) to track tasks in a unit DAG, run parallel worktree delegates, and review/refute findings before shipping.

Find places to break things up and parallelize. Use the T3 Code repo on GitHub for inspiration — they've managed to get releases across half a dozen platforms built in under 10 minutes.

If we're still on stock GitHub Actions or something similarly slow, evaluate faster platforms like Blacksmith and Depot to help speed things up even further.

Open PRs for the wins you find. Label each one "CI Win" at the top of the description, and clearly state the following near the top:

1. The immediate improvement, e.g. `2m31s -> 1m54s (x% reduction)`
2. Estimated time and cost savings over 30 days in the codebase, e.g. `30 days: 852 hours -> 205 hours (~$85 in savings)`
3. Risk associated with merging (`high`, `medium`, or `low`)

Rank all the PRs you open in your response to me, sorted by size of win and risk (high win, low risk at the top). If you find enough wins, ask me for permission and I'll let you start auto-merging the low-risk ones.
