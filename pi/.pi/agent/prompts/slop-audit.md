---
description: Deep codebase slop audit with subagents, adversarial refutation, and deduplicated report (read-only)
---
I'm sending you deep on a slop audit. Use a workflow with tons of subagents. Leave no stone unturned.

Use the `mu3-ultracode` pattern (load the `mu3` skill and follow `recipes/orchestrator-loop.md` and `recipes/adversarial-review.md`) to track tasks in a unit DAG, run parallel delegates, and review/refute findings.

1. Search the web for real examples of the junk LLMs add to codebases and turn them into a catalog: tests that can't fail, wrappers that do nothing, comments that repeat the code, "legacy" support nobody needs, handling for cases that can't happen, the same logic written three times.
2. Read every source and test file in full against that catalog. No sampling.
3. Give every finding to a second agent whose job is to prove the code is needed. Imports aren't the only callers. Check config, entry points, build scripts, dynamic loading, and anything other people install or fork.
4. Merge duplicates so each line is only counted once.

Don't change any code yet. Come back with the types of slop, where they are, how many lines can go, how risky each group is, and any real bugs you found along the way.
