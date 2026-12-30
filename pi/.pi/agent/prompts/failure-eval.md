---
description: Mine fleet session history for recurring agent failures, build a reproducible eval, and iterate on prompts/skills/tools
---
Go through my entire session history across the fleet (using the `museum` skill), find the recurring failure cases that keep popping up, and turn them into an eval we can use to improve the tooling in this project.

Use the `mu3-ultracode` pattern (load the `mu3` skill and follow `recipes/orchestrator-loop.md` and `recipes/adversarial-review.md`) to track tasks in a unit DAG, run parallel worktree delegates, and review/refute findings before shipping.

We should be able to recreate the specific failure points our agents ran into — with the skills, tools, system prompt, `CLAUDE.md`, and `AGENTS.md` all included — in a simple-to-edit test environment.

Once you have extracted these cases into an eval, confirm that they still fail the same way they did in real-world usage (establish the failing baseline).

Once the baseline fails as expected, iterate on the system prompts, skills, and tools to drive the eval score as high as possible.
