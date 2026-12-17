# Agent Skills

Shared agent skills following the [Agent Skills standard](https://agentskills.io).

## Distribution

This is a package: skills live at `.agents/skills/<name>/` so the in-package path mirrors `$HOME`. `./dotfiles-sync --apply` links each `<name>/` into `~/.agents/skills/<name>` as a single directory symlink (a `bundle_dirs` package, so each skill links as an opaque bundle and vendored `README`/`LICENSE` files ride along). Pi and other generic agents read that path natively. Edits propagate live.

Skills are auto-discovered and can be invoked explicitly with `/skill:name` or loaded automatically when the agent detects a matching task. Every auto-loadable skill's description sits in every system prompt; skills with `disable-model-invocation: true` (`technical-writing`, `wait-what`) stay out of it and load only via `/skill:name`.

## Zen Of These Skills

The repo pillars ([root `README.md`](../README.md#zen-of-this-setup)) apply here
too — *each piece earns its place*, *every line is understood*. These are the
skill-specific ones, extracted from the calls actually made during the
2026-08 audit. Read before vendoring anything.

1. **A skill is discipline, not capability.** The model can already code. A
   skill earns its slot by changing *how* it works — a habit, a gate, a refusal.
   Skills that add domain knowledge age badly and are usually a doc, an
   extension, or a CLI instead.
2. **Every skill must be runnable here.** Prose describing a tool the harness
   doesn't have is worse than nothing: it burns context, then dead-ends.
   `council` sat broken for months calling a `Task` tool pi has never had
   (it now runs its members through harness subagents / `delegate_task`).
   Check the primitives before vendoring, not after.
3. **Orchestration belongs to `mu3`.** See below. Skills that bundle their own
   fan-out reimplement it in prose and lose the task graph.
4. **Trigger overlap is the real cost, not disk.** Two skills answering
   "review this" means neither reliably wins. Prefer one good skill plus a
   cross-link over two competing ones — which is why `ponytail-review` and
   `ponytail-audit` are skipped while `ponytail` is kept.
5. **Backport the idea, don't vendor the skill.** When something popular
   overlaps 80%, take the 20% that's new and put it where it belongs.
   Karpathy's *Surgical Changes* became six lines in `ponytail`; `grill-me`'s
   two good habits became two bullets in `brainstorm`.
6. **Usage is evidence, not ground truth.** Load rates track the model: on the
   same project and briefs, workers on gpt-5.6-sol loaded `ponytail` in 96%
   of sessions and claude-opus-5-5 in 1% (`verification-before-completion`:
   89% vs 0%). Many loads are not a person asking either: 73% of gpt-5.6-sol's
   direct `ponytail` loads were reviewer panes. So split counts by model and
   by worker/delegate/interactive, and keep a skill for an effect you can see in
   the sessions, not for its load count. The data is the museum archive of every
   pi session (the `museum` skill, from the `npm:@mu-crew/museum` pi package); `usage-audit.py` below counts it.
7. **Vendored means re-syncable.** Pin the upstream commit in the table below
   and watch upstream: the 2026-10 re-sync pulled a real TDD rule from upstream
   `5bf4e78`. Local forks that cut or rewrite upstream text are fine when
   attributed: mark each change with a `<!-- local` comment
   (`<!-- local addition -->` or `<!-- local: what and why -->`) and say what
   changed in the table row, so a re-sync can re-apply it.
8. **Write down the rejections.** "Why don't we have the 175k-star skill?"
   should cost one table lookup, not another full survey. *Deliberately not
   vendored* is documentation that earns its keep.
9. **Cross-link at decision points.** A `## Related` row earns its place by
   redirecting work — *when* to jump, not *that* something adjacent exists.
   "See also" lists get skipped.
10. **Skills are prompts, so they get edited like prose.** Concrete examples
    beat abstract rules; a wrong example is worse than none (`commit` taught a
    subject-line style the repo doesn't use). Match the target's real
    conventions — read `git log` before writing a commit skill.

## Delegation is `mu3`'s job

Skills here provide **single-agent discipline** — how one agent behaves in one
context. Multi-agent work is a separate layer, and this machine has a
preference order:

| Need | Use |
|------|-----|
| Long-lived crew, multi-phase or review-gated work, parallel tracks, anything that must survive compaction | [`mu3`](https://github.com/mu-crew/mu3) — the default in T3 Code |
| A one-shot helper, no DAG | T3 `delegate_task` (or the harness's native subagent tool) |
| A multi-agent *pattern*: refute, review panel, tournament, loop-until-done, ultracode | `mu3`'s prompts (`/mu3-review`, `/mu3-tournament`, `/mu3-until`, `/mu3-ultracode`, …) and the recipes of its skill — skills here link to them, never copy them |

`mu3` ships its skill and `/mu3-*` prompts via `mu3 init` (installed by
`crew-init`), not vendored here. **Skills that bundle their own orchestration are not vendored** — they
duplicate `mu3` in prose and lose the unit DAG, review gates, and landing proof.
See *Deliberately not vendored* below.

## Skills

### Locally authored vs vendored

Locally authored skills carry a `version:` field in their frontmatter; vendored
skills do not. From the repo root,
`grep -L '^version:' skills/.agents/skills/*/SKILL.md` lists the vendored set.
The vendoring table below is the authoritative list.

### Sync procedure

For re-syncing a vendored skill, or evaluating a new one. Upstreams are cloned
under `~/hacking/<name>/` — diff against those, not the network.

| Clone | Watch | Feeds |
|-------|-------|-------|
| `~/hacking/mattpocock-skills` | `skills/` | `writing-for-agents`; backports into `brainstorm`, `systematic-debugging`, `test-driven-development`, `code-reviewer`, `wait-what` |
| `~/hacking/superpowers` | `skills/` | `receiving-code-review`, `systematic-debugging`, `test-driven-development`, `verification-before-completion`; backports into `brainstorm` |
| `~/hacking/cursor-plugins` | `pstack/skills/` | `technical-writing`; backports into `brainstorm`, `code-reviewer`, `systematic-debugging`, `test-driven-development`, `verification-before-completion`, `writing-for-agents`. Huge (~60 skills, mostly app code): diff `git log --stat <pin>..HEAD -- pstack/skills`, and list new skill dirs, before reading anything |
| `~/hacking/LifeOS` | `LifeOS/install/skills/Council` | `council` |
| `~/hacking/ponytail` | `skills/ponytail` | `ponytail` |
| `~/hacking/tstack` | `skills/` | [t3dotgg/tstack](https://github.com/t3dotgg/tstack) (MIT) @ `b4260d8` — surveyed 2026-12-17. Overlaps `mu3` hard; useful bits landed in mu3 recipes + one skill backport. **Keep watching** for future additions (mu3 recipes or skill backports). See *tstack* below |

```bash
cd ~/hacking/<upstream> && git pull && git log --oneline -1   # pin the commit
diff -r ~/hacking/<upstream>/<path> skills/.agents/skills/<name>/
```

1. **Diff first.** Local patches are marked with a `<!-- local` comment and
   listed in the vendoring table. Re-apply them on top of new upstream text; don't
   merge upstream into a locally-edited file.
2. **De-Claude.** Grep every candidate for `~/.claude`, `subagent_type`,
   `Task(`, `curl localhost:*/notify`, `superpowers:`, `your human partner`,
   and slash commands the harness lacks. Zen #2: if it can't run, it doesn't go
   in.
3. **Check the frontmatter.** `name` must match the directory; description
   under 1024 chars. Drop upstream `version:` unless it's theirs.
4. **Check trigger overlap** against installed skills. Overlap → backport the
   delta (zen #5), don't add a competitor (zen #4).
5. **Link and verify:** `./dotfiles-sync --apply && make check-all`. A full
   `--apply` also prunes links for deleted skills; a package-scoped one won't.
6. **Record it.** Update the vendoring table with the new commit, and add a row
   to *Deliberately not vendored* for anything rejected (zen #8).

To re-run the usage audit behind keep/delete calls (zen #6), run
[`usage-audit.py`](usage-audit.py) from the repo:

```bash
skills/usage-audit.py | sort -k1,1nr | head -30
```

It reads the museum store from `~/.config/museum/config.toml` (over ssh when
`[store] host` is set) plus this machine's `~/.pi/agent/sessions`, and prints
sessions per skill × model × kind. A load is a `read` call on
`…/.agents/skills/<name>/SKILL.md`; reads of the `dotfiles/skills/` copy are
edits and are skipped. Kind is `worker` (mu workspace), `delegate` (first user
message starts "You are reviewing"), or `interactive`. Discount recently linked
skills and the sessions doing the counting.

| Skill | Upstream | Notes |
|-------|----------|-------|
| `technical-writing` | [cursor/plugins pstack](https://github.com/cursor/plugins/tree/main/pstack) (MIT) @ `d0ef80d` | Upstream `skills/technical-writing`. Keeps upstream's `disable-model-invocation: true`, so it is user-invoked (`/skill:technical-writing`): a 2026-10 restore (panel H3), after auto-loaded workers pushed the swayward docs voice formal. Local: commit messages stay with `commit`; marked `## Related` rows route agent-facing documents to `writing-for-agents` and commits to `commit`. **2026-12-17 HOLD** at `d0ef80d` (HEAD `21fd23b` cuts 1636→747 words and drops examples). Local: `file-pr` opener anti-example (problem first, not deleted-symbol inventory) from tstack @ `b4260d8` |
| `council` | [danielmiessler/LifeOS](https://github.com/danielmiessler/LifeOS) `LifeOS/install/skills/Council` | Upstream v1.1.20 @ `47df8ee` (unchanged at `5e2f2e8`, re-checked 2026-10-27). **De-Clauded**: dropped the voice-notification curl, the `~/.claude/LIFEOS/` customization path, the execution-log JSONL, and the RedTeam cross-references; `name` lowercased to match the directory. Upstream's `subagent_type: general-purpose` calls became the *Running the members* section: harness subagents (`delegate_task` / native Agent) per member per round, in-context when absent; long crews via `mu3`. Also fixed upstream's bare `CouncilMembers.md` / `SKILL.md` references inside `Workflows/` to `../`; Integration points at mu3's `/mu3-tournament` / `/mu3-review`. 2026-10 (panel H3): description cut to explicit council/debate requests; "weigh options", "deliberate", "pros and cons" and "what would experts say" stole ordinary trade-off questions |
| `ponytail` | [DietrichGebert/ponytail](https://github.com/DietrichGebert/ponytail) (MIT) | Synced @ `09c434a` (Ponytail 5: rebuilt rules, ~1200 → ~600 words, adds *Before you write* scope listing). One local addition: a trimmed *Touch only what you must* section adapted from [forrestchang/andrej-karpathy-skills](https://github.com/forrestchang/andrej-karpathy-skills) (MIT) — upstream's "keep the structure" covers architecture, not the lines next to your change. 2026-10 (panel H1): description narrowed to explicit triggers (upstream says "Use on ANY coding task"); active for the task it was invoked on, not every response; switch is `/skill:ponytail lite\|full\|ultra`; the "ONE runnable check" mandate defers to `test-driven-development`'s selection gate and the repo's test policy; "pair with Caveman" dropped. Upstream also ships five sibling skills (`-review`, `-audit`, `-debt`, `-gain`, `-help`), deliberately not vendored — see below |
| `writing-for-agents` | [mattpocock/skills](https://github.com/mattpocock/skills) (MIT) `skills/productivity/writing-for-agents` @ `6fd9479` | Plus `SKILL-MECHANICS.md`. Local: dropped the `CLAUDE.md` mentions, added the pstack enforcement ladder, and routes human-facing prose to `technical-writing` and mu worker briefs to mu's `recipes/brief.md`. Related: `technical-writing` is user-invoked. Upstream's `agents/openai.yaml` is Codex-plugin metadata, not vendored |
| `receiving-code-review` | [obra/superpowers](https://github.com/obra/superpowers) (MIT) @ `2ce8aa1` | Local: "your human partner" → "the user"; two quoted-maxim attributions rewritten as standalone rules |
| `systematic-debugging` | [obra/superpowers](https://github.com/obra/superpowers) (MIT) @ `2ce8aa1` | Plus `root-cause-tracing.md`, `condition-based-waiting.md` + example, `find-polluter.sh`. Local fork, every change marked. Backported from mattpocock `diagnosing-bugs`: the tight-feedback-loop Phase 1 (formerly an Iron Law addition) and ranked falsifiable hypotheses. 2026-10 (panel H2, ~2000 → ~1050 words): cut Iron Law, When to Use, Phase 2 (its diff-against-a-working-example became a Phase 1 bullet), Red Flags, user Signals, Rationalizations, Quick Reference, "No Root Cause", the three-fixes rule (now one line: repeated failed fixes mean the root-cause model is wrong), and `defense-in-depth.md`. The loop-first rule is now "strongest practical reproduction or evidence loop; if none, say so and work from logs and traces". Phases renumbered 1-3; the Phase 3 check is a test when cheap, else the closest executable check |
| `test-driven-development` | [obra/superpowers](https://github.com/obra/superpowers) (MIT) @ `2ce8aa1` | Plus `writing-good-tests.md` and earlier retargeting. Local fork, every change marked. Selection gate adapted from pstack `tdd` @ `60c641e`, which rewrites upstream's always-TDD stance: require red-first for requested TDD or cheap bug tests, otherwise use the closest meaningful executable check. Seams, vertical slices and horizontal slicing from mattpocock `tdd`. 2026-10 (panel H2, ~2000 → ~1100 words): cut Iron Law (one sentence in the Overview), "delete means delete", dot graph, Rationalizations, Red Flags, Bug Fix example, Verification Checklist, When Stuck, Final Rule; code pairs and the quality table condensed to prose. Kept the gate, seams, Verify RED/GREEN, and the project's-suite rule. Related points at `code-reviewer`'s Tests section |
| `verification-before-completion` | [obra/superpowers](https://github.com/obra/superpowers) (MIT) @ `2ce8aa1` | 2026-10 (panel H2, ~1200 → 600 words): cut Iron Law, Red Flags, Rationalization Prevention, Key Patterns, When To Apply. The Gate's RUN step says "fresh for the artifact as it is now" instead of upstream's "run in this message". Kept *Common Failures* (three rows local). Related points at `code-reviewer`'s Tests section. Local pstack @ `60c641e` backport: name and prove the safety invariant for risky indirect changes, or label it unproven. Plus a Muse Code backport (2026-09): *Could the Check Have Failed?* — self-built oracles, the run that disagreed, tuned conditions, proxy evidence, read-only verification. Its sibling rule (*a refusal is a result, don't bypass it*) went to a `refusal` pi extension, removed 2026-11: 0 true positives against ~20 false ones in 881 sessions (generic `-n`/`-f`, gate words in ordinary output), and real `--no-verify` use was pre-emptive, never a retry |

### Planning & Execution

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:brainstorm` | "brainstorm", "design a feature", "think through an idea" | Work a decision tree in dependency-ordered rounds, then write an approved spec at `docs/specs/`. A fresh-delegate builder check reads the spec before handover. Hard gate: no code before the user approves a design. Skip genuine one-liners with no design question. Long multi-phase work after the spec goes to `mu3` |

### Version Control

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:commit` | "commit", "make a commit", "commit my changes" | Detect the active VCS (jj before git, then hg), draft a message matching the repo's prevailing style, commit non-interactively. Heavy on jj traps: editor hangs (`ui.editor` beats `$EDITOR`), the post-commit working-copy gotcha; undo and conflicts in `jj-recovery.md` |

### Writing

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:technical-writing` | **User-invoked: `/skill:technical-writing`**, for human-facing docs, RFCs, READMEs, or PR descriptions | Diátaxis, Google developer style, Simplified Technical English, and Global English for tutorials, how-tos, reference, explanations, RFCs, READMEs, and PR descriptions |
| `/skill:wait-what` | You stopped following a reply. **User-invoked only** — type it | Re-pitch the last message: add the skipped premise, flatten the structure, keep every path/command/number verbatim. Simpler, not shorter |
| `/skill:writing-for-agents` | Creating or editing a skill, or modifying `AGENTS.md` | Prose agents read: context pointers, progressive disclosure, completion criteria, the no-op hunt, and an enforcement ladder that moves recurring constraints out of prose when code can own them |

### Code Quality

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:code-reviewer` | Asked to review code or tests | Find dead code, duplication, unnecessary complexity, leakage, temporal decomposition, reader-held state, and prose constraints code should enforce. Its Tests section catches excessive mocking, fake and weak assertions, and runs a mental mutation check |
| `/skill:test-driven-development` | Explicit TDD requests, or bugs with a cheap meaningful local test | Red-green-refactor when selected; otherwise state why a new test would be weak or expensive and use the closest executable verification |
| `/skill:systematic-debugging` | Any bug, test failure, or unexpected behaviour | Three-phase root-cause discipline: build the strongest feedback loop you can, rank falsifiable hypotheses, then fix at the source. No fixes before investigation |
| `/skill:receiving-code-review` | Getting review feedback, before acting on it | Verify before implementing. Kills performative agreement ("You're absolutely right!") and blind implementation |
| `/skill:verification-before-completion` | About to claim something works | Evidence before claims. For risky indirect changes, name and prove the safety invariant against real code or a running artifact, or call it unproven |

### Multi-Agent

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:council` | Explicit "council", "debate", "multi-agent debate", "multiple expert perspectives" | Multi-agent collaborative-adversarial debate with visible transcripts. For choosing among many candidates or attacking findings, `/mu3-tournament` / `/mu3-review` fit better |

### Simplicity

| Skill | Trigger | Description |
|-------|---------|-------------|
| `/skill:ponytail` | "ponytail", "be lazy", "yagni", "simplest/minimal solution", "do less", complaints about over-engineering or bloat, or a change adding a new abstraction or dependency | Forces the laziest solution that works: YAGNI, stdlib/native first, shortest diff. Levels: lite, full, ultra; lasts for the task |

## Deliberately not vendored

### superpowers — the orchestration half

`obra/superpowers` ships 14 skills. Four are here; the rest are skipped, and
most of them for one reason: **they are an orchestration stack, and `mu3` is the
orchestrator on this machine.**

| Skipped | Why |
|---------|-----|
| `subagent-driven-development` (503 lines) | Fresh-subagent-per-task with two-stage review gates. That is `mu3`'s implement → review → land flow as prose instead of a unit DAG with gates and landing proof |
| `dispatching-parallel-agents` | Parallel fanout over independent tasks — `mu3` waves / parallel units |
| `requesting-code-review` | A reviewer-subagent prompt template. `mu3` / T3 `delegate_task` spawn review runs directly |
| `executing-plans` | Superseded by `brainstorm`'s handoff toward `mu3` for multi-phase work. Its own text says to prefer `subagent-driven-development` when subagents exist |
| `using-git-worktrees` | `mu3` / T3 own worktree isolation; this repo is jj-first, and the skill is git-only |
| `finishing-a-development-branch` | Git-branch-and-PR integration flow. Doesn't fit a jj working-copy model |
| `using-superpowers` | Bootstrap telling the agent how to find superpowers skills. Pi discovers `~/.agents/skills/` natively |
| `writing-skills` (679 lines) | Meta-skill for authoring skills. Real, but 679 lines of context for something done a few times a year — read it from `~/hacking/superpowers/` when actually writing one |

The kept four (`test-driven-development`, `systematic-debugging`,
`receiving-code-review`, `verification-before-completion`) share a property: all
are **single-agent discipline**. They change how one agent behaves in one
context, need no dispatch primitive, and so compose with `mu3` instead of
competing with it — including inside a delegated worker.

### Surveyed and skipped (2026-08)

A scan of the high-star skill lists for anything overlapping this set. Most of
what's popular is domain capability (UI design, browser automation, docs
fetching) rather than engineering discipline; these are the ones close enough
to be worth a decision.

| Skill | Stars | Verdict |
|-------|-------|---------|
| [cursor/plugins pstack](https://github.com/cursor/plugins/tree/main/pstack) skills @ `60c641e`, re-surveyed @ `519d36a` (2026-10-27) | — | **Partly taken.** Added `technical-writing`; merged compact `unslop` with the stronger existing cleanup machinery; backported caller-first design, the cheap-test TDD gate, design-shape review checks, blast-radius invariants, and the enforcement ladder. Skipped `poteto-mode`, `arena`, `swarm`, `interrogate`, `reflect`, setup/model routing, worktree/Graphite flows, and multi-model review because they rely on Cursor primitives or duplicate `mu`. Skipped `bro` because `wait-what` owns that decision. Skipped `how`, `why`, `teach`, `recall`, verification-skill generators, TypeScript guidance, and standalone principle skills because they add capability, environment-specific integration, or overlapping instructions rather than a distinct discipline **2026-10-27 re-survey (all 58 skills, four parallel reviewers):** no new skill, no re-sync. Upstream's edits since `d0ef80d` to `technical-writing`, `unslop`, `tdd` and the principle leaves are mostly token cuts that drop the reasons behind rules, so the pins stay; our `blast-radius` *unproven* label is now stricter than upstream. Backported, each marked `519d36a`: `principle-fix-root-causes` (legitimate-state test, always-on signal) and `principle-attack-the-premise` into `systematic-debugging`, plus `statechart`'s replay-the-counterexample rule; `create-/maintain-formal-verification-skill` (break the guarded code once; a stale pass), `create-verification-skill`'s stand-in-vs-target delta, and `principle-explain-the-number` into `verification-before-completion`; `architect`'s two-ways and hand-synced-list red flags and `principle-make-operations-idempotent` into `code-reviewer`; `principle-test-behavior-not-implementation` into `writing-good-tests.md` and `code-reviewer`; `correct`'s ratchet, named-replacement and prove-it-fails rules into `writing-for-agents`. Skipped: `sharpen`, `in-your-own-words` (`wait-what`), `benchmark-checklist` (domain playbook; its core is explain-the-number), `statechart` (Java + TLA+; proptest/kani fit swayward better), the formal and app verification-skill generators (capability, Cursor paths), `ketchup`/`ketchup-video` (thin need, render pipeline), `make-bot-ui`, `poteto-help`, `setup-pstack` (Cursor-only), and the rest of the earlier skips, whose diffs are prose tightening and model-routing moves. `swarm`, `arena` and `reflect` ideas belong to mu's recipes, not here |
| [`andrej-karpathy-skills`](https://github.com/forrestchang/andrej-karpathy-skills) | ~175k | **Partly taken.** Four rules: *Think Before Coding* ≈ `brainstorm`, *Simplicity First* ≈ `ponytail`, *Goal-Driven Execution* ≈ `test-driven-development` + `verification-before-completion`. Only *Surgical Changes* had no home — adapted into `ponytail`. Also it's a `CLAUDE.md`, always-on by design, which is a worse fit than a triggered skill |
| Watchdog-style reminder prompts | — | **Partly taken** (2026-09). A pattern where a cheap side agent watches the main one and can inject a single corrective note. Taken as three backports rather than a vendored skill (zen #5), each at the rung the enforcement ladder gives it: oracle-independence and read-only verification are judgment, so prose in `verification-before-completion`; handback-vs-stalling and *Latest user intent wins* are judgment about a dialogue, so prose in `brainstorm`; the bypassed-refusal rule was code in a `refusal` pi extension, since removed for false positives. `goal.ts` already was Muse's goal-reminder, arrived at independently — `agent_end`, a bounded transcript, a fast model with no tools, schema-forced verdict, host-authored note. **The architecture is skipped**: it is orchestration (zen #3 → `mu`), pi has no such primitive (zen #2), and re-sending the conversation on every check is expensive enough to dominate a session's token cost. One detail worth keeping if `mu` ever grows a watchdog: the watcher should not author the note text — a single fixed note cannot stack into noise, and a wrong reminder teaches the agent to ignore the next one |
| Context-packing plugin | — | Skipped. Context infrastructure, not discipline (zen #1): per-turn relevance+novelty scoring packs the window to a budget instead of waiting for compaction, parking bulk to disk with byte-exact recall. Reportedly cuts billed tokens while improving recall of detail mentioned once in a long session. Needs a message-transform hook (opencode's `experimental.chat.messages.transform`) that pi does not expose — zen #2. Revisit if pi gains one |
| [`mattpocock/skills`](https://github.com/mattpocock/skills) `grill-me` / `grilling` | ~200k repo | **Partly taken**, twice. First pass took the recommended-answer-per-question and answer-from-the-repo refinements. Re-checked @ `84fdeff`: `grilling` had since become a **design tree** worked in **rounds** — ask the whole *frontier* (decisions whose prerequisites are settled) at once, recompute, repeat, done when the frontier is empty. That replaced `brainstorm`'s strict one-question-per-message rule, which was paying round-trips to re-derive an ordering the tree already encodes. `grill-me` and `grill-with-docs` are thin aliases into it |
| `mattpocock/skills` `handoff` | — | Skipped. Pi ships a `handoff` **extension** (`examples/extensions/handoff.ts`) that forks a real session — strictly better than a skill that writes a markdown file |
| `mattpocock/skills` main flow (`to-spec`, `to-tickets`, `implement`, `triage`, `wayfinder`) | — | Skipped. An issue-tracker-shaped pipeline needing `setup-matt-pocock-skills` per repo. Overlaps `brainstorm` → `mu` and assumes GitHub/Linear |
| `superpowers` `writing-skills` | — | Skipped. 679 lines for something done a few times a year — read it from `~/hacking/superpowers/` when actually writing one. (mattpocock's `writing-great-skills` was rejected alongside it on the same size grounds; it has since been rewritten to 81 lines as `writing-for-agents` and is now **vendored** — see the table above) |
| `mattpocock/skills` `diagnosing-bugs`, `tdd`, `code-review` | — | **Partly taken.** Three backports rather than three competing skills (zen #4): the tight-feedback-loop Phase 1 and ranked-falsifiable-hypotheses fix into `systematic-debugging`, pre-agreed seams and the horizontal-slicing anti-pattern into `test-driven-development`, and the Fowler smell baseline into `code-reviewer`. Skipped from `code-review`: the Standards/Spec two-axis split and its parallel sub-agents — no issue tracker here, and the fan-out is `mu`'s |
| `superpowers` v7 `brainstorming` @ `2ce8aa1` | — | **Partly taken** (2026-10-27) into `brainstorm`: the builder check (a fresh delegate reads the spec as a builder who cannot ask the author; answers sorted into answered / minor / theirs), "what you filled in is your call, not theirs", and short specs for small changes. Skipped: one question per message (conflicts with frontier rounds), the visual companion, spikes past the gate, and the `writing-plans` handoff |
| `mattpocock/skills` @ `59db609` one-liners | — | **Taken** (2026-10-27): grilling's "word each question so yes accepts the recommendation" into `brainstorm`; diagnosing-bugs' "diff to prove a forced mutation landed" and tdd's "what each seam catches and misses" into `test-driven-development` |
| `mattpocock/skills` `retro`, `domain-modeling`, `to-questionnaire`, `writing-beats`/`-fragments`/`-shape`, `loop-me`, `chief-of-staff`, `ask-matt`, `implement-spec` | — | Skipped (2026-10-27). `retro` (session retrospective proposing environment fixes: checks over rules, lean AGENTS.md, tool economy) is the closest call: if wanted, it is a mu recipe over museum, not a skill. The rest are capability, tracker/TS-specific, a router over his own set, or orchestration (`mu`) |
| `mattpocock/skills` `codebase-design`, `improve-codebase-architecture`, `prototype`, `wizard`, `teach`, `research`, `resolving-merge-conflicts` | — | Skipped. Capability, not discipline (zen #1). `research` dispatches a background agent (`mu`'s job); `improve-codebase-architecture` renders a Tailwind/Mermaid HTML report and depends on a `CONTEXT.md` this repo doesn't keep; `resolving-merge-conflicts` is 14 lines of git-only flow in a jj-first repo |
| `code-simplifier`, `pr-review-expert`, `tech-debt-tracker` | various | Skipped. `code-reviewer` + `ponytail` cover this ground and are actually used |
| Frontend Design, UI/UX Pro Max, Vercel React/design rules, theme-factory | 90k+ | Not applicable. No frontend work in this repo |
| Claude Mem, Context7, Supermemory, Skill Seekers | various | Skipped. Memory/doc-fetching infrastructure, not discipline. `mu` task notes already survive compaction |
| `agent-browser`, `playwright-skill`, `webapp-testing` | 14k+ | Skipped. Nothing to browser-test here |

### The "say it simpler" genre

Surveyed when `wait-what` was written. Two upstreams were worth reading, neither
worth vendoring — the result is the distilled local `wait-what` above (zen #5).

| Skill | Verdict |
|-------|---------|
| [`luchasarie/bro-skill`](https://github.com/luchasarie/bro-skill) (MIT) @ `01e51f8` | **Partly taken.** Its two real contributions — *facts survive verbatim* and *simpler, not shorter* — are rules in local `wait-what`. Skipped: the "light bro flavor" rule (noise), the same-language rule (default behaviour on an English-only host), the PT-BR examples, and a four-tool `install.sh` that `dotfiles-sync` replaces |
| `mattpocock/skills` `wait-what` | **Partly taken.** The *mechanism* is right and is the one kept: name the **listener's** state, not the output. "Be concise" makes the model clip words and lose you; "wait, you lost me" makes it back up. Also its stay-tiny discipline — a 400-line concision skill still leaves the model verbose, because the model reads the volume, not the plea. Skipped: `CONTEXT.md` (not a convention here — retargeted to `AGENTS.md`) and ASD-STE100 Simplified Technical English, a controlled-language spec the model only half-knows. Its doc's "how far back to go" note was promoted into the skill body, where it's load-bearing |
| [`DreambigOu/ELI5`](https://github.com/dreambigou/eli5) | Skipped. Retargets an explanation at a chosen audience (kid, manager, engineer) — capability, not discipline (zen #1), and re-aiming is *re-answering*, which is the one thing this genre must not do |
| `/eli5`, `/tldr`, `/no-fluff`, `/talk-normal` as prompt macros | Skipped, and they are the anti-pattern. All name the **output**, so the model over-corrects into a caveman register: shorter and no clearer. Deliberate compression had its own skill, `caveman`, until it was removed in 2026-10 (see *Removed*) |

### tstack (t3dotgg/tstack) — surveyed 2026-12-17 @ `b4260d8`

Ten T3-aware PR/crew skills. Closer overlap with `mu3` than pstack or
superpowers: same harness shape (unattended PR crews, review loops, catch-up
after a break). **Nothing vendored here** as competing skills (zen #3/#4) —
the good ideas landed in `mu3` recipes (and one prose backport), which is where
orchestration belongs. Keep watching `~/hacking/tstack` on re-syncs: new skills
are more likely to feed mu3 recipes (or a small skill backport) than to get
vendored here.

**Into mu3** (`~/hacking/crew/mu3`, provenance in its CHANGELOG):

| tstack skill | Where it landed |
|--------------|-----------------|
| `catch-up` | new `recipes/catch-up.md` + `/mu3-catch-up` — DROP/CONTINUE + ELI5; course-correct on CONTINUE, cleanup handles on DROP |
| `modernize` | `recipes/course-correct.md` — four conceptual-conflict questions + MODERNIZE/REWORK/CLOSE (git rebase/`--force-with-lease` half skipped: jj-first, zen #2) |
| `sol-loop` | `recipes/adversarial-review.md` — nit triage + stop if review grows the diff |
| recorded handles (cleanup side of catch-up / close) | `recipes/cleanup.md` |

**Into this repo:** `file-pr` opener → `technical-writing` (problem-first PR body).

**Skipped** (already `mu3`/T3, or not a gate): `full-send`, `full-stop`,
`takeover`, `babysit-pr` (zen #3); `council` (name clash + `/mu3-review` /
`/mu3-tournament`); `leaving-pr-comments` (zen #1).

### pstack — re-surveyed 2026-12-17 @ `21fd23b`

Pin `d0ef80d` for `technical-writing` **held**. HEAD compresses hard (examples
and reasons gone; zen #10). Nine skill dirs since the pin (including
post-`519d36a` adds `no-prose`, `reframe`, and Lean-backed `statechart`) all
**SKIP**. Local `unslop` (pstack + avoid-ai-writing synthesis) was **removed**
2026-12-17 — see *Removed*.

### ponytail — the sibling skills

Upstream `ponytail` ships six skills. Only the mode skill itself is here:

| Skipped | Why |
|---------|-----|
| `ponytail-review`, `ponytail-audit` | `code-reviewer` §3 already covers the same ground (stdlib/native-first, single-implementation abstractions, speculative flexibility) and cross-references `ponytail` as its build-time mirror. Two skills competing for "review this" splits the trigger for no gain |
| `ponytail-debt` | Harvests `ponytail:` comments into a ledger. This repo has **zero** such markers, and the skill's whole mechanism is one grep: `grep -rnE '(#\|//) ?ponytail:' .`. Revisit if the markers ever accumulate |
| `ponytail-gain` | Prints upstream's benchmark medians as an ASCII scoreboard. No local signal |
| `ponytail-help` | Reference card for `/ponytail-*` slash commands and a Claude Code plugin auto-update flow, neither of which exists here |

The `ponytail:` comment convention itself lives in the main skill and stays.

### caveman — the compression siblings

Upstream `JuliusBrussee/caveman` also ships `ultracave` (upstream measures 35% fewer tokens vs 3% for `caveman`) and `megacave`. Neither was vendored, and since `caveman` itself was removed (see below) they are not coming back unless compression is actually wanted; `ultracave` as a user-invoked skill would be the candidate.

## Removed

- **`execute-plan`** (2026-08) — never invoked in any recorded session, and its
  batching section assumed a `Task` subagent tool pi doesn't have. `brainstorm`
  hands long multi-phase work to `mu3`.
- **`tmux`** (2026-08) — driving agent crews is `mu3`'s job in T3 now, and the
  remaining niche (interactive REPL/debugger scraping) had zero recorded uses.
  Recoverable from git history if the REPL case comes back.
- **`caveman`** (2026-10) — no real use in the museum archive, and the only
  other user had removed it (panel H3, `~/.local/share/skills-panel-2026-10-07/VERDICTS.md`).
- **`write-plan`** (2026-10) — never requested by a user; its loads were
  `brainstorm` handoffs and worker reflex. Planning rules live in
  `brainstorm`'s *Next step*; long crews go to `mu3`.
- **`test-reviewer`** (2026-10) — merged into `code-reviewer`'s Tests section;
  the two loaded together in 1761/1813 sessions (panel H3).
- **`unslop`** (2026-12-17) — largest on-disk footprint (~488 KiB detector) for
  a skill only used on explicit cleanup; catalog + always-on tax not worth it.
  Plain-language cuts stay as a short bullet in `technical-writing`. Recoverable
  from git history. Stopped watching [avoid-ai-writing](https://github.com/conorbronsdon/avoid-ai-writing); pstack still watched for `technical-writing` only.
