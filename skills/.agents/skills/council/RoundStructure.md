# Round Structure

How council debates progress through rounds.

## Members

All council members are custom personas you write inline as briefs. See `CouncilMembers.md` for how to write them and `SKILL.md` for how to run them.

## Three-Round Debate Structure

### Round 1 - Initial Positions

Each member gives an initial position without responding to other members.

**Goal:** Surface diverse viewpoints before interaction.

### Round 2 - Responses & Challenges

Each agent reads the Round 1 transcript and responds to specific points:
- "I disagree with [Agent Name]'s point about X because..."
- "Building on [Agent Name]'s concern about Y..."

**Goal:** Challenge specific claims from Round 1.

### Round 3 - Synthesis & Convergence

Each agent identifies:
- Where the council agrees
- Where they still disagree
- Their final recommendation given the full discussion

**Goal:** Surface convergence and remaining tensions honestly.

## Members challenge each other's claims

Members use domain knowledge to challenge specific claims from earlier rounds.

## Timing

With delegates (harness subagents):

| Phase | Duration | Parallelism |
|-------|----------|-------------|
| Write briefs | inline | orchestrator writes 4 briefs |
| Round 1 | 10-20 sec | All members parallel |
| Round 2 | 10-20 sec | All members parallel |
| Round 3 | 10-20 sec | All members parallel |
| Synthesis | 5 sec | Sequential |

**Total: 40-90 seconds for full debate**

In-context, every member is sequential: budget one long response per round
rather than a wall-clock figure. Rounds are sequential in both modes — Round 2
needs Round 1's transcript.
