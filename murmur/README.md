# murmur

Config for [murmur](https://github.com/mu-crew/murmur), the agent-state tool for terminal panes (see [`tmux/README.md`](../tmux/README.md#ai-agent-attention)). Daily agent attention lives in T3 Code; murmur still covers pane state, dash, and sounds.

## Sounds

`.config/murmur/on-attention` is murmur's attention hook. It plays one sound per event instead of a desktop notification; `murmur dash` shows who needs you. The sound rises with severity:

| Kind | macOS (`afplay`, `/System/Library/Sounds`) | Linux (`pw-play`, sound-theme-freedesktop) |
|---|---|---|
| done | Bottle | complete |
| blocked | Glass | window-attention |
| error | Basso | dialog-error |
| crashed | Submarine | suspend-error |

A crew agent's `done` stays silent: that is the orchestrator's business.

Test it: `MURMUR_KIND=blocked ~/.config/murmur/on-attention`
