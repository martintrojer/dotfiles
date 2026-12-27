## Command shells

The login shell on these machines is zsh. A command shell may be zsh or bash. Write commands whose quoting works in both: single-quote literals, and quote any glob that should stay literal.

## Scoped search

Search a repo, project dir, or known subdir (`~/.config/<tool>`). Do not walk or grep `/` or `$HOME` (`find`, `fd`, `rg`, `grep`, `ls -R`, `du`). If the location is unknown, check `ls`/`which`/env or ask.

## User pings

When `~/.config/ntfy-ping/topic` or `$NTFY_TOPIC` is set, `ntfy-ping "<short status>" "<title>"` if the user may be away and you are blocked, a long job finished or failed, or something broke. One public-safe line; no command output, files, or secrets. Skip from subagents, for routine progress, and while the user is active.

## Inline visuals (T3 Code)

`html_preview`/`html_render`: inline SVG + vanilla JS, no CDN; responsive `viewBox` that re-renders on `resize`; `color-mix()` dividers/shadows. Add cheap interactivity when useful (filter pills, metric toggles, full-column SVG hover targets, sortable headers). Numeric cells: `tabular-nums` and `white-space: nowrap`. Keep `contentHeight` under 2000px at 728px desktop and 360px mobile. Inspect the `html_preview` PNG (data, sort order, wrapping, height) before `html_render`.
