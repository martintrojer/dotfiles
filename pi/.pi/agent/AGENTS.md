## Scoped search

Never walk or grep `/` or `$HOME` (`find`, `fd`, `rg`, `grep`, `ls -R`, `du`). Scope searches to a repo, project dir, or known subdir (e.g. `~/.config/<tool>`); if unsure where something lives, check targeted paths (`ls`, `which`, env vars) or ask.

## User pings

When the user may be away and you're blocked (decision, hardware tap, credential), a long job finished/failed, or something broke needing a human, run `ntfy-ping "<short status>" "<title>"` (phone push). One short line only — no command output, file contents, or internal data (`ntfy.sh` is public). Only when `~/.config/ntfy-ping/topic` or `$NTFY_TOPIC` is set; never from subagents/delegates, for routine progress, or while the user is active.

## Inline visuals (T3 Code)

For `html_preview`/`html_render`: inline SVG + vanilla JS (no CDN), responsive `viewBox` (re-render on `resize`), `color-mix()` dividers/shadows. Add cheap interactivity when useful: filter pills, metric toggles, full-column SVG hover hit-targets, sortable headers. Use `tabular-nums` + `white-space: nowrap` on numeric cells; keep `contentHeight < 2000px` at 728px desktop / 360px mobile. Inspect the `html_preview` PNG (data, sort order, wrapping, height) before `html_render`.
