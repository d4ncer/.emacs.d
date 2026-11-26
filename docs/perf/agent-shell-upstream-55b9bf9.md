# The relabel workaround on upstream 55b9bf9

Follow-up to `agent-shell-upstream-78a2c94.md`. Upstream agent-shell 55b9bf9,
installed on 2026-11-25, schedules streaming relabels through
`agent-shell-chat--relabel-after-event`, which relabels only the last turn
for `agent-message-chunk` and `tool-call-update`. The function the relabel
workaround patched, `agent-shell-chat--schedule-relabel`, now runs only from
`shell-maker-finish-output-hook`, so the el-patch no longer matched it and
`el-patch-validate-all` failed.

Measured on 2026-11-26, default byte-compiled load, 15 ms pacing, variants
alternating within each round. The run hit its time limit after 4 rounds of
`mixed` and 3 of `preload`. Each cell is the median, range in brackets. Raw
rows are in `agent-shell-upstream-55b9bf9/relabel.jsonl`.

| variant | relabel ms | CPU share % | max stall ms |
|---|---|---|---|
| mixed, workaround on | 1617 (1540-1763) | 32.0 (29.3-33.6) | 85 (47-100) |
| mixed, workaround off | 1715 (1565-1750) | 32.3 (28.9-33.5) | 74 (53-94) |
| preload, workaround on | 817 (796-831) | 21.4 (18.2-21.6) | 84 (59-86) |
| preload, workaround off | 820 (788-846) | 20.8 (18.0-21.5) | 79 (54-87) |

The ranges overlap in every column: the workaround no longer changes
anything, so it is deleted. Upstream still relabels the last turn on the
next tick after each chunk. Deferring those relabels, as the workaround did
for whole-buffer ones, may still pay; that would patch
`agent-shell-chat--relabel-after-event` and needs its own measurement.
