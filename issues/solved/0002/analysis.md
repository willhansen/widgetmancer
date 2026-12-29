# LLM-generated analysis (not human-approved)

## Resolution

Same root cause as issue 0001: the floor slab was not re-derived when the demo
map set its own board, so floor past the edge was rendered but movement was
refused. Fixed by re-seeding each built-in map's floor to its own board (see
`../../../CHANGELOG.md`). The snapshot was removed with the fix; this note is
retained so the number stays reserved.
