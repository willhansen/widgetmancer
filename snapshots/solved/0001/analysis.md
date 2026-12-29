# LLM-generated analysis (not human-approved)

## Resolution

The floor slab was seeded for the terminal-derived board and not re-derived when
the demo map shrank the board to 40x24, so walkable-looking floor was drawn past
the edge while movement was refused. Fixed by re-seeding each built-in map's
floor to its own board (see `../../../CHANGELOG.md`). The snapshot was removed with
the fix; this note is retained so the number stays reserved.
