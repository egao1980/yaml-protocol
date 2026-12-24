---
system: yaml-protocol
test-system: yaml-protocol/tests
brief: docs/serdes-events.md
---

Implement the serdes event parser for `:yaml` (egao1980/yaml-protocol#47), exactly as `docs/serdes-events.md` locks it.

- `serdes-protocol:backend-make-event-parser` on `yaml-serdes-backend`, a `serdes-protocol:serdes-event-parser` subclass, `parse-next-event` returning `(values event value)` and `nil` at EOF and after.
- Event mapping, several documents, aliases, tags, `<<` merges and the depth / string-length limits as the brief states them.
- serdes-protocol through its exported API only. Anything the serdes event set cannot express is a design issue on serdes-protocol, not a new event kind here.

Done when `tests/serdes-events-test.lisp` passes and the full suite stays green. Do not edit `tests/`, this file or `docs/serdes-events.md`.
