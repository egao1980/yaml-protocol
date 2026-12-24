# serdes event parser for `:yaml` (yaml-protocol#47)

Contract for team-solve. Tests: `tests/serdes-events-test.lisp` (failing until built).

## API

- `serdes-protocol:backend-make-event-parser` on `yaml-serdes-backend` (source: string, octets, character stream, pathname; `:max-depth`, `:max-string-length`).
- A `serdes-protocol:serdes-event-parser` subclass; `parse-next-event` → `(values event value)`, `nil` at EOF and after.
- `map-events` / `with-event-parser` with `:format :yaml` then work as for `:json`.

## Event mapping

- The same events json backends give: `:begin-object` / `:end-object`, `:object-key` (string), `:begin-array` / `:end-array`, `:value` (Core-schema scalar: `:null`, `t`, `nil`, integer, double, string).
- Mapping keys are strings as `decode` gives them (`stringify-key`); a collection key signals `yaml-parse-error`.
- Several documents: events of each root, back to back (no document events).
- Aliases: replay the anchored node's events. A recursive alias signals `yaml-parse-error`.
- Tags: core tags resolve; others are dropped, as in RAW.
- `<<` merges: events of the merged mapping (as `decode` composes it).
- `:max-depth` binds `*yaml-max-depth*`: too deep → `yaml-parse-limit-error`.
- No new event kinds here. Anything the serdes set cannot express: a design issue on serdes-protocol first.

## Done when

- `tests/serdes-events-test.lisp` passes; full suite green.
- Demo row in cl-stack-demos `harness/serdes` (same document as `:json` and `:yaml`, events side by side).
