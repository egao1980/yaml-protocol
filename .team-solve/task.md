---
system: yaml-protocol
test-system: yaml-protocol/tests
brief: docs/refs-partial.md
---

Implement reference events (egao1980/yaml-protocol#63) and partial YAML documents (egao1980/yaml-protocol#64), exactly as `docs/refs-partial.md` locks them. Needs serdes-protocol 0.6.0 (egao1980/serdes-protocol#47, #48) and json-protocol 0.16.0 (egao1980/json-protocol#93) published first; raise the `:depends-on` floors.

- Event parser: `:aliases :reference` emits `:anchor` / `:reference` mirroring the source (recursive aliases are references); `:replay` unchanged. Anchor names come from the parser events.
- `yaml-syntax-error` (a `yaml-parse-error` and a `json-protocol:json-syntax-error`) for text errors, positions shared with the serdes readers; `close-document` from strict `decode`; `:partial t` on `decode` / `decode-all` (third value) and on the event parser.
- serdes-protocol and json-protocol through their exported API only.

Done when `tests/refs-partial-test.lisp` passes and the full suite stays green. Do not edit `tests/`, this file or `docs/refs-partial.md`.
