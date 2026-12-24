# Reference events and partial YAML documents (yaml-protocol #63, #64)

Contract for team-solve. Tests: `tests/refs-partial-test.lisp` (failing until built).

Builds on serdes-protocol#47 / #48 (serdes-protocol `docs/refs-partial.md`) and json-protocol#93 (`json-syntax-error`; json-protocol `docs/refs-partial.md`), all on branches `agent/refs-partial-contract-fdaf`. **serdes-protocol 0.6.0 and json-protocol 0.16.0 must be published first**: these tests name their new exports. Order: serdes-protocol → json-protocol → yaml-protocol.

User request (2026-12-24):

- "add to yaml event protocol - recursive aliases are just references and we can have a reference event."
- "On malformed documents - both json and yaml - add mode that allows partial document to be parsed (effectively closing off the unbalanced \", (, [, { etc)".

## Existing behaviour (checked 2026-12-24, 0.11.0)

- `decode` already builds shared and circular structure: aliases are EQ to the anchored object and collections are registered before they are filled. `(decode "&a [*a]")` is a vector whose element 0 is itself; `(decode "&m {self: *m}")` a hash table whose `"self"` is itself; `a: &x [1]` / `b: *x` share one vector. Nothing to decide there.
- The event parser (#47) walks the RAW tree `decode-all` composes: anchor names are gone there, and a recursive alias signals `yaml-parse-error`.

## A. `:aliases :reference` (#63)

- `backend-make-event-parser` on `yaml-serdes-backend` accepts `:aliases`. `:replay` (default): 0.11.0 events, recursive alias still an error.
- `:reference`: events mirror the source.
  - `(:anchor "name")` right before the first event of each anchored node (`&name`), referenced or not.
  - `(:reference "name")` at each alias (`*name`) in node position. A recursive alias is a reference: no error.
  - A redefined anchor: later references name the latest (YAML semantics).
  - Anchors are per document.
  - Mapping keys stay `:object-key` strings: an anchor on a key is not announced, an alias to a key anchor is replayed as its `:value`, and an alias used as a key gives the key string.
  - `<<` merges stay expanded, as in replay mode (the merged members, no `:reference` for the merge itself).
  - Tags, key stringification, `:max-depth` (a reference opens nothing), `:max-string-length` as in replay mode. Unknown aliases and collection keys still signal `yaml-parse-error`.
- Consistency with `decode`: a consumer with a name → object table that binds at `:anchor` and places the same object at `:reference` rebuilds what `decode` gives, cycles and sharing included (`yaml-reference-rebuild-matches-decode`).
- The walker needs the anchor and alias positions from the parser events (scalars cannot be told apart by EQ in the RAW tree: two `1`s are EQ).

## B. `:partial` (#64)

API:

```lisp
(yaml-protocol:decode "a: [1, 2" :partial t)       ; → typed, raw, #<yaml-syntax-error eof position 8>
(yaml-protocol:decode-all text :partial t)          ; → docs, raws, incomplete
(serdes:decode text :format :yaml :partial t)       ; → typed, incomplete
(serdes:map-events fn text :format :yaml :partial t :aliases :reference)
(handler-bind ((yaml-syntax-error #'serdes:close-document)) (decode "[1, 2")) ; → #(1 2)
```

- `yaml-syntax-error`: new, exported. A `yaml-parse-error` and a `json-protocol:json-syntax-error` (so a `serdes-syntax-error`). Signalled for text the parser rejects, including end of input inside a quoted scalar or a flow collection. `serdes-parse-error-position` / `-line` / `-column` equal `yaml-parse-error-position` / `-line` / `-column`.
- Not syntax errors (stay `yaml-parse-error` or their own class, never closed): unknown aliases, duplicate keys, tag errors, collection keys, limits (`yaml-parse-limit-error`).
- `decode` / `decode-all` take `:partial` (default NIL). T adds a third value INCOMPLETE (the closed `yaml-syntax-error`, or NIL). NIL: values as before. Strict `decode` offers `close-document`.
- The event parser takes `:partial t`: events of the partial documents, `serdes:event-parser-incomplete` after EOF. Combines with `:aliases :reference`.

Closing-off rules (locked): the cut point is the end of input or the parse error position (`yaml-parse-error-position` as 0.11.0 reports it). The result is what the text before the cut gives when the open quoted scalars and flow collections are closed there:

| Case | Example → value |
| --- | --- |
| Open flow sequence / mapping | `[1, 2` → `[1, 2]`; `a:` / `  c: [x` → `{a: {…, c: [x]}}` |
| Trailing comma | `[1, ` → `[1]` |
| Flow key with no value | `{a: 1, b` → `{a: 1, b: null}` (YAML: a key alone has a null value) |
| Quoted scalar cut short | `a: "abc` → `{a: "abc"}`; `'it''s` → `"it's"` |
| Escape cut short | `"abc\u00` → `"abc"` |
| Plain scalar cut short | kept as read: `[tru` → `["tru"]`, `[12` → `[12]` |
| Block structure | closes at the cut as at the end of a document: `a: 1` / `b: @x` / … → `{a: 1, b: null}` |
| Rejected text | cut there: `[1, @x, 2]` → `[1]`; `[1, 2]]` → `[1, 2]`, eof-p NIL |
| Several documents | complete ones kept, the cut one closed: `1` / `---` / `[2, 3` → `#(1 #(2 3))` |
| Anchors in the read part | work as in `decode`: `&a [*a` → a vector that contains itself |
| Nothing began before the cut (`@x`, `]`) | the error stands, no `close-document` |

YAML and JSON differ on purpose: the closed YAML text is read with YAML rules, where a key alone and a plain `tru` are valid.

## For the user to confirm

1. Merges are expanded in `:reference` mode; key anchors are not announced (keys are strings in the serdes event set).
2. YAML partial follows YAML semantics after closing (`{a: 1, b` → `b: null`, `[tru` → `"tru"`), unlike JSON's drop rules.
3. `decode` / `decode-all` return the incomplete condition as a third value (after RAW).
4. The event parser composes the whole text before the first event (as 0.11.0 does), also in `:partial` mode.

## Done when

- `tests/refs-partial-test.lisp` passes; the full suite (incl. yaml-test-suite) stays green.
- `.asd` 0.12.0 with serdes-protocol 0.6.0 / json-protocol 0.16.0 floors; README.
- Demo row in cl-stack-demos `harness/serdes`: a recursive YAML document as `:reference` events, and a cut-off YAML / JSON document decoded with `:partial t`.
