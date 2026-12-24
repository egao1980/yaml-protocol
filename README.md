# yaml-protocol

CLOS YAML 1.2 encode/decode for [cl-stack](https://github.com/egao1980/cl-stack). Own repo. **Native Common Lisp** — no libyaml, no FFI.

**Extends** [`json-protocol`](https://github.com/egao1980/json-protocol) (`yaml-backend` ⊆ `json-backend`, `yaml-error` ⊆ `json-error`). Same Lisp mapping. JSON ⊂ YAML at the document level.

Default encode is **`:block`**. `:style :json` is optional (native emit; may delegate to a loaded JSON backend). YAML backends do **not** need `json-backend-jzon` / yason.

jzon stays the RFC 8259 `:json` path — `json-protocol` does **not** depend on this package.

| System | Role | version |
|--------|------|---------|
| `yaml-protocol` (`stack-yaml`) | YAML 1.2 events + compose + serdes `:yaml` | **0.13.0** |

```lisp
(asdf:load-system "yaml-protocol")
(yaml-protocol:decode "foo: 1")
(yaml-protocol:parse-events "foo: &a 1~%bar: *a")
(yaml-protocol:decode "name: Ada" :object-class 'person)
```

YAML 1.2 Core scalars (`NO` is a string, not boolean).

Loading registers the serdes format `:yaml`; it does not change `serdes-protocol:*serdes-format*`. Call `(yaml-protocol:use-yaml-serdes-backend)` to make YAML the image default (since 0.8.0, #27).

`decode`, `decode-all`, `parse-events` and `compose-events` refuse collections nested deeper than `*yaml-max-depth*` (default 1000, `nil` = no limit) with `yaml-parse-limit-error`, a `yaml-parse-error` and a `json-protocol:json-parse-limit-error` (limit `:max-depth`). Plain scalars never go through the Lisp reader unless they match the Core float pattern, so outside text interns no symbols and `*read-base*` does not change numbers. Concurrent calls in different threads are safe (0.8.0, #25 #26 #28).

0.9.0:

- Core schema per YAML 1.2.2 10.3.2: `007` is 7; `0X1F`, `0O7`, `+0x1` are strings; only a lone `~` is null (`~/bin` is a string) (#39 #49). An explicit `!!int` / `!!float` / `!!bool` / `!!null` that does not fit its text signals `yaml-tag-error` (#50).
- Numbers print in base 10 whatever `*print-base*` / `*print-radix*` say (#38).
- `<<`: an inline mapping merges like an alias; in a sequence the earlier item wins (#37).
- `yaml-parse-error` has `yaml-parse-error-position`, `-line`, `-column`, also for composer errors (#44).
- `compose-events` runs the same composer as `decode` and checks the event stream (#41).
- `*yaml-backend*` = `nil` signals `yaml-backend-missing` with `use-value` / `store-value` (`current-backend`, #55).

0.10.0:

- `decode`, `decode-all`, `decode-octets`, `compose-events` take `:duplicate-keys` (default `json-protocol:*json-duplicate-keys*`): `:backend` / `:last` last wins, `:first`, `:error` signals `yaml-duplicate-key-error` (`continue` keeps the first, `use-value`). `1` and `"1"` are one key; a key a `<<` merge put there is replaced silently (#52).
- Octet input in UTF-8, UTF-16 or UTF-32, by BOM or null pattern (YAML 1.2.2 5.2); a BOM no longer shifts the first line; a source of another type is a `yaml-parse-error` (#57).
- A lone CR ends a line (#58).
- `encode` of a value outside the mapping signals `yaml-unsupported-value-error` (also `json-protocol:json-unsupported-value-error`) with `use-value`. Symbol keys write the same text in `:block` and `:json` (`json-member-name`); hash-table keys sort by code point (#51).

0.11.0:

- serdes event parser for `:yaml`: `serdes-protocol:map-events` / `with-event-parser` give the same events as `:json` (#47). See [serdes events](#serdes-events).

0.12.0 (needs serdes-protocol 0.6.0, json-protocol 0.16.0):

- `:aliases :reference` on the event parser: `:anchor` / `:reference` events mirror the source; a recursive alias is a reference (#63). See [reference events](#reference-events).
- `yaml-syntax-error` (a `yaml-parse-error` and a `json-protocol:json-syntax-error`) for text the grammar rejects; `:partial t` on `decode`, `decode-all`, `decode-octets` and the event parser; strict `decode` offers `serdes-protocol:close-document` (#64). See [partial documents](#partial-documents).
- An undefined tag handle is a plain `yaml-parse-error` (a tag error, not a syntax error).

0.13.0 (breaking):

- A duplicate-key error names the repeated key's line and column; a source of the wrong type is printed as its value (#61).
- `yaml-unsupported-feature` is gone; `yaml-tag-error` has one `cause` slot (`yaml-tag-error-cause` = `json-error-cause`); `register-yaml-tag` argument mistakes signal `yaml-tag-registration-error`, not a `yaml-error`; `yaml-error-cause` (#54).

## Events

`parse-events` is the parser. It returns packed `yaml-events` (stride-7 slots, not a vector of structs). Suite DSL kinds are `+STR` / `+DOC` / `+MAP` / `+SEQ` / `=VAL` / `=ALI` / …. Read with `(event-kind events i)` … `(event-value events i)`; `yaml-events-count` is the length. `box-events` allocates a vector of `yaml-event` if you need structs. Aliases are **not** resolved in the stream.

`compose-events` builds the Lisp graph from packed or boxed events: Core schema on plain scalars, alias identity, `<<` merge (existing keys win).

`decode` / `decode-all` do **not** allocate the event vector: they compose while parsing (same graph rules). Strict JSON (`{"a":1}`, quoted keys, no comments) takes a fast path with the same Lisp mapping; leftover after a JSON value (including `# comment`) falls back to YAML. `{a:1}` is YAML, not JSON.

Empty / comment-only stream: events are `+STR` `-STR`; `decode` → `:null`; `decode-all` → `#()`.

`format-events` prints the suite DSL (used by the conformance tests).

## serdes events

`serdes-protocol:map-events`, `with-event-parser` and `make-event-parser` take `:format :yaml` (0.11.0, #47). Events are the json ones, `equal` to what `:json` gives for the same data:

```lisp
(serdes-protocol:map-events (lambda (e v) (print (list e v)))
                            (format nil "a: &x [1]~%b: *x") :format :yaml)
;; (:BEGIN-OBJECT NIL) (:OBJECT-KEY "a") (:BEGIN-ARRAY NIL) (:VALUE 1) (:END-ARRAY NIL)
;; (:OBJECT-KEY "b") (:BEGIN-ARRAY NIL) (:VALUE 1) (:END-ARRAY NIL) (:END-OBJECT NIL)
```

- Source: string, octets (UTF-8/16/32 as `decode-octets`), character stream (read to the end, not closed), pathname (read as octets).
- Mapping → `:begin-object` … `:end-object`; keys → `:object-key` with the string `decode` gives (`{1: 2}` → `"1"`); sequence → `:begin-array` … `:end-array`; scalar → `:value` (`:null`, `t`, `nil`, integer, double, string).
- Several documents: each root's events back to back, no document events.
- Aliases replay the anchored node's events (walked again, never expanded in memory). A recursive alias (`&a [*a]`) and a collection as a key signal `yaml-parse-error`.
- Core tags resolve (`!!str 7` → `"7"`); other tags are dropped as in RAW (`!Ref x` → `"x"`). `<<` merges give the mapping `decode` composes; duplicate keys follow `decode` (one key event).
- `:max-depth` binds `*yaml-max-depth*` (NIL keeps it). Deeper source nesting, or replayed aliases that open more collections than the limit, signal `yaml-parse-limit-error` (limit `:max-depth`).
- `:max-string-length` (NIL = none): a longer string value or key signals `yaml-parse-limit-error` with limit `:max-string-length`.
- Malformed text and source depth signal when the parser is made; the other errors at the `parse-next-event` that reaches them. EOF is `(values nil nil)` on every later call.
- The text is composed once up front (like `decode`); events are then produced on demand.

### Reference events

`:aliases :reference` (0.12.0, #63; default `:replay`) gives the source's anchors and aliases as events:

```lisp
(serdes-protocol:map-events (lambda (e v) (print (list e v))) "&a [*a]"
                            :format :yaml :aliases :reference)
;; (:ANCHOR "a") (:BEGIN-ARRAY NIL) (:REFERENCE "a") (:END-ARRAY NIL)
```

- `(:anchor "name")` right before the first event of every anchored node, referenced or not. `(:reference "name")` at each alias in node position, a recursive one too. A redefined anchor: later references name the latest. Anchors are per document.
- Keys stay `:object-key` strings: an anchor on a key is not announced, an alias to it is replayed as its `:value`, an alias as a key gives the key string.
- `<<` merges stay expanded; the merged members carry no `:anchor` of their own. An alias whose node was not announced under that name (a key anchor, a node only reachable through a merge) is replayed.
- A reference opens nothing (`:max-depth`). Tags, key strings, `:max-string-length`, unknown aliases and collection keys as in replay mode.
- A consumer that binds an object at `:anchor` and places it at `:reference` rebuilds what `decode` gives, cycles and sharing included.

## Partial documents

Text the grammar rejects signals `yaml-syntax-error` (0.12.0, #64): a `yaml-parse-error` and a `json-protocol:json-syntax-error`, so a `serdes-protocol:serdes-syntax-error`. The serdes position / line / column readers equal the yaml ones; `serdes-syntax-error-eof-p` is true when the input ended there.

```lisp
(yaml-protocol:decode "a: [1, 2" :partial t)        ; → typed, raw, #<yaml-syntax-error>
(yaml-protocol:decode-all text :partial t)           ; → docs, raws, incomplete
(serdes-protocol:decode text :format :yaml :partial t)
(handler-bind ((yaml-protocol:yaml-syntax-error #'serdes-protocol:close-document))
  (yaml-protocol:decode "[1, 2"))                    ; → #(1 2)
```

- Closing: the text before the cut (the end of input, or the error position) is read with its open quoted scalars and flow collections closed, by YAML rules: `[1, ` → `[1]`, `{a: 1, b` → `{a: 1, b: null}`, `[tru` → `["tru"]`, `"abc\u00` → `"abc"`, `[1, 2]]` → `[1, 2]`. Complete documents are kept; anchors in the read part work as in `decode`.
- Strict `decode` / `decode-all` offer `serdes-protocol:close-document` with the condition when a document began before the cut. Nothing began (`@x`, `]`): the error stands, no restart. When the closed text fails again further back it is closed there; otherwise the first error stands.
- `:partial t` adds a third value INCOMPLETE (the closed condition, or NIL). Without it the values are as before.
- Never syntax errors, never closed: unknown aliases, duplicate keys, tag errors, collection keys, limits.
- The event parser takes `:partial t` too (with `:aliases` as well): events of the closed documents, and `serdes-protocol:event-parser-incomplete` gives the condition after EOF.

## Object creation

Compose **always** builds this Lisp graph (same as json-protocol):

| YAML | Lisp |
|------|------|
| mapping | hash-table (`equal`), string keys |
| sequence | vector |
| null | `:null` |
| false / true | `nil` / `t` |
| int / float | integer / double-float |
| string | string |
| alias | the **same** object (`eq`) — not a copy |
| `<<` | compose-time merge; existing keys win, then earlier sequence items |
| other tag (`!Ref x`, `!!binary …`) | `yaml-tagged` (tag + content), or what its registered handler builds — see [Tags](#tags) |

Anchors are registered **before** a collection is filled, so `&a [1, *a]` and `&m {self: *m}` are cyclic graphs. Hash-tables and vectors (and cons) are references; `eq` is identity.

**Encode (`:block`)** walks twice: count `eq` hits, assign `idN` to objects seen ≥2 times, then emit with a **visited set** — first time `&idN`, later `*idN`. An alist (string or symbol keys) is a mapping, shared or not: a shared alist gets its anchor on the mapping, like a shared hash-table. `:style :json` has no aliases: a cycle (`graph-cyclic-p`, gray/visited set) is `yaml-encode-error`. Do not walk a composed value without a seen table.

**JSON goes through json-protocol** (0.14.0, #34). A document that is one JSON text is read by json-protocol's built-in backend (whatever `*json-backend*` is), and `:style :json` writes with `json-protocol:encode`; yaml-protocol has no JSON reader or writer of its own. Text the JSON reader refuses (not JSON, a limit, the duplicate-key policy) goes to the YAML parser, which gives the YAML value or error. `:ordered t` and an integer `-0` (YAML's `0`, a JSON reader's `-0.0d0`) also take the YAML parser. What changed with 0.14.0:

- `\u` surrogate pairs in a JSON document combine into one character (`"😀"` → 😀). Lone surrogates keep their code point. The YAML parser does not combine them.
- A BOM before a JSON text is skipped as before; json-protocol's own rules (no BOM, form feed or trailing text inside the JSON text) decide what is JSON.
- Floats: JSON numbers read as `double-float`; one outside the double range (`1e-400`, `1E400`) is not JSON for the fast path, so the YAML parser reads it. `:style :json` writes json-protocol's float text (`1.0e20`, no `+`), the same with any backend.
- Decode of a 3.6 MB JSON-shaped document (SBCL, best of 5): 41 ms before, 28 ms after.

Block output has no trailing whitespace (yamllint `trailing-spaces` clean). A scalar, `{}`, `[]` or `*idN` goes on its key's line as `key: value`. A nested mapping or sequence goes below as `key:` + newline; a shared one keeps its anchor on the key's line (`key: &id1`). A block document ends with exactly one newline (yamllint `new-line-at-end-of-file`, like PyYAML's `dump`); `:style :json` adds none.

Strings are plain only when both this decoder (YAML 1.2 Core) and a YAML 1.1 reader such as PyYAML read them back as the same string. Otherwise they are double-quoted: an indicator first (`- `, `? `, `: `, `%`, `@`, `` ` ``, `&`, `*`, `!`, `|`, `>`, quotes, brackets, `#`), `:`, `#` or `,` anywhere, `---` / `...`, a leading or trailing blank, control characters (written as `\uXXXX`), anything Core resolves to null/bool/number (`~`, `true`, `.5`, `1e3`, `.inf`), and 1.1 extras (`yes`/`no`/`on`/`off`, `=`, `<<`, `1_000`, `0b1`, `017`). Floats print their shortest digits with a `.` and a signed exponent (`0.1`, `1.0e+20`, `.inf`, `-.inf`, `.nan`): a double decodes back `eql`; a single (`1.5`, not `1.5f0`) decodes as the double of those digits.

`:object-class` is optional and runs **after** compose, **once per document root**:

| Value | Effect |
|-------|--------|
| `nil` (default) | leave the composed value |
| class designator | `make-instance` with initargs = each mapping key's `string-upcase` keyword, + value. Keys are looked up, never interned: an unknown key signals `yaml-object-key-error` (`continue` skips it, `use-value` gives an initarg). Nested mappings stay hash-tables. Non-mapping root → `yaml-parse-error`. |
| function (or fbound symbol that is not a class) | `(funcall fn composed)` — use this for graphs, nested classes, validation |

Same on `decode`, `decode-all` (per document), `decode-octets`, and serdes-protocol `:yaml`.

There is no recursive class map. Want a tree of CLOS objects → pass a function.

## Tags

0.4.0 (#17). Tags are kept so files round-trip (CloudFormation `!Ref`, Home Assistant `!secret`, Ansible `!vault`, …).

- Names are **resolved**: `!!x` is `tag:yaml.org,2002:x`, `%TAG` handles and `!<uri>` expand, a local `!x` stays `!x`. `normalize-tag` does the same for names you register, so `"!!binary"` = `"tag:yaml.org,2002:binary"`.
- Core JSON tags (`!`, `!!str` `!!int` `!!float` `!!bool` `!!null` `!!seq` `!!map` `!!merge`) give plain values as before.
- Any other tag → `yaml-tagged` (`yaml-tagged-tag`, `yaml-tagged-value`: a scalar's source text, or the vector / hash-table). Anchors bind the wrapper, so aliases stay `eq`.
- `decode` / `decode-all` → `(values typed raw)`. `raw` is the tag-free JSON graph (what 0.3 returned); it is `eq` to `typed` when the document has no kept tag.
- `encode` writes `yaml-tagged` and registered types back with their tag (`!!x`, `!x` or `!<uri>`). `:style :json` writes the content only.

```lisp
(multiple-value-bind (typed raw) (yaml-protocol:decode "Bucket: !Ref MyBucket")
  (yaml-protocol:encode typed)   ; => "Bucket: !Ref MyBucket
"
  (gethash "Bucket" raw))        ; => "MyBucket"

(defstruct ref name)
(yaml-protocol:register-yaml-tag "!Ref"
  :decode (lambda (content tag) (declare (ignore tag)) (make-ref :name content))
  :encode #'ref-name             ; object → content (2nd value: another tag)
  :type 'ref)
(yaml-protocol:decode "!Ref b")  ; => #S(REF :NAME "b")
```

Handlers live in a `yaml-tag-registry`: `*yaml-tags*` by default, or `:tags` per call (`make-yaml-tag-registry`). A decode handler gets its content with nested handlers already applied. A handler that signals is a `yaml-tag-error` with `use-value` and `continue` (keep the `yaml-tagged`); `yaml-tag-error-cause` is the handler's error. Arguments to `register-yaml-tag` that do not go together signal `yaml-tag-registration-error` (no `yaml-error`). `unregister-yaml-tag`, `find-yaml-tag`.

0.5.0 (#19), as PyYAML / libyaml do:

- **Style.** A tagged scalar is written in the style it was read in: plain, `'single'`, `"double"`, `|` literal, `>` folded (with `-` / `+` chomping). Each choice is parsed back first; text a style can't hold (a block scalar whose first line starts with a space, a newline in single quotes) is double-quoted.
- **Collection keys.** A sequence or mapping key, tagged or not, is written `? key` / `: value`. Reads PyYAML's `? !!python/tuple` output too.
- **Nodes that refer to themselves** (`&a !Node {self: *a}`) need the object before the content: register `:make` (tag → fresh object) and `:fill` (object content tag), PyYAML's two-step constructor. A one-step `:decode` node reached again inside its own content is a `yaml-tag-error` (PyYAML: "found unconstructable recursive node"); `continue` keeps the `yaml-tagged` there, `use-value` supplies another object.

```lisp
(defstruct node name self)
(yaml-protocol:register-yaml-tag "!Node"
  :make (lambda (tag) (declare (ignore tag)) (make-node))
  :fill (lambda (n content tag) (declare (ignore tag))
          (setf (node-name n) (gethash "name" content)
                (node-self n) (gethash "self" content))))
(let ((n (yaml-protocol:decode "&a !Node {name: n, self: *a}")))
  (eq n (node-self n)))          ; => T
```

## Key order

Mappings decode to `equal` hash-tables, and `encode` writes hash-table keys sorted. Pass `:ordered t` (or bind `*decode-ordered*`) to get alists instead: they keep the document's key order, and `encode` (block and `:json`) writes them in that order. 0.6.0 (#21), alists since 0.7.0 (#23).

```lisp
(let ((v (yaml-protocol:decode (format nil "zeta: 1~%alpha: 2~%") :ordered t)))
  (values v                         ; => (("zeta" . 1) ("alpha" . 2))
          (yaml-protocol:encode v)))  ; => "zeta: 1
                                      ;     alpha: 2
                                      ;     "
```

- `decode`, `decode-all`, `decode-octets`, `compose-events` take `:ordered`. The raw graph and tag-handler content are alists too.
- Alists are mutable, so aliases stay `eq` and a mapping can contain itself: `&a {self: *a}` gives an alist whose `self` is the alist.
- An empty mapping is an empty hash-table (`nil` would read back as `false`).
- A repeated key keeps its first place; `<<` merged keys come in the source mapping's order.
- Any alist is written in its order, as json-protocol does: the first of a repeated key wins, symbol keys are downcased. A list is a mapping when every element is a pair with a string, symbol, sequence, tagged or alist key.
- Cost: decode 11–19% slower (0.25 → 0.28 ms on 265 lines, 95 → 113 ms on 2.6 MB); encode the same. The default path is unchanged.

## Conformance

Vendored corpus: [yaml-test-suite](https://github.com/yaml/yaml-test-suite) tag **`data-2022-01-17`** (`tests/suite/`, MIT). Every `in.yaml` is a Rove case:

- `error` present → `parse-events` must signal `yaml-parse-error`
- else `format-events` must match `test.event`
- `in.json` present → composed value must match that JSON
- encoder check (`yaml-test-suite-encode-round-trip`): every valid case with a non-empty `in.json` is decoded, encoded as `:block` and as `:json`, decoded again, and must still match `in.json`; `:block` output must end with exactly one newline. 274 cases run, none skipped (`*encode-skips*` lists any skip with its reason).

## License

MIT — see [LICENSE](LICENSE). Suite fixtures remain MIT (yaml-test-suite).
