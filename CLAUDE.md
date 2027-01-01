# CLAUDE.md — fsh

Conventions, HTDP design style, and the conformance ratchet table live in the main `fhir` repo's
CLAUDE.md (`~/Projects/fhir`); this file holds only the notes for this package. This repo root IS the
`fsh` collection (`(define collection "fsh")`): modules are `fsh/compile` etc., and imports of the
foundation use collection paths (`fhir/model/node`, never a relative path into another package).
The CLI is `cli.rkt` (`raco fsh`); the conformance runner(s) live in `tests/` behind `--tck`.

## FHIR Shorthand lang (`#lang fsh`, `fsh/`)
A from-scratch FSH compiler (the SUSHI authoring DSL) built onto this repo's model. Layers: `parser/` (a `#lang brag` grammar + a stateful `br-parser-tools` lexer
that emulates FSH's ANTLR pushMode/popMode via a mode-stack box + one lexer per mode; prefab AST with
`lower-entity`; `path.rkt` sub-parses FSH paths; `parse.rkt` pre-splits a doc into entity chunks;
`descent.rkt` IS the parser, an entity read by recursive descent; the brag grammar publishes what it
reads and is loaded by the tests alone — "The parser that runs is written by hand" at the end),
`resolve.rkt` (walks an FSH path against the R5 registry via
`model/introspect` `full-field-specs` → element type code / cardinality kind — for fixed/pattern key
selection and Instance array nesting), `caret.rkt` (get/set at a caret path), `compile.rkt`
(entity AST → **FHIR jsexpr**). Targets **R5** (`fhirVersion "5.0.0"`, canonical base default
`http://example.org`). Profiles/Extensions → a StructureDefinition **differential** (type-qualified
paths, per-element `id`; **no snapshot** — deferred); `=` assigns `patternX`, `= … (exactly)` assigns
`fixedX` (both prim+complex); root `obeys` lands a constraint on the base-type element sourced to the
profile url. Instance → a plain resource (schema-driven nesting; `meta.profile` stamped when
`InstanceOf` is a local profile). ValueSet/CodeSystem → compose/concept (system pulled from `from
system` or the code token; CodeSystem gets `count`). Whole-doc compile resolves `Alias`es and expands
non-parameterized `insert RuleSet` first. `#lang fsh` (`fsh/base.rkt` custom `#%module-begin` +
`fsh/lang/reader.rkt`'s `#:read-syntax` running `parse-fsh-doc`, emitting `(fsh-entity <ast>)` forms)
makes a `.fsh` file a module providing `document`/`compiled`(jsexpr)/`resources`(typed nodes via
`from-json`), printing JSON in `main`. `raco fsh <dir>` batch-compiles a folder SUSHI-style.
**Bidirectional**: the reverse direction (FHIR → FSH, "GoFSH") is `fsh/decompile.rkt` +
`fsh/print.rkt` (FSH AST → text). `fhir->fsh` (jsexpr) / `node->fsh` (typed node) emit idiomatic rules
where recognised (card/flag/binding/only-with-targetProfile/obeys/concept/include-exclude) and a
lossless `^caret` catch-all for everything else; Invariants are **not** emitted standalone (SUSHI-style)
but re-synthesised from SD constraints so a recompile refills severity/human/expression. `raco fsh
--decompile <file.json>` is the CLI. Invariants are consumed only as SD constraint sources — `compile-doc`
skips standalone `fsh-invariant` output.

## Real-IG corpus: IPS 2.0.1 (`tests/ig-ips-test.rkt`, `tests/ig-harness.rkt`)
The International Patient Summary IG's own FSH sources (`tests/vendor/ips-2.0.1`, HL7/fhir-ips at tag
2.0.1, 123 files / 274 entities) are compiled for R4 and compared with the PUBLISHED package
(fhir-spec's `hl7.fhir.uv.ips.tgz` — SUSHI + IG Publisher output for the same sources), paired by
(resourceType, id) after normalising publisher-only content (narrative, snapshots, dates, config
metadata, version pins). Current: **0 compile errors; 114 resources paired; 109 exact; 111 with all
published content; 438/438 differential elements** — ratcheted. This is the honest conformance
number; the 22 golden pairs below are hand-authored and far easier.
It drove these fixes: STAR lexing after trailing whitespace / blank lines; `40` lexed as TIME;
keyword names in paths (`system`); triple-quoted strings (trim + dedent); unknown string escapes
kept verbatim; per-entity error isolation (`compile-doc/errors`); `Usage: #inline` instances embedded,
not emitted; numeric-looking instance names; InstanceOf/Parent by name, id or url and profile
chains; local parents' canonical + base type; inherited `mapping`; extensions on primitives
(`_display`); soft indexing per path prefix and named slices in instances; aliases in codes;
`Reference(name)` -> `Type/id` (ids from `* id =` rules too, first wins); schema-aware carets
(`caret.rkt` typed mode: repeating elements, `[+]`/`[=]`, `extension[url]`, typed values); ValueSet
filters / valueSet includes / versions / per-system concept merging; local names in bindings,
`only` types and target profiles; root `.` paths; rule-by-rule parsing of long entities (IPS's
Composition profile: 105 s -> instant). `fsh-fhir-version` (and `raco fsh --fhir-version 4.0.1`)
selects the target version; directories compile recursively.
Rule-level diagnostics (`compile-doc/diagnostics`, used by `project.rkt`): every rule carries its
position, and a path whose first element the base type does not have is an error at that rule; all of
them are reported, and the entity still compiles.
Also: bare names of core/dependency CodeSystems and ValueSets resolve through the SD index's canonical
lookup (`from system ConditionCategoryCodes`, bindings to `SNOMEDCTBodyStructures`); an instance's
REQUIRED named slices take positions in the InstanceOf profile's declaration order (local profiles,
inherited through Parent chains), the others in first-mention order.
Differential SHAPE now follows SUSHI: elements in base-snapshot order (slices grouped under their
element; `snapshot-order`); a type-specific choice path (`valueQuantity`) is the type slice
`value[x]:valueQuantity` (min 0, base max, that one type) under a `value[x]` with type slicing
($this/type); `extension contains X named y` slices `extension` by url and types the slice
`Extension` + profile; an `only` that narrows nothing emits no element, and `only` types keep the base
order; `only <profile url>` takes the profile's base type as its code; a profile's `kind` is its base's
(complex-type for datatype profiles); aliases resolve in SD `=` values; Invariant fields may be rules
(`* expression = "…"`).
Known gaps (each a measurable diff in the corpus): ActorDefinition->Basic conversion and the
ImplementationGuide resource (publisher/config, out of scope); 45 differential elements (a few
`min`s, one slice-child order, logical-model root `short`); 5 Bundle narratives.

## Real-IG corpus 2: mCODE 4.0.0, with IG dependencies (`tests/ig-mcode-test.rkt`)
mCODE's own FSH (`tests/vendor/mcode-4.0.0`, HL7/fhir-mCODE-ig at tag 4.0.0, 57 files) against the
published `hl7.fhir.us.mcode-4.0.0.tgz`. mCODE builds on US Core 6.1.0 and Genomics Reporting 2.0.0:
`fsh/ig-config.rkt` reads `canonical`/`fhirVersion`/`dependencies` from sushi-config.yaml and locates
each dependency in fhir-spec (`<id>-<version>.tgz`); the packages go ahead of core in
`current-sd-packages`. `raco fsh <dir>` does the same when it finds a sushi-config.yaml (next to the
sources or up to two levels up); flags override it, missing dependencies are reported.
Current: **0 compile errors; 349 paired; 345 exact; 348 with all published content; 472/473 differential
elements** — ratcheted. It drove: profiles of DEPENDENCY packages for Parent and InstanceOf (`external-sd`:
base type, canonical, `meta.profile`), aliases on InstanceOf and along Parent chains; SUSHI's required
values (`assign-required`: an element the InstanceOf profile requires with fixed[x]/pattern[x] is
assigned when absent; a required slice gets its pattern; a named slice the instance uses gets its
required children and, for extensions, its `url` — constraints from the profile chain, local
differentials over the dependency's snapshot); indented rules (FSH 2.0 path context, `parse.rkt`
`apply-indentation`: two spaces per level, a context's `[+]` reads `[=]` for its children, concept rules
take the parent's codes; path-only rules advance soft indices); parameterized RuleSet bodies re-texted
with their quotes, codes and STAR lines intact; RuleSets parsed rule by rule (their header alone is not a
parse); a bare four-digit `6000` is a NUMBER (FSHLexer.g4), stringified when assigned to a string-typed
primitive; `descendant-of` filters emit FHIR's `descendent-of`; an Extension that sets `^context` gets no
default Element context; `Usage: #definition` canonical resources get `<canonical>/<Type>/<id>` as url.
The harness also drops the OIDs the IG Publisher assigns to conformance resources.
Required values follow SUSHI recursively (`required-entry`): an element's pin completed by its
required children, a child's required named slices as its entries (a list when the path repeats, from
the element's max or the tower); `min` inside a slice falls back to the unsliced element's; a profile
chain ending at a base type contributes the base snapshot (Observation.code is 1..1 there, not in the
profile); a named slice an instance uses gets the slice's own pattern (`identifier:NPI`'s system).
Also: `System#code` assigned to a `code` keeps only the code; once a profile narrows `value[x]` to
one type, `valueQuantity` addresses `value[x]` itself (no type slice); an instance's REQUIRED slices
take positions in profile order, the rest in first-mention order, and a new slice takes the next
unused position (re-mentioning an earlier slice used to rewind the counter, so two slices shared an
entry). These came from the FSH -> package -> server loop (below): 250 -> 283/283.
Remaining: see the 2026-11-13 pass at the end (the "28 profiles" once named here were this compiler
writing MORE than SUSHI — the surplus the harness now classifies — not less).

## Real-IG corpus 3: Da Vinci PDex Plan-Net 1.2.0, its oracle fetched (`tests/ig-plannet-test.rkt`, `tests/ig-fetch.rkt`)
Plan-Net's own FSH (`tests/vendor/plannet-1.2.0`, HL7/davinci-pdex-plan-net at tag 1.2.0, 9 files /
119 entities, CC0) against its published package. Neither the package nor its dependency is in
fhir-spec: `ig-fetch.rkt` downloads a package once from packages.fhir.org into `tests/vendor/packages/`
(gitignored), verifies it against a pinned sha1 (or the registry's own shasum, printed so the test can
pin it), and returns #f offline (the test skips with a note; CI has the network). sushi-config declares
`hl7.fhir.us.core.v311 3.1.1`: on the registry that is a VERSION-ALIAS STUB — a package.json depending
on `hl7.fhir.us.core 3.1.1` and nothing else — which the fetcher follows (`stub-dependency`) to the real
package; the test pins the real one. US Core 7.0.0, 6.1.0 and HRex are declared too but no rule reaches
them. Current: **0 compile errors; 109 paired (the CapabilityStatement, SearchParameters and IG are not
FSH-authored); 104 exact, 105 with all published content; 321/321 differential elements** — ratcheted.
It drove: a code's system part as a CodeSystem NAME (`LanguageProficiencyCS#30`, this document's or a
dependency's — `resolve-system`); `[slice][k]` as the k-th slot of a slice (base+k while no other slice
holds it, else the next unused position — `daysOfWeek[5]` written after `allDay` lands after it);
a type slice below a nested extension (`extension[x].value[x]:valueCodeableConcept`) typed through
`Extension.extension`'s datatype (`base-element` dives); a RuleSet argument ending in an escaped paren
(`Canonical(TG263CS\)`) kept whole; profiles of a dependency's profile carry the BASE resource's core
mapping declarations (SUSHI), not the Parent's; a value assigned to a slice's value/pattern
discriminator element makes it required (`identifier[displayName].use = #usual` -> min 1,
`require-discriminator`; mCODE's RadiotherapyVolume). A nested extension's sub-slices take the required ones first too, in the
Extension's own declaration order (`declared` follows the context's slices into their Extensions;
HansSoloRole1: `code`, `status`, then the optional `issuer`). `OrgPeriod named org-period` resolves to
`organization-period` through the extensions package SUSHI loads implicitly: `ig-config.rkt`'s
`implicit-packages` puts the newest `hl7.fhir.uv.extensions.<r4|r5>` and `hl7.terminology.<r4|r5>`
found in `current-package-directories` or fhir-spec into every project's SD context (project.rkt),
and the Plan-Net and HRex tests fetch extensions 5.2.0 (pinned). Remaining: four profiles with an
element SUSHI leaves out (named in the CI output).

## Real-IG corpus 4: Da Vinci HRex 1.1.0 (`tests/ig-hrex-test.rkt`)
Health Record Exchange's own FSH (`tests/vendor/hrex-1.1.0`, HL7/davinci-ehrx at tag 1.1.0, 46 files /
99 entities, CC0) against its published package (fetched, pinned). It declares THREE US Core
versions (7.0.0, and 6.1.0 / 3.1.1 as `.v610`/`.v311` aliases; 6.1.0 from fhir-spec, the others
fetched) and pins Parents and Reference targets to one (`Parent: USCoreProvenance|7.0.0`,
`Reference(USCorePatientProfile|7.0.0)`); the packages go into the SD context in the declared order.
Current: **0 compile errors; 46 paired (a Basic, a Binary, the IG and one JSON-kept SD are not
FSH-authored); 46 exact, 46 with all published content; 138/138 differential elements** — ratcheted.
It drove: a Reference target by package NAME with its `|version` kept on the canonical
(`target-urls`); a parameterized RuleSet inserting another parameterized RuleSet (the nested
reference re-texts with its paren — HRex's concept maps, 500 `insert map…` rows); a failing
expansion is one entity's error; an embedded resource typed by the `resourceType` its rules set first
(`* parameter[x].resource` + `* resourceType = "Coverage"` + the Coverage's elements, shaped by its
schema — `ftype->type`); `multipleOr.extension[$alias]` under a primitive (`_multipleOr`) gets the
alias's url (`json-key`); a caret on a concept (`* #code` + indented `^property[0].code`); carets with
aliased urls (`^extension[$compliesWithProfile]`); `1..` / `..3` keep the other bound; `valueIdentifier
1..` makes value[x] required as well, and the type-slice defaults stop at the slice (its children got
min 0 / max 1 before); an assigned discriminator gets min 1 only where the base is optional
(Parameters.parameter.name is 1..1 — SUSHI writes what changes); `^binding.extension…` on an element
the Parent binds starts from the inherited binding; `Reference(X)` to a contained instance is `#id`;
the harness `#:dump`s named resources' (id min max; the whole normalised JSON of other resources).
Required values reach further, as SUSHI's do: a type slice's pattern (`valueIdentifier.type = UMB`
fills `valueIdentifier.type`), an embedded resource's profile (`parameter[Consent].resource only
HRexConsent` fills Consent.category) and the slices an embedded resource USES
(`fill-embedded-profiles`, positions from `embedded-slice-positions`). Two SUSHI index rules:
a bare `[+]`/`[=]` on an array has its OWN counter, independent of the named slices (`class[+]`
after `class[group]` is element 0 — mCODE's bundle says "the first unnamed slice entry must be
numbered"), and a slice's pattern MERGES with what the instance wrote, the pattern's codings first
(`merge-pattern`: member-match-in-provider's `[group, subplan]`). Nothing remains: every paired resource is
identical.

## Projects and packages (`fsh/project.rkt`, `fsh/pack.rkt`, `raco fsh <dir> --pack [out.tgz]`)
`compile-project` finds the files and sushi-config.yaml, parses each file (diagnostics name the file),
compiles with the dependency packages in the SD context, and never exits: parse errors and failing
entities are `fhir/diagnostic` values positioned at the entity. `pack-project!` writes a FHIR NPM
package — no SUSHI involved; `sushi-config.yaml` is read by `ig-config.rkt`'s line-oriented reader
(canonical, fhirVersion, dependencies, id/packageId, version, name, title, status, license,
description, publisher.name): package/package.json (dependencies + the core package), conformance
resources and `Usage: #definition` instances in package/, other instances in package/example/, a
`.index.json` per folder. The package feeds `raco fhir-server serve-ig <tgz> --capability <id>`, which
now resolves the package's own dependencies from fhir-spec. `tests/pack-test.rkt` checks mCODE's
package; the fhir repo's fhir-server/tests/fsh-ig-server-r4-test.rkt serves it: 0 unmet requirements, and **283/283**
of the examples we compile validate against the profiles we compile (as the published package does).

A project may hold `.map` files: `project.rkt` parses them through `fml/project` (dynamic-require —
fsh does not depend on fml; a missing fml is a diagnostic), their StructureMaps join the artifacts
(packed as conformance resources), and `check.rkt` runs `check-project-map` on each in the package
context the compile used: paths against the structures, the examples of the source structure
transformed and validated against the target. `compile.rkt` registers a document's `Logical:`
models and custom resources as types (fhir/sd/logical) before instances compile, so `InstanceOf: <a
logical model>` builds. The worked project: fhir-examples/examples/intake-maps.
`raco fsh check <dir> [--capability id]` validates every example against the project's profiles and
positions each problem in the FSH (`check.rkt`, on fhir-validation; `--capability` loads fhir-server on
demand; see the main repo's CLAUDE.md, "The spec-author's loop"). `project-sd-packages` records the
package context a compile used, so the checker validates in the same one.

Conformance: `fsh/tests/golden-test.rkt` runs the vendored SUSHI **golden corpus** (`.fsh`+`.json`
pairs) through a tolerant deep-subset comparator (expected ⊆ actual; list items matched
content-independently so differential `element` arrays line up by path) — forward **22/22**;
`fsh/tests/roundtrip-test.rkt` checks a **FSH→FHIR→FSH→FHIR fixpoint** (deep-equal, **22/22** — all
pairs) and a parse∘print∘parse AST fixpoint.

The initially-deferred features are all implemented: **CodeSystem concept hierarchy** (`* #a #b` nests,
`count` totals the tree); **Extension auto-scaffolding** (`add-extension-scaffold`/`add-extension-header`
— root short/definition, `extension` 0..0 / min + per-slice `.extension` 0..0 + `.url` fixedUri, `url`
fixedUri, `context` + type-characteristics); **discriminator slicing** (`contains` sets base `min` =
Σ slice mins, slice ids `path:slice`, slicing authored via `^slicing…` carets; `element-loc` maps FSH
paths → ElementDefinition id/path, `[x]`→`[x]`, `[slice]`→`:slice`); **Logical models & custom
Resources** (`compile-logical-resource` — root element at the entity id, `addElement`/kind/derivation=
specialization); **parameterized RuleSets** (`instantiate-ruleset` substitutes `{param}` in the raw
body tokens and re-parses); **snapshot generation** (opt-in `emit-snapshot?` → `sd/snapshot.rkt`, a
ProfileUtilities-style merge of the differential onto the base's snapshot from the R5 core package via
`sd/sd-index.rkt`); and **Mapping** (`apply-mapping` — a post-pass injecting `StructureDefinition.mapping`
+ `ElementDefinition.mapping` into the named Source SD). `fsh/tests/features-test.rkt` covers the
golden-less features (param RuleSets, snapshot, Mapping). The reverse direction is complete too:
`decompile-extension` emits minimal FSH and lets the forward compiler regenerate the scaffold, and the
profile decompiler is slice-aware (`id->fsh-rel` inverts id↔path, reconstructs `contains` + `^slicing`
carets) — so all 22 pairs round-trip. **Reslicing** (a slice of a slice — ids join with `/`, e.g.
`component:Lab/Chem`; `element-loc`'s `id-seg` and the `contains` handler are reslice-aware, as is the
decompiler's `base-id-of`) and **multi-discriminator** slicing both compile and round-trip
(`fsh/tests/features-test.rkt`). The golden pairs are HAND-AUTHORED to match SUSHI's documented
output; the IPS corpus above is the real measure, and it shows the gaps that remain.

## Fidelity to SUSHI (2026-11-05)
`tests/ig-harness.rkt` classifies every remaining difference (`all-diffs` → `diff-class`, printed
largest first with how many resources each class touches) — the work list. What that pass fixed, each
a SUSHI behaviour now matched: parameterized RuleSet arguments substituted verbatim with `\)` `\,`
unescaped; `* a and b MS` flags every path; `Reference (A or B)`; `Canonical(X)` lexemes resolved to
urls (profiles, value sets, code systems, logical models); `only` keeps the Parent's type extension;
`* path insert RS` and indented inserts apply under the path; inserts inside Invariants and RuleSets
(the grammar reads `* insert X` in a RuleSet as a code-insert with no codes); several `obeys`
accumulate; a logical model is named by its url (type code, Parent), `Characteristics:` → type-
characteristics extensions, Mapping by id-rooted ids; a slice with constrained children is in the
differential (bare, with sliceName) and carries copies of the sliced element's slice children;
`extension[<url|alias>]` means the Parent's slice typed with it; complex Extensions: typed
sub-extension slices get no url/extension scaffold, value[x] 0..0; `from VS` defaults to required.
Instances: `extension[USCoreRace]` by the extension's url, nested sub-extension urls from the
extension's definition (fixed url, else the typed extension's canonical), slices under any element
from the InstanceOf profile; `[slice][k]` contiguous blocks; only REQUIRED slices take profile order
up front; an index-less repeat is element 0 (a later assignment replaces); a code into a Quantity /
a coded quantity unit → system+code+unit; `system|version#code`; Instance `Title:`/`Description:`
fill title/description. The harness drops what the IG Publisher adds and SUSHI does not: a bare
`{id, path}` differential element (a root on some profiles — by processing order, see
PublisherBase.generateSnapshot), nested resources' narratives, narrative whitespace/quotes/`<x/>`.
A caret into an element's `binding` or `extension` EDITS what the Parent's element carries — a
base type's snapshot element included (`profile-elements` serves base types; `seed-caret-target`):
IPS's ImagingStudy keeps the base's display-hint ahead of its `^extension[obligation][+]` entries
and its procedureCode binding keeps the base's strength and value set, without the core package's
bindingName and explicit-type-name annotations (SUSHI drops those: Composition.section has its
obligations alone). A Logical whose Parent is a logical model of the document carries the parent's
type-characteristics before its own (IPSSectionsLM). The harness drops the Publisher's OID from an
R4 ConceptMap too (a single Identifier there).
Remaining (named in the CI output): an mCODE example (eve-anyperson: it was ours, closed on
2026-11-22, below), a must-support type extension; IPS Bundle narratives. (The `{Base}` UCUM unit and
the numeric-looking entry were closed on 2026-11-13.)

## The decompiler's oracle (`tests/gofsh-ips-test.rkt`)
The GoFSH direction measured on a real package: every resource of the PUBLISHED IPS 2.0.1 package
(32 StructureDefinitions, 36 ValueSets, the CapabilityStatement, the examples) is decompiled with
`fhir->fsh`, written as FSH (one file per resource type), compiled back, and held to the package by
the same harness (`check-fsh-ig`: pairs, exact, complete, differential elements, difference classes).
Current: **117/117 paired; 117 exact; 438/438 differential elements** — the whole package round
trips — ratcheted (the first run: 48 exact, 3 elements). What it drove in `decompile.rkt`: Parents without their version pin (the
compiler reads a pinned core type too, `strip-core-version`); `resourceType` first inside an
embedded resource, a lone `_x` written at `x`; value sets' `codes from system X [and valueset …]
where p op v and …` (`filter->node`; the printer prints filter lists); logical models' element
carets, `Characteristics:` from the type-characteristics extensions, a logical type by name;
`^short`/`^definition` and every other element property as carets, `only <profile canonical>`,
`^binding.description` and the binding's extensions, `^mustSupport = false`; a plain slice's own
properties at `path[slice]`, an extension slice as `contains <url> named <slice>`; exact cards (a
published package's integers read back inexact); root-element rules at `.`; a type slice as its
choice path (`performedDateTime 0..1`); SUSHI's derived copies (a slice child under every slice,
equal in content) left to the compiler; the snapshot, narrative, date, publisher, contact and
jurisdiction (the IG Publisher's) not written. A conformance resource decompiles as a `#definition`
instance (`definition-types`), an Invariant carries its `XPath:`, and a logical model's other
extensions are indexed after its characteristics as PUBLISHED (the compiler writes a local Parent's
again).

## The decompiler's oracle 2: mCODE (`tests/gofsh-mcode-test.rkt`)
The published mCODE 4.0.0 package (349 resources, with US Core and Genomics Reporting in context)
decompiled, recompiled and compared the same way. Current: **349 paired; 348 exact, 348 with all
published content; 472/473 differential elements** — ratcheted. The residue is one example
(eve-anyperson) and the one differential element the forward corpus also misses.

## Real-IG corpus 5: Genomics Reporting 2.0.0 (`tests/ig-genomics-test.rkt`)
HL7 Genomics Reporting's own FSH (`tests/vendor/genomics-reporting-2.0.0`, HL7/genomics-reporting at
commit c2cf861 — the commit whose resource ids match the published package 46/46; the 2.0.0 tag's do
not) against fhir-spec's `hl7.fhir.uv.genomics-reporting-2.0.0.tgz`. What it adds: OperationDefinitions
and ConceptMaps as instances, deep component slicing through RuleSets, large code systems, examples
authored as Bundles. Current: **0 compile errors; 141 paired; 136 exact, 137 with all published
content; 254/259 differential elements** — ratcheted. It drove: `drop-unchanged` (SUSHI writes what
changes — a property equal to the Parent's element's leaves the differential), `extension[<Extension
name>]` resolved to the slice typed with it in the profile's OWN `contains` (`extension contains
GenomicReportNote named coded-note`, then `extension[GenomicReportNote] ^requirements`), quoted
concept codes (`$PHARMVAR#"CYP2C9 *2/*5"`) unquoted, the harness dropping the Publisher's
`structuredefinition-category`/`-security-category` extensions. Named residue, not chased: the
package was built by SUSHI 2.x, which wrote a type-specific choice path as an element of its own
(`Observation.valueQuantity`) where SUSHI 3 and we write the type slice (`value[x]:valueQuantity`,
5 differential elements); its OperationDefinitions and several examples drifted after publication
(parameter names, types, cardinalities; coding versions the FSH never writes; the examples it kept
in XML/JSON).

## SUSHI's importer tests as an oracle (`tests/sushi-importer-test.rkt`, `fsh/lint.rkt`)
SUSHI's own importer test suite (`tests/vendor/sushi-importer/cases.json`, 515 FSH texts extracted
from SUSHI 3.21.0's `FSHImporter*.test.ts` by `extract.py` — Apache-2.0; 111 of them with the error
or warning SUSHI logs, file and line) as a parse-and-diagnostics corpus: a text SUSHI rejects with an
error must produce an error here, on the same line when SUSHI names one; a text SUSHI accepts must
parse. Our side is `parse-fsh-doc/diagnostics` (parse.rkt): every entity's parse error (the other
entities still parse) plus the import-level checks SUSHI makes after parsing, in `lint.rkt` — a
second entity of a kind with one name, an alias redefined to another value, a metadata keyword
declared twice, an Instance without InstanceOf or with an unknown Usage, a cardinality with neither
side, an added element missing its min, max or short (the grammar makes the short optional, as
SUSHI's recovery does, so the lint can say which is missing), a choice of references or canonicals as
a value, a concept with a system in a CodeSystem, several concepts before a caret or insert rule in
a ValueSet, filter values of the wrong kind (`true`/`false` stay `(bool …)` in the datum so they are
told from strings), and `=`/`->` without their spaces. The parser enforces SUSHI's indentation rules
as positioned errors (two spaces per level, the first rule left-aligned, at most one level deeper
than the rule above, nothing indented under a path-less rule, `.` only at the top level).
`compile-project` parses through the same entry point, so a project reports every file's findings.
Current: **514/515 — 407 agree, 95 of them on SUSHI's own line, 12 where SUSHI logs an error its test leaves unasserted; 0 missed errors, 0 over-reports, 0 crashes; the one line elsewhere is the empty RuleSet, whose error SUSHI positions at the next entity** — ratcheted (agreements up, over-reports and crashes down). The
over-reports are read against SUSHI's source: a shape-asserting test (no message assertion) can
hide an error SUSHI did log — `* address 1..* Address` without a short does (BadDefs.fsh asserts
that very error). Remaining misses are named in the CI output.

## Raw SUSHI as an oracle (SUSHI 3.21.0, 2026-11-06)
The published packages are SUSHI output after the IG Publisher has run, so matching them can hide
what SUSHI itself writes. Running SUSHI 3.21.0 on the vendored IGs, the golden `.fsh` files and a
probe project showed what it really does, and fsh now does the same:
- `sushi-config.yaml` is read as YAML (`yaml.rkt`: block and flow collections, quoted and block
  scalars, comments; anchors, tags and multi-document streams are errors). `ig-config` keeps the
  whole tree for what the ImplementationGuide will need, and `fhirVersion` may be a list.
- `status` comes from the config (`fsh-config-status`) unless `^status` sets it. `version` is
  written only when the config says `FSHOnly: true` (`fsh-config-version`); otherwise the IG
  Publisher sets it. There is no more hard-coded `0.1.0`. The golden test runs with version 0.1.0,
  as the config SUSHI built it with.
- No `mapping` is written on a profile; the IG Publisher adds the base's, so the harness drops it
  as Publisher-added. A `Mapping:` entity writes only its own declaration.
- `Context:` compiles: a quoted item is `fhirpath`; an unquoted one is `extension` with the
  Extension's canonical when it names one (local or a dependency's), else `element`.
- The type-characteristics `can-bind` extension goes on R5+ Extensions only, not R4 ones.
- A root `^extension[Name]` (an alias without `$`, or an extension's name or id) resolves to the
  Extension's canonical. Before this, mCODE's 89 `^extension[FMM]` carets wrote the url "FMM";
  the harness's FMM normalisation hid it.
Measured against raw SUSHI (byte-identical apart from text/snapshot): IPS 102/118, mCODE 326/350,
golden 19/22 (the remaining diffs are differential details). The SUSHI outputs are not vendored yet.

## Editor and agent support (`fsh/support.rkt`)
What FSH offers the family's hubs through `fhir/lang/support` (the contract in the foundation): the
LSP server (fhir-lsp) loads `fsh/support` by its collection name. It
gives a document's diagnostics with its project (`compile-project #:texts`), the project's files, the
outline, hover (an element path in the base type's snapshot; a name's declaration), go to definition
across the project, completion (`support/complete.rkt`: keywords, Parent/InstanceOf types and
profiles, value sets after `from`, rule sets, invariants, the base type's elements at a path, flags).
`support/symbols.rkt` reads declarations,
aliases, rule paths and Parents from the TEXT (parser-free, so it works while a document does not
parse yet). The hubs know no FSH: a language change and its editor support live and test together here.

## Workspace support (`workspace.rkt`)
The workspace's `.fsh` files are one project: `check-fsh-project` with the workspace's canonical,
FHIR version and packages (`#:canonical`/`#:fhir-version`/`#:packages`, new on check-fsh-project and
compile-project — the packages go after a sushi-config's dependencies). `run` of a file = the
resources its entities compile to, each with the problems inside its span; `explain` of an entity =
its resource and problems (examples' validation issues traced to rules). Fixed with it: check.rkt's
fallback `ig-config` had 11 fields after the struct grew a 12th, so checking a project without a
sushi-config.yaml raised.

## Documentation for users and agents (2026-11-09; the family's pattern, cql first)
`guide.md` is the language for agents — official references, a cheat sheet, a worked example,
running it (command line, module, workspace), common problems with the messages they produce —
provided by `fsh/workspace` as `guide` (fhir-mcp's `learn://fsh`, replacing the hub's own
`learn/fsh.md`). `tests/guide-test.rkt` checks every ```fsh block as a project (no error, at least
one example validated) and that each quoted message is what the checker reports. The hub's old
cheat sheet used `#` comments (a parse error in FSH) and its example broke its own profile, which is
why the claims are tested. `.claude/skills/fsh/SKILL.md` is the workflow without MCP (every command
in it was run). `scribblings/fsh.scrbl` is the manual; `tests/docs-test.rkt` renders it and fails on
a broken reference to its sections or `fsh/…` bindings.
Writing them turned up silent mistakes, each now an error (SUSHI reports them too):
- a `Parent` nothing defines (not a FHIR type, nor a local profile/extension/logical model, nor in
  the packages) — `sd.rkt`; the profile used to compile with an invented base. Skipped when no SD
  index is available (undecidable).
- two definitions of one kind sharing an id (StructureDefinitions — Profile/Extension/Logical/
  Resource — ValueSets, CodeSystems; the id is `Id:` else the name) — `project.rkt`
  `duplicate-id-diagnostics`, at the later entity, naming the first.
- an `insert` of a RuleSet the project does not define — `compile.rkt` `unknown-ruleset!`, a rule
  diagnostic at the insert (it used to be left unexpanded).
- `check --capability` without a sushi-config.yaml now says so instead of failing to pack.
Then fixed (2026-11-09): a `valueString` in a slice narrowed to `value[x] only Quantity` went
unreported whenever ANOTHER slice of the same element pinned nothing at the discriminator (the
validator skipped every slice's member checks when any slice was undecidable; fhir-validation now
lets a slice that constrains nothing at its discriminator paths claim no entry). `check.rkt` traces
an issue that names a slice (`… in slice 'diastolic' …`) to that slice's rules, in the instance and
in the profile (`trace-rule #:slice`; it went to the first `component[…]` rule). guide.md lists the
message and guide-test pins both lines.

## Quality and performance pass (2026-11-09)
Held to a dump of the IPS, mCODE, Genomics and golden projects compiled, `fsh check` on mCODE and
the published IPS package decompiled: identical before and after (with the foundation's pass, see
the main repo's CLAUDE.md). mCODE compiles in 9.8 s (12.6), golden in 2.6 s (6.1), `check` on
mCODE 15.1 s (18.9) — most of the gain is the foundation's lazy package index.
- One definition each, in `parser/ast.rkt`: `entity-rules`, `rule-target-path` (was `rule-path*`,
  written identically in parse.rkt and lint.rkt) and `map-rule-path` (parse's `in-context`,
  compile's `prefix-rule` and sd's rewrite of extension slices all rewrote rule paths their own
  way; compile's and sd's skipped mapping and content-reference rules, so an `insert` under a path
  left a RuleSet's mapping rules unprefixed). `sd.rkt`'s `rule-path-of` stays separate on purpose:
  it is the rules that CONSTRAIN an element, which the element-path check and the trace rely on.
- `instance-id` is one function (compile.rkt, exported): compile honoured an `* id = "…"` rule,
  check and pack did not, so such an instance packed with `Usage: #definition` went to
  `package/example/` (project.rkt's test pins it).
- Per-document memo of RuleSet instantiations (by substituted text; mCODE: 866 inserts, 716
  distinct) and their `{param}` patterns compiled once per instantiation, not per token;
  `fill-embedded-profiles` tests a prefix instead of compiling a regexp per (slice, element) pair;
  `base-element-names` per (package context, type).
- Removed: unused requires (six modules carried the same 20-line block), `inherited-mappings`
  (provided, unused since profiles stopped writing `mapping`), an always-true test in check.rkt,
  `instance.rkt`'s copy of racket's `assf`; sd.rkt's `hash-set*` (which shadowed racket's with
  different semantics) is `hash-set-present*`.
- The remaining cost is parsing: brag's CFG parser ~70 µs a token (lexing all three IGs: 0.3 s;
  parsing them: ~10 s), and RuleSet bodies re-parsed per distinct instantiation (3.6 s of mCODE's
  5.2 s compile). Group size for long entities (`rules-per-parse`) was measured at 1-32: 16 is
  near the best, so it stays. (Superseded on 2026-11-13: the parse is remembered by token shape,
  every entity is parsed rule by rule, and the per-document memo of instantiations is gone; and on
  2026-11-14: entities are read by descent, brag only what descent leaves.)

## Claude as the user (2026-11-09)
What an agent working through fhir-mcp needed (the main repo's CLAUDE.md, "Claude as the user"):
- The decompiler writes idiomatic instances: a Coding, a CodeableConcept with one coding and nothing
  else, a UCUM Quantity (`6.2 '%'`, the unit as display when it differs from the code) and a plain
  `Type/id` Reference (`Reference(Patient/ann)`) are one rule each (`compact-value`), only when that
  rule compiles back to exactly the JSON; anything else stays per leaf, and `_x` siblings are never
  compacted. The element's type comes from the tower (`element-fhir-type`), an embedded resource
  restarts the type root. GoFSH IPS 117/117 and mCODE 341/349 exact, unchanged; fhir-mcp's
  `describe(ref, as: "fsh")` uses it.
- An `InstanceOf` nothing defines is an error at the instance, with a suggestion
  (`check-instance-of!` in sd.rkt, called by compile-entity), as an unknown Parent already was;
  undecidable without packages; an R5 resource in an R4 project is accepted, as SUSHI does (IPS's
  ActorDefinitions, `r5-resource?`).
- A binding to a value set nothing defines is a warning at the rule (it was silently kept as a name).
- A `code` element decompiles as `#code` (`* status = #final`), as FSH is written (it compiled back
  the same as `"final"`); the corpora are unchanged.

- A `#lang fsh` module compiles with the nearest sushi-config.yaml (beside it or up to two levels:
  canonical, FHIR version, dependencies — `with-config` in base.rkt), as `raco fsh` does, and provides
  `canonical-of` (a definition's url by name or id; tests/module-config-test.rkt). `raco fsh check` on
  a path that does not exist exits 2 (it reported "0 examples, 0 errors").

- **New users, round 3** (2026-11-09): `check-fsh-project #:profiles` (type -> canonicals) holds each
  example to those profiles too — a workspace's constraints (workspace.yaml `profiles`), passed by
  fsh/workspace. Two Instances of one InstanceOf with one id are a duplicate (Usage #inline excepted).

- **New users, round 5** (2026-11-09): the `#lang fsh` reader runs `compile-doc/diagnostics` (under the
  nearest sushi-config.yaml, `with-config`, now exported by base.rkt) and raises the first RULE-level
  error at its rule — a profile's `* birthdate 1..1` fails `raco make` as FML's and CQL's mistakes do
  (it built, then every valid Patient failed validation). Entity-level errors (a Parent or RuleSet
  another file defines) are not raised there: a module compiles alone. `tests/lang-check-test.rkt`.

- **New users, round 6** (2026-11-09): `compile-project`/`check-fsh-project #:context dirs` and
  `raco fsh check <dir> --context <dir>` — another folder's definitions in context (its instances
  dropped, its problems not reported), so failing examples live apart (`tests/context-test.rkt`);
  a parse error on a line where a number is followed by a bare unit says to quote it (`hinted`).

- **New users, round 7** (2026-11-10): an invariant broken at the resource names what it found
  (fhir-validation's `found-text`: `… (found value.ofType(Quantity) = 300 '/min')`), and `check.rkt`
  traces it to the instance rule writing that element (`* valueQuantity = 300 '/min'`), not the
  instance header. `tests/invariant-trace-test.rkt`.

- **New users, round 8** (2026-11-10): the invariant evidence names an item by index
  (`found component[0].valueQuantity = 20 'kPa'`) and `check.rkt` takes the instance rule whose path
  starts with it as written; "found no …" (something missing) stays at the instance. A required element
  no rule of the instance writes says `(no rule of <instance> writes `birthDate`)`.

- **New users, round 9** (2026-11-10): "constrained by profile …" cites a profile rule only when it
  imposes the kind of constraint broken (`constraint-kinds` in check.rkt); `raco fsh check` prints the
  canonical in use (the default `http://example.org` when no sushi-config.yaml sets one).

- **New users, round 10** (2026-11-10): `canonical-of` with a name no definition has suggests the
  nearest and lists the defined names; `raco fsh check` names a profile rule's file relative to the
  current directory (absolute when that would climb out); guide.md shows a `#lang fsh` file and the
  error Racket gives without the line.

- **New users, round 15** (2026-11-10): an InstanceOf or Parent not found that a folder beside the
  project defines is said with the flag to add (`` (`IntakePatient` is defined in fsh/intake.fsh: check
  with `--context fsh`) ``; `with-context-hint` in check.rkt, the sibling's .fsh files read as text).

- **New users, round 18** (2026-11-10): `* birthDate = "1940-02-30"` is an error at its rule (the
  validator checks the calendar now; `tests/calendar-test.rkt`); `raco fsh check`'s default canonical
  note is `canonical: http://example.org (default)`.

- **New users, round 20** (2026-11-10): two instances with one id in two files keep their own problems
  (check.rkt pairs artifacts with instances by order — the k-th artifact with an id is the k-th instance
  with it; `instances` maps an id to every instance); `tests/duplicate-id-test.rkt`.

- **New users, round 28** (2026-11-11): the `#lang fsh` reader gives each `(fsh-entity ast loc)` form its
  entity's position; the module compiles with `compile-module` (base.rkt), which raises an entity that
  fails as one positioned line (`raise-diagnostic`) with `context-hint.rkt`'s hint (moved from check.rkt;
  `#:module? #t` says to require the sibling's module first). `external-sd` and `check-instance-of!`
  also find a StructureDefinition a required module registered (`registered-sd`, by url, id or name), so
  `(require "profiles/intake.fsh" "bad/bad.fsh")` builds. `tests/module-context-test.rkt`.

## The implementation guide as a language (2026-11-12; the main repo's `docs/store-as-codebase.md`)
`sushi-config.yaml` is a language of its own here, with SUSHI's syntax: `ig.rkt` compiles it to the
ImplementationGuide (`implementation-guide config resources #:labels`): id, url, version, name (made
from the id when absent), title, status (draft when absent), publisher and its contact, jurisdiction
(`system#code "display"`), packageId, license, fhirVersion, `dependsOn` (the file's uri, else the
dependency package's own canonical + `/ImplementationGuide/<id>`, else the registry's form),
`global` (`Type: profile`, a list, or `{type, profile}` items), `definition.resource` — one per
resource: a resource with a `url` is a definition, any other an example, of the first profile it
claims that THIS guide defines (R4 exampleBoolean/exampleCanonical, R5 isExample/profile), named
and described by its FSH Instance's `Title:`/`Description:` (`instance-labels`, the k-th resource
with an id being the k-th instance with it) — and `definition.parameter` (R4: the ten codes FHIR
binds; any other as the tools' ig-parameter extension; R5: a Coding). Pages, menus and templates
are the IG Publisher's and are not written. `ig-diagnostics` positions every problem at its key
(`key-line`): no id, no canonical, no version (CRMI: every artifact has one), a status that is
none of FHIR's, a dependency no package at hand provides (a warning: IPS compiles without two of
its own), a `global` profile nothing defines. `ig-workspace.rkt` is the workspace support (id
"ig", `composes-workspace`): the guide of the workspace root's file, listing what the hub
registered for the other languages, its problems and the resource's own ($validate); `run` is its
facts and one row per listed resource; `ig-guide.md` is `learn://ig`. The reading of the file is
the foundation's — `fhir/ig-config` (`parse-ig-config`, and what the struct's fields do not hold:
`ig-config-depends-on`, `ig-config-globals`, `ig-config-experimental`, `ig-config-fhir-versions`)
and `fhir/yaml` — re-exported here as `fsh/ig-config` and `fsh/yaml`: the workspace reads the guide
too, and there is ONE reader. ig.rkt builds each element of the resource in a function named for
it (`contact`, `depends-on-element`, `resource-elements`, `definition`).
Oracle (`tests/ig-test.rkt`, with the guide's claims): IPS 2.0.1 and mCODE 4.0.0 from their own
sushi-config.yaml and FSH against the ImplementationGuide in the published package — header
elements equal, every stated dependency as published, **117/117 and 349/349 resources listed, none
more**, which are examples 117/117 and 349/349; ratcheted: example profiles 116/117 (an instance
claiming two local profiles is an example of its InstanceOf) and 349/349, names 94 and 348,
descriptions 90 and 348.
**Back to the file** (2026-11-12): `implementation-guide->config-text` (ig.rkt) hands an
ImplementationGuide back as the sushi-config.yaml that states it — SUSHI's keys in its
documentation's order; `package: version` for a dependency when that compiles back to the entry,
else its `id`/`uri` too; `global` and `parameters` grouped by key; a multi-line description as a
`|-` block; a scalar plain when `fhir/yaml` reads it back as the same text, else quoted; what the
guide lists is not written (it is derived). The law (`tests/ig-test.rkt` 3), on the published IPS
2.0.1, mCODE 4.0.0 and CRMI 2.0.0 guides: the text compiles to the guide's header, every
dependency, its globals and its parameters again (the Publisher writes each tool parameter twice,
its code once as a string and once as a code: one entry), and is a fixpoint. fhir-mcp uses it to
read a workspace's guide from its store and to hand it back as the file (`learn://ig`, "The store
is the guide; the files are working copies").
**Pins** (2026-11-12): `implementation-guide` contains the guide's expansion parameters — the
Parameters resource `parameters: path-expansion-params: …/Parameters-<id>.json` names
(`ig-config-expansion-parameters`, in the foundation) among the resources it lists — under CRMI's
`cqf-expansionParameters` extension (`#<id>`). `ig-workspace.rkt` finds that Parameters among the
workspace's resources, else in the data (`current-data-source`), lists it, and warns at the key
when nothing defines it. ig-guide.md, "Pinning versions" (its `pins` block is what fhir-mcp's
pins-test stages).

**The workspace's own files** (2026-11-13): `compile-project`/`check-fsh-project #:files` — the
project's `.fsh` and map files given, in place of every one under the directory; `workspace.rkt`
gives `workspace-files`. The workspace support compiled everything under the root: a data directory
of FSH, or the text export of the store (`export/`, fhir-mcp), was compiled as a second copy and the
guide listed each definition twice (found by the export's law: put back, it must be "nothing to
commit"). ig-guide.md: "The store in git: the text export", "What depends on what".

**The editor compiles the project** (2026-11-13): `support.rkt`'s `diagnose` handed the document's
own path to `compile-project`, so the language server compiled that file alone and reported a Parent,
InstanceOf or RuleSet of a sibling file as not found (go to definition found it). It compiles
`project-root` now, with the document's text over its file; a problem in another file is published on
that file (fhir-lsp groups by uri). Found writing fhir-lsp's manual, which had said so all along.

**Found writing the manual** (2026-11-13). Each has a test doing what the writer did:
- A dependency on a version other than the unversioned package at hand (`hl7.fhir.uv.ips: 2.0.1`
  beside `hl7.fhir.uv.ips.tgz`) crashed with `untar: bad number`: fhir/ig-config had a tar reader of
  its own that misread any package whose package.json was not its last entry. Packages are found by
  the foundation's `fhir/package-set` (`find-package`). `raco fsh check` names a dependency nothing
  provides, as `raco fsh <dir>` did (`check-report-missing`).
- A profile's OWN required value set is enforced on the examples (`* gender from BinarySex
  (required)` let `#other` through): the validator now decides a binding from the value sets of the
  packages in context when the tower has no expansion for it (fhir-validation `context-terminology`).
  `tests/own-binding-test.rkt`.
- `InstanceOf` a Logical model by its NAME (it had to be the Id): `instance-base` follows
  `current-logicals` to the registered type. Two artifacts that would take one file name (two
  instances of a logical model, which has no id) get `-2`, `-3` (`artifact-file-names`, pack.rkt).
  Then (same day): an id-less resource's file is named by its Instance (`intake-ann-intake.json`;
  project.rkt `unnamed-instances`, `project-file-names`), in the output folder AND in the package —
  `--pack` wrote every id-less resource to one `<type>-resource.json`, the later over the earlier.
- The `--context` hint took the project's own folder for a sibling (`.` is "/a/b/", a listed folder
  "/a/b"): a profile that failed to compile was "defined in" its own file. Folders are compared as
  directory paths (context-hint.rkt).
- `raco fsh <dir>` writes each resource as FHIR writes it (`write-fhir-json`, indented; the keys
  were sorted by name), and `--pack` without `-o` writes the package alone (it left a
  `fsh-generated/` beside the sources).
- `fsh->fhir` loads the tower `fsh-fhir-version` names when the program has loaded none (an
  Instance of a profile in the same text was "InstanceOf not found"). `tests/no-tower-test.rkt`.

**An editor's lock file is no source** (2026-11-13; found running the fhir-lsp manual's Emacs
configuration in Emacs): `fsh-files` and `map-files` (project.rkt `source-files`) skip files and
folders whose names start with a dot and take only what exists. Emacs writes `.#bp.fsh`, a link to
nothing, beside a buffer as soon as it changes, and the project failed with "cannot open input
file" on every keystroke after the first.

## Quality, performance and SUSHI alignment pass (2026-11-13)
Held to a dump of what the code produces over every corpus (IPS, mCODE, Genomics, Plan-Net and HRex
compiled as projects, with their diagnostics; `check` on mCODE; golden; the published IPS and mCODE
packages decompiled; every corpus file parsed, with each rule's position; the 515 importer texts
with their diagnostics): identical after every refactoring and speed change; each alignment below
changes it, and is said. Tests 620 -> 661.

**Speed** (medians of 3, same machine): mCODE compiles in 2.9 s (6.8), IPS 3.1 s (5.4), Genomics
1.8 s (5.1); `check` on mCODE 4.4 s (8.3); the whole test suite 1 min 36 s (2 min 04 s).
- **The parse is remembered by its shape** (parser/parse.rkt `parse-tokens`). A context-free parse is
  decided by the token TYPES; the values ride along to the leaves. So a type sequence is parsed once,
  with each value replaced by its token's index (a Template), and every later token list of that
  shape is the template filled (`fill-template`). A shape that does not parse is not remembered:
  the real tokens are parsed again, so the error is brag's own at their positions. Every entity is
  now parsed rule by rule (header, then header + each `*` rule: the path long entities always took;
  `rules-per-parse` is gone), so the shapes repeat: mCODE's parse 2.7 s -> 0.3 s, and the 866
  parameterized inserts cost a lexing each (2.2 s -> ~0). The table is cleared at 20,000 shapes.
  This is instead of substituting parameters in parsed rules (the brief's idea): it needs no
  judgement of where a parameter may land, because the text is still lexed as it always was.
  (Since 2026-11-14 brag, and so this table, sees only what descent.rkt leaves — below; the table
  still pays for itself there: without it the corpus parse is 0.86 s, with it 0.51 s.)
- `instantiate-ruleset` lost its per-document memo (`current-instantiations`): nothing left to save.
- fml is loaded only when a project has map files (project.rkt `parse-maps`: ~0.25 s per compile).
- Regexps built per pair or per element are built once (sd.rkt `copy-slice-children`,
  `rewrite-extension-slices`; compile.rkt `scan-base-element-names`; instance.rkt
  `fill-slice-children`); `compiled-on-demand` memoises by entity identity (it hashed the whole
  entity structure on every lookup).

**Bugs found on the way** (each with a test that fails without the fix):
- **Primitive types were types only by accident** (context.rkt requires fhir/primitives/primitives
  for effect). They are registered by that module, not by a tower; fsh never loaded it, so
  `* effective[x] only dateTime` compiled to `{code: dateTime, profile: […/dateTime]}` unless
  something else in the process had loaded them. `raco fsh` was right only because compiling a
  project loaded fml (-> fhirpath -> primitives); `fsh->fhir` alone and EVERY corpus test were wrong,
  which is what the old "28 profiles" residue was. `tests/primitive-types-test.rkt` (a process of its
  own). This alone: IPS 94 -> 103 exact, mCODE 311 -> 323.
- **`Reference(X|7.0.0)` was refused as a `|` list** (lint.rkt `piped-reference?`): HRex's own FSH
  did not compile as a project (`raco fsh tests/vendor/hrex-1.1.0`: four lint errors, nothing
  written; the corpus test parses without the lint, so it never showed). A `|` beside whitespace
  lists targets (SUSHI's error); inside a name it is a version, as FSHLexer.g4's REFERENCE reads it.
- **`raco fsh` with no argument** was `car` of the empty list. cli.rkt's arguments are parsed by
  `parse-args` into a Command (data, tested); `tests/cli-test.rkt` runs the command line.
- **A problem in a rule a parameterized RuleSet makes** was positioned in the instantiated text
  (`<input>:2:5`): its rules are located at the insert (`instantiate-ruleset #:at`), and a rule
  copied under a path keeps its position (`prefix-rule`).
- **An Invariant's indented rules** were read as written at the top level (`apply-indentation` had no
  clause for it; SUSHI's own importer cases 78 and 79); a Mapping's `insert`s were never expanded.

**SUSHI alignment** (tests/sushi-alignment-test.rkt, one case each; the floors raised):
exact / with all published content — IPS 94/108 -> **108/111**, mCODE 311/339 -> **338/347**,
Plan-Net 84/99 -> **104/105**, HRex 31/46 -> **46/46**, Genomics 121/129 -> **134/137**; GoFSH mCODE
341/345 -> **348/348**; importer 514/515 (407 + 95 + 12).
- The differential holds what CHANGES against the definition an element starts from
  (`inherited-element`, `drop-unchanged`): the Parent's element; else, for an element that is not a
  new slice, the Parent's element outside the slices, else the base definition through the
  datatypes (`base-element`) — under what this profile had already said of the element outside the
  slices when the rules first reached the slice's one (`current-slice-origins`, recorded by
  `ensure`). `* name.family 0..1 MS` writes `mustSupport` alone; IPS's Composition no longer
  repeats `section.title`'s constraints in every section slice.
- `extension contains …` adds the url slicing only where the element is not sliced yet
  (`contain-slices`): the Parent's may be, and a datatype's `extension` always is.
- A type-specific choice path addresses the choice itself once the PARENT narrowed it to one type
  (`narrowed-choice` asks the Parent's element too).
- Order (`snapshot-order`, moved from caret-apply.rkt to sd.rkt beside `base-element`): an element
  below a datatype stands where the datatype's definition has it (`datatype-position`:
  `telecom.extension` before `telecom.system`); the Parent's slices come in its snapshot's order
  (`profile-slices` seeds the declarations; a slice is keyed by its element path and full name, so
  nested and re-slices are found).
- Instances: an object assigned where an object stands is laid over it (`set-field`, `laid-over`:
  SUSHI's `Object.assign` — `coding.version` then `coding = …` keeps the version); an element the
  instance writes holds the pattern its profile pins there, required or not (`fill-used-patterns`:
  Genomics' TMB unit, the old `{Base}` residue); `Title:`/`Description:` fill only a `Usage:
  #definition` instance's elements (`titled`); a number names an instance to embed (`coerce`).
- `Target:` unquoted is a lint error (`unquoted-target`; FSH.g4: `target: KW_TARGET STRING`).
- The harness classifies what OURS writes beyond the published resource (`surplus`, `long-list`):
  exact < contained had no class before, and that is where most of the above was found. It drops a
  SearchParameter's `xpath` (the IG Publisher removes it; the FSH writes it).

**Quality**: parser/ast.rkt has `entity-name`, `entity-metadata`, `with-entity-rules` (the ladders
in parse, compile, lint and project are gone); compile.rkt's 150-line `compile-doc/errors` is a
driver over named table builders (`alias-table`, `profile-table`, `definition-table`,
`invariant-table`, `instance-table`, `own-slice-orders`, `slice-orders`, `compiled-on-demand`) and
returns outcomes instead of `set!`-ing an error list; sd.rkt's `fold-sd-rules` hands its long
clauses to `carries-flags?`, `only-types`, `contain-slices`, `named-extension-url`; lint.rkt's
three `begin0`/mutable-hash accumulators are folds; check.rkt pairs artifacts with instances by a
fold, builds its fallback config from an empty guide file (the positional `ig-config` broke once
already) and lost four unused imports and a cache of a `member`; context-hint.rkt finds a folder's
files as the project does (`fsh-files`).

**Departures decided against, or left**:
- A quantity without a display gets the UCUM code as its `unit` (`coerce`); SUSHI writes none
  (~20 corpus examples). Left: cql's and fhir-mcp's tested guides read that `unit` from FSH data;
  changing it is one line here, one in the decompiler (`quantity-value`), and their guides. Said in
  the manual's Limits and guide.md.
- The importer's one line elsewhere (an empty RuleSet): SUSHI positions the error at the end of the
  input; here it is at the RuleSet's name, where it is fixed.
- The lexer reads any `Reference(…)`/`Canonical(…)` up to its `)` and any word after
  `Characteristics:`, more than FSHLexer.g4 does, so that the lint can say the mistake where it is:
  the `|` list of targets, a characteristic without its `#` (`bare-characteristics`).
- Still differing: four Plan-Net profiles (an element SUSHI leaves out: `Location.type MS`, a nested
  extension slice); `^comment = ""` written as an empty string (2 mCODE profiles); a must-support
  extension on a `targetProfile` (`^type[0].targetProfile[1].extension…`, 1); IPS Bundle narratives;
  Genomics' SUSHI 2 shapes and drifted OperationDefinitions.
- A profile NAMED like a registered type (`Profile: Base`) is taken for the type when another names
  it as Parent (SUSHI looks among the project's definitions first). Not fixed.
- instance.rkt's `resolve-soft-indices` (one function, seven mutable tables) and decompile.rkt were
  left as they are: both are pinned by the corpora, neither was in the way.

## Read by descent, held to the grammar (2026-11-14)
(Superseded on 2026-12-07, at the end of this file: descent.rkt reads every entity and refuses every
text that is not FSH; brag reads nothing when a program runs.)
The owner's rule: keep brag "for testing since it helps tie the implementation to the published
antlr grammar". So `parser/grammar.rkt` (brag, ported from SUSHI's FSH.g4) stays the definition of
FSH text and the reader of every error, and `parser/descent.rkt` reads it fast:
- **descent.rkt** (`descend-parts`, `descend-entity`) reads one entity's tokens straight to brag's
  `parse-to-datum` datum for `entity` (the `/` cuts and the `@mostAlphaKeywords` splice as the
  grammar has them, so `lower-entity`, the indentation and everything after are unchanged). The
  header (keyword, name, metadata) is read by a table of what each entity allows (`entity-specs`);
  each rule, between its STAR and the next, by trying every rule kind the entity allows
  (`rule-contexts`, the grammar's alternatives in order, wrappers and all) — a kind matches only when
  it reads every token. Inside a rule each choice is decided by the next token or two; the three
  values the grammar reads two ways (a NUMBER/DATETIME/TIME also a name, `true` a bool or a name, a
  code also a quantity) are read as brag reads them (`value!`). It only ever ACCEPTS: a header it does
  not take makes the whole entity brag's (`#f`), a rule no kind reads or two kinds read is a hole.
  Two kinds read `* ^x = v` and `* insert R` in a ValueSet or a RuleSet (caretValueRule or
  codeCaretValueRule with no code, insertRule or codeInsertRule) and `* #a` in a RuleSet (concept or
  vsComponent): brag's choice is the first of its parallel attempts to finish, not the grammar's
  order — `* insert R` is an insertRule, `* insert R(x)` a codeInsertRule (the corpus found that) —
  so those rules are left to brag.
- **The seam** (parse.rkt `parse-reals`): descent's parts, each hole read by brag exactly as
  `parse-reals/brag` (the old path, unchanged) reads it — the header and that rule, through the shape
  templates — and the whole old path when descent does not take the header. So every error, its
  position and the "ends after" probe are brag's, as before. `parse-fsh-doc/diagnostics/brag` is the
  brag-only reading (a parameter, `descent?`); the `grammar` submodule gives the test
  `parse-reals`, `parse-reals/brag` and `parse-tokens`.
- **tests/descent-test.rkt** holds the two to the same Outcome at three levels — a document (the
  entities and the diagnostics, as strings), an entity (production vs brag's rule-by-rule datum, or
  the same error), and every token list brag is given (header, header + each rule: descent, where it
  reads the list, vs `g:parse-to-datum`, one list per shape) — over every vendored guide's FSH (IPS,
  mCODE, Genomics, Plan-Net, HRex), the golden corpus, the 515 importer texts as written and
  left-aligned, guide.md's and ig-guide.md's blocks, every value form in every place a value stands
  (1,035 texts), 2,000 generated entities (seeded, one in four broken) and 4,000 token soups:
  0 disagreements. Counted and floored: descent reads 23,064 of the guides' 23,696 rules itself
  (1,201 of 1,382 entities whole; the 632 left are ValueSet and RuleSet carets and inserts),
  775 of the importer texts' 837, 1,109 of the 1,195 generated entities brag reads; of the soups
  it reads the 96 brag reads and nothing else. A planted bug (a ratio's parts swapped) fails it in
  three groups (importer 21, values 298, generated 240 disagreements); the guides hold no ratio.
- **Measured** (one machine, back to back, medians of 3; other work was running, load ~1):
  the parse alone of the 291 corpus files in a cold process 866 -> 538 ms (lexing is now most of it:
  sampled in mCODE's compile, `parse-reals` 40 ms and lexing 240 ms of the parse's ~360 ms; it was
  `parse-reals` ~1,070 ms), the importer texts 369 -> 99 ms;
  `raco fsh` mCODE 6.3 -> 5.4 s (in process 3.4 -> 2.9 s: the 866 RuleSet instantiations no longer
  each fail brag's header-alone parse), IPS 4.7 -> 4.7 s and Genomics 4.8 -> 5.0 s (in process 3.4 ->
  3.5, 2.2 -> 2.0: within noise — their parse was already mostly template hits); `raco fsh check`
  mCODE 6.1 -> 5.4 s; tests/sushi-importer-test.rkt 1.10 -> 0.92 s. The suite gained the 25 s test.

**A code with spaces, compact** (2026-11-15): the decompiler writes a single-coding concept or a
Coding whose code holds spaces as one rule, `system#"Cardiovascular (Pulses)"` (it wrote one rule per
element); fhir-mcp's FSH answers alias the systems a text repeats. GoFSH IPS 117/117, mCODE 348/349.

## What a model writes: canonicals with pins, unknown types, displays in patterns (2026-11-16)
Found by fhir-examples' spec bench asking a model to state a published profile's requirements in
FSH (the same task as FHIR JSON, one oracle): with the requirements stated in words the JSON
answers were perfect, and every FSH loss but a handful was THIS compiler, silently. Re-scoring the
same 72 round-1 FSH answers under the fixes took them from 1134 to 1416 of 1431 facets (79% ->
99%). `tests/versioned-canonical-test.rkt`.
- **A core type by its canonical, pinned or not, is the type** (instance.rkt `versioned`,
  `core-type-name`; sd.rkt `strip-core-version`): `Parent:
  http://hl7.org/fhir/StructureDefinition/Condition|4.0.1` — as a published baseDefinition reads,
  and as SUSHI accepts — was taken for a type NAME: `type` was the whole url, every element id was
  rooted at it, an Instance of the profile was "InstanceOf not found" (its suggestion flipping
  between the profile's name and id each round), and nothing said why. `instance-base` ends a
  Parent chain at such a canonical too.
- **A `|version` pin is no part of what is looked up** (sd.rkt `aliased+versioned`,
  `type->jsexpr`, `named-extension-url`): `only <profile canonical>|2.0.1`, `only $alias|5.3.0`,
  an alias whose value carries a pin, `extension contains <url>|5.3.0 named x` — the code was the
  canonical's last step, pin and all. The pin stays on the profile's canonical (SUSHI). On an
  `extension` element a profile is an Extension's, resolved or not (`as-extension`: its package
  may be absent).
- **A value set in a binding with a pin** (sd.rkt `valueset-url`): `from PregnancyStatusUvIps|2.0.1`,
  `from $alias|2.0.1` — looked up without the pin, which stays on the canonical; it was "value set
  … not found" (a warning that cost a model a second round) and the binding named no url.
- **A type in `only` that nothing defines is an error at its rule**, with the nearest name
  (compile.rkt's rule pre-pass, sd.rkt `unknown-only-type`; SUSHI: "No definition for the type …
  could be found"): `only CodeableConceptUvIps` (the IG's name is CodeableConceptIPS) became the
  element's type code as written. A url is not judged (a dependency may not be installed), nor
  anything without the packages. The five IG corpora have none.
- **A display in a code a profile assigns is a warning at the rule**: it becomes part of the
  pattern, so every instance must carry exactly that display. Published practice leaves it out
  (88 of 92 pattern codings in US Core, IPS and mCODE; the four are mCODE's DeauvilleScale and
  LymphomaStage, which pack-test now counts); a model writes it from habit.
Floors unchanged: IPS 108/111, mCODE 338/347, Plan-Net 104/105, HRex 46/46, Genomics 134/137,
GoFSH 117 and 348, importer 514/515, golden 22/22.

## An instance of its profile (2026-11-16; `instance-of.rkt`)
fhir-examples' size measurement: an FSH instance as `fhir->fsh` writes it is 96% of compact JSON in
a model's tokens — the same data, a line to a value. What shortens it is what the PROFILE knows.
- **`fhir->fsh/of-profile`** (`fsh/instance-of`) writes a resource as an author would: `InstanceOf`
  the one profile it claims (by name, else id, else canonical), entries by the profile's slice
  names (`component[tumorLongestDimension]`), a lone `[0]` unwritten, and no rule the compiler
  writes by itself (`assign-required`'s fixed and required values, `meta.profile`, `Usage`). It
  asks the COMPILER and never guesses: each step is kept only when the text still compiles
  (`fsh->fhir`, in the caller's `current-sd-packages`, registry and `fsh-fhir-version`) to exactly
  the resource, numbers compared as exact. So the law holds by construction; past 150 rules the
  rule-by-rule step is skipped (a compile per rule). A resource claiming no single profile, or one
  nothing in context defines, is `fhir->fsh`'s text.
- **A registered profile fills as a local one does** (instance.rkt `profile-elements`,
  `profile-slices`): a profile a required `#lang fsh` module (or a workspace) registered has a
  differential and no snapshot, and an Instance of it got no required or fixed value — only
  dependency packages' profiles did. It is read as a profile of the document is: its base's
  elements, its own over them.
- `tests/instance-of-test.rkt`: every fourth IPS and mCODE example (52): 48 stated as instances
  of their profile, 34 with an entry by its slice, 84% of `fhir->fsh`'s characters — floors — and
  each compiles back to exactly its resource. mCODE's tumor-size example: 968 characters as compact
  JSON, 739 as `fhir->fsh` writes it, 537 as an instance of TumorSize. Suite 752 tests.
- Used by fhir-mcp for data no commit kept a text for (`describe … as=source`, the text export).

## One extension, named by its slice or by its Extension (2026-11-22)
`extension[race]` (the slice) and `extension[USCoreRace]` (the Extension the slice is typed with)
in one instance are the same entry: SUSHI assigns both to it, the later values replacing the
earlier. They were two slice names here, so mCODE's cancer-patient-eve-anyperson compiled with two
race and two birth-sex extensions — the difference from the published JSON this file had put down
to the example. `instance.rkt` `by-slice-name` rewrites a top-level `extension[Name]` step to the
slice the InstanceOf profile types with that Extension before positions are given
(`instance-paths`). Found by fhir-validation once it checked a slice's maximum
(`slice 'race' allows 1, found 2`, from `raco fsh check` on mCODE; the main repo's CLAUDE.md,
"The validator held to HL7's"). `tests/sushi-alignment-test.rkt` has the case. mCODE from FSH: 338 ->
**339 exact, 347 -> 348 with all published content** (floors raised).


## Held to SUSHI, text by text (2026-11-23)
fhir-examples' value experiment H, part 3 (its `value-experiment/PROTOCOL.md`; `reference/
fsh-cases.rkt`, `fsh-reference.rkt`, `SushiReference.js`): SUSHI 3.21.1 run as a library (what its
own `sushiClient.fshToFhir` runs, its definitions loaded once; held to that client on fifty
texts) and this compiler (`compile-project`, a config of the same facts) over 2,802 whole FSH
texts — SUSHI's 515 importer test inputs, the 22 golden texts and the guide's blocks, and each
changed in one rule line (a rule removed, a cardinality, a flag, a binding's strength, `(exactly)`,
an assigned value). An answer is `error` or the resources written; a third of the published
texts were the sample whose disagreements were read by cause, the rest only counted. As first
measured the two gave the same answer on 57.6% of the texts and the same verdict (error or not)
on 75.5%: SUSHI reported an error on 664 texts where this compiler reported none. After what the
sample showed was fixed: 84.0% and 87.5%, and no text left on which this compiler alone errs.
What was this compiler's, each with a case in `tests/sushi-reference-test.rkt`:
- **Written differently.** A configuration without a `status` means `draft`, as SUSHI's command
  line writes (project.rkt; no configuration at all keeps the compiler's own `active`); a profile
  that changes nothing has its root element as its differential (sd.rkt: it had none); an
  Extension that says nothing of its value or sub-extensions fixes its url and no more
  (`add-extension-scaffold`: it wrote a bare root and `extension 0..0`); a value set that includes
  nothing has no `compose` (it was `{}`); a concept named again (`* #anteater`, to hang a caret
  under it) keeps its display (`insert-concept`); the flags `TU`, `N` and `D` are the element's
  standards status — FHIR's `structuredefinition-standards-status` extension — also where the base
  element carries the same one (`apply-flags`, `standards-status`; they were read and dropped).
- **A Ratio assigned in a profile raised** (`jsexpr->string` of the AST's ratio): `fsh-ratio` is a
  value (`coerce`, `value-type-code`; ast.rkt lowers its parts).
- **A unit with its display and no number** (`* valueQuantity = '[lb_av]' "lb"`) was lowered as a
  number and a unit: the unit became the value, the display the code (ast.rkt `lower-value`).
- **Errors SUSHI reports and this compiler did not** (compile.rkt `structure-rule-checks!`,
  `check-id!`; sd.rkt; terminology.rkt; instance.rkt `coerce`): a binding to a name that is no
  value set (it was a warning); a code's system, or a value set's, that is no alias, no code
  system of the project or its packages and no url (`foo#bar` was written as the system "foo";
  only where the value keeps its system — a `code` element takes the code alone); an id that is
  no FHIR id; a cardinality that does not fit within the base type's; `contains` on an element
  nothing says how to slice; an extension slice with no Extension behind it, outside an
  Extension; an invariant no Invariant defines; a Parent nothing defines for an Extension or a
  Logical model. The cardinality and slicing checks are decided only for a profile whose Parent
  is a base type and a plain path (`base-element-of`); otherwise nothing is said.
Open, as they were: a quantity's `unit` (this compiler writes the UCUM code as the unit too:
decided earlier, in the manual's Limits); an instance without an element its type requires is
an error of SUSHI's compile and of `raco fsh check` here, not of compiling. Named, not fixed (37
of the sample's texts): a path whose LATER step is no element, or an index in a profile's path;
a RuleSet inserted in a value set or code system, a Mapping's Source, an instance to embed or a
concept's ancestor that nothing defines; a value that does not fit its element (its type, a
value the Parent already fixed, a code of one of FHIR's own required sets). Of the held-out
texts' differences, 183 of 1,985 fall under no class and are unread. Floors unchanged: IPS
108/111, mCODE 339/348, Plan-Net 104/105, HRex 46/46, Genomics 134/137, GoFSH 117 and 348,
importer 514/515, golden 22/22; tests 753 -> 792.

## A folder beside the project that cannot be read (2026-11-24)
Found by the fhir repository's docs workflow, the first time it got as far as fhir-mcp's workspace
test on a runner: a stage of `InstanceOf: Observaton` in a workspace under `/var/tmp` answered
`could not open directory … systemd-private-…: Permission denied` where it should have said
`InstanceOf `Observaton` not found (did you mean `Observation`?)`. The hint for a name a folder
BESIDE the project defines (`context-hint.rkt` `defined-beside`) lists every sibling folder's `.fsh`
files, and a project in the temporary directory has every other program's folders beside it. A
folder or file the file system refuses holds nothing (`readable`): the hint is not worth an error.
The module's test closes a folder and looks past it; it decides nothing as root (which reads
anything), so it runs on CI and not in a root container — reproduced here as an unprivileged user
(`setpriv --reuid=65534`, with a readable copy of the add-on directory as `PLTADDONDIR`): before,
the error above for every name; after, `#f` for the closed folder's name and the next folder's
definition found.

## Held to SUSHI, second pass (2026-11-26)
fhir-examples' protocol entry "H part 3, second pass", stated first: the causes part 3 named
fixed, the held-out texts opened by cause, the two open classes decided. Over the same 2,802
texts: the same answer as SUSHI on 2,355 -> **2,767 (98.8%)**, the same verdict on 2,453 ->
**2,770 (98.9%)**, and still no text on which this compiler alone errs. Of the 35 left, 33 are
named classes (below) and 2 are SUSHI failing in its own code. Each fix has a case in
`tests/sushi-reference-test.rkt` (76); every corpus floor held or rose (IPS 109, mCODE 345,
Genomics 136 exact).
- **Strings as SUSHI reads them** (parser/lexer.rkt): `\uXXXX` and surrogate pairs; in a `"""`
  string `\n`, `\r`, `\t` and `\u` (not `\"`, `\\`) line by line (`multiline-unescape`).
- **The context of an indented rule** is the LAST path of a rule with several (`* a and b MS`;
  parse.rkt `context-path`); an added element's types joined with `or` keep their `or` out of
  the short (grammar.rkt, descent.rkt).
- **An id SUSHI would make from a name** (`sanitized-id`, compile.rkt): a valid name with an
  invalid id has `_` written `-` (not for instances, not with an `^id` rule).
- **Rule checks SUSHI makes** (compile.rkt): several standards statuses on one element; MS in a
  logical model or custom resource; several types that are not all Reference, Canonical or
  CodeableReference on a path not ending `[x]`; an Extension given a value and sub-extensions; a
  profile's path with an index, a choice member the element does not have, or an undeclared
  slice (`profile-path-checks!`); a RuleSet inserted under a concept, a Mapping's Source that
  nothing defines; a value set of excludes alone; a caret on a concept the value set or code
  system does not list; a code system concept whose ancestor is not defined (terminology.rkt).
  A FHIRPath System type in a base element (`structuredefinition-fhir-type`) is followed (sd.rkt).
- **A quantity's `unit` as SUSHI writes it**: only from a display (`7.1 '%' "percent"`); `7.1
  '%'` is `value`, `code`, `system` (instance.rkt; the decompiler reads such a quantity back
  with its unit as the display). Decided earlier the other way and kept in the manual's Limits;
  followed now (70 texts). cql's guide recipe reads `Coalesce(unit, code)`, fhir-mcp's
  change-rules test expects no unit.
- **An instance without an element its InstanceOf requires** is an error at the instance
  (instance.rkt `missing-required`, SUSHI's validateRequiredElements: every element with min ≥ 1
  under a parent the instance has, ids without a slice, `value[x]` any member, a primitive's
  `_key` too, a JSON `false` a value); **and a value that contradicts what the profile assigns**
  (`record-conflicts!`, `value-conflicts`, `holds?`: SUSHI's ValueAlreadyAssignedError — the value
  as the rules wrote it, before the profile's own values are filled in, must hold the fixed or
  pattern value as lodash's isMatch decides). Both are compile diagnostics (`raco fsh`, a `#lang
  fsh` module, a workspace) placed at the instance's header (project.rkt `placed`); the instance
  is still written. `raco fsh check` leaves them out (`required-element-diagnostic?`): the
  validator reports the same, traced to the rules.
Left, named (33 texts): a value of the wrong type in a profile or caret rule (a time with a zone,
a number into an Address or integer, `only` a type the element does not allow, a slicing rule
missing its parts: 21); a path's later step that is no element (6); `^contained` naming an
instance nothing defines (2); what is written for a complex extension or a concept with a rule
removed (3); a cardinality outside the base's (1).

## Held to SUSHI, third pass (2026-11-26)
What the second pass named, closed (fhir-examples RESULTS.md, "Third pass"; every text had been
read, so these numbers describe the set): the same answer as SUSHI on **2,799 of 2,802**, the
same verdict on 2,799, none on which this compiler alone errs; the 3 left are SUSHI's own
failures (2) and one SUSHI quirk (a flag on `value[x] 0..0` in an Extension with sub-extensions).
- **A value its element cannot hold** (instance.rkt `coerce`, now checking what `coerce/unchecked`
  makes; it serves instances, carets and profile assignments): a number, boolean or text into a
  complex type, a primitive its type's constructor (`constructor-of`) refuses (with the calendar's
  reason for a date), a resource named by an instance nothing defines (`^contained = x`). A
  profile or caret raises; an instance records it (`current-value-problems`) and is still written.
  An empty text is taken (mCODE's `^comment = ""`, as SUSHI); `12E4` into an integer is 120000.
- **`only` a type the base element does not take** (compile.rkt `only-type-checks!`,
  `type-lineage`: a type allows itself and what is built on it; sd.rkt `only-type-code` answers
  only for a type it can resolve, so an unknown one is said once, by `unknown-only-type`).
- **An instance list longer than its profile allows** (instance.rkt `excess-elements`, beside
  `missing-required`, both on `element-counts`); a logical model's element under a parent it
  never added (`added-element-checks!`); a caret on a concept of a code system with no concepts
  (terminology.rkt: the caret pass always runs); a slicing without a discriminator's type or path
  or its rules, or with codes FHIR lacks (`slicing-checks!`, for a profile of a base type at an
  element the base does not slice); an `extension[x]` slice neither declared nor naming an
  Extension (`profile-path-checks!`; `contains <url> named <slice>` declares the slice name).
- **Written as SUSHI writes**: a sub-extension that says nothing of its value gets no
  `extension 0..0` (sd.rkt `add-extension-scaffold`); a list's unset entries are `null`, not
  `false` (caret.rkt `array-set-pad`).
- `raco fsh check` and a `#lang fsh` build leave an instance's value findings to the validator
  (`required-element-diagnostic?` covers them: "Cannot assign", "allows N", the required and
  contradicting ones).
Corpus floors held (IPS 109, mCODE 345, Plan-Net 104, HRex 46, Genomics 136; GoFSH 117/348;
importer 514/515; golden 22/22); tests 786 -> 831.

## A module under a configuration with dependencies (2026-11-29)
Found timing what a `#lang fsh` module costs to load (whole mCODE as one module). `base.rkt`'s
`with-config` put the configuration's dependency packages ahead of `(current-sd-packages)`, which
is `#f` unless a caller set it: the list ended in `#f`. So a module beside a sushi-config.yaml
with `dependencies` failed when loaded (a contract violation from fhir/sd/sd-index), and its BUILD
said nothing of a misspelt element — the reader's rule check runs under the same context and
treats a compile that cannot run as deciding nothing. `config-packages` builds the context as
`compile-project` does: the dependencies, then the caller's packages, or (none set) the packages
SUSHI loads implicitly and the version's core. `tests/module-config-test.rkt` has both halves.
Named, not fixed: `base.rkt` loads the R5 types whatever the configuration's `fhirVersion`, so a
module of an R4 project compiles its Instances with R5's elements (whole mCODE as one module: 310
of 349 resources as `compile-project` writes them; the 39 are examples with R4-only elements —
`medicationCodeableConcept`, `reasonReference`). `raco fsh`, `raco fsh check` and the workspace
compile a project with its own version's types and are not affected.

## A built module keeps the resources its build compiled (2026-11-29)
The main repo's CLAUDE.md, "Modules that keep what their build computed". A `#lang fsh` module was
compiled twice — by the reader, to check it, the result thrown away, and again every time the
module was loaded — and its language loaded the whole compiler and R5's types whatever the module
needed. Now:
- **module.rkt** (new) is what a module is made of. Its SETTING (`setting-of`, `in-setting`) is the
  nearest sushi-config.yaml read as `compile-project` reads it: canonical, FHIR version, the
  package context (the dependencies, the implicit packages, the VERSION's core package — one list
  for equal contexts), and the status and version the definitions take (`draft` when the
  configuration states none; they were the compiler's `active` in a module). `module-compilation`
  compiles the entities for the build and answers the resources when they can be KEPT:
  the version's types are in force (`ensure-types!`, `types-in-force`: a type's specification url
  says the version), every entity compiled with nothing asked of what other modules registered
  (instance.rkt `consult-registry?` off: a kept result depends only on the file, the
  configuration and the packages), no entity defines a type (a Logical model, a Resource: its
  compilation registers the type), and the value comes back the same from bytes. Otherwise #f, and
  `compile-module` compiles when the module is loaded, as before (a module compiled by another
  version's types than its own says so once, on stderr).
- **lang/reader.rkt** emits one form, `(fsh-module-form kept asts (loc …) (file …) version)`: the
  kept resources or #f, the entity ASTs as bytes (racket/fasl), each entity's position, the files
  the compilation read (the configuration, its dependency and implicit packages; not the core
  package, which a version fixes) and the FHIR version.
- **base.rkt** is the resources and their registration: `compiled` is the literal (or
  `compile-module`), the files are registered with the compilation manager
  (`register-external-file`: `raco make` builds the module again when its sushi-config.yaml or a
  dependency package changes), and what only some programs ask for is made when asked —
  `resources` (typed nodes) and `document` (the ASTs) are values forced at their first use
  (`define-forced`), the compiler, the types and the JSON writer are `lazy-require`d.
  `with-config` moved to module.rkt; `fsh-entity` is gone.
Two defects went with it, both of the old module language: an R4 project's Instances were
compiled by R5's types (whole mCODE as one module: 310 of 349 resources as `compile-project`
writes them; 349 now), and a configured R4 project without dependencies was compiled against the
R5 core package (`medicationCodeableConcept` "is not an element of MedicationRequest").
`tests/kept-module-test.rkt`: a built module of an R4 project loads with neither `fsh/compile`
nor a FHIR version's types declared and holds exactly what `compile-project` writes for the
folder; `resources` and `document` answer; its configuration is a dependency and a changed one
rebuilds it; a file that needs another module's profile, and one that defines a Logical model,
are compiled when loaded. Measured (one machine, best of 5, whole process; Racket alone is 70 ms):
a program that only requires a small profile 451 -> ~170 ms; whole mCODE as one module (349
resources) loads in 82-110 ms (it took 2 s: 0.45 s of compiler and 1.5 s of compiling), its build
4.3 -> 2.4 s. Not done: `resources` loads the compiler with the types (module.rkt holds
`typed-resources`); a process that builds modules of two FHIR versions keeps what it can (the
second version's types replace the first's once, and a module of the first after that is compiled
when loaded).

## The module language, tidied (2026-11-29)
The quality pass over the kept-module work (the main repo's CLAUDE.md, "Third part"): base.rkt
takes `define-forced` and `define-reader-form` from `fhir/lang/kept` (it had its own
`define-forced`, over a promise the caller made); the name -> url table `canonical-of` reads is
made once, at its first call (it was rebuilt at every call, twice for a misspelt name);
module.rkt lost `with-config`, which nothing called since the reader took `module-compilation`;
the kept-module test uses the foundation's build helpers. No behaviour changed.

## The grammar when a text needs it; typed nodes without the compiler (2026-11-29)
Two things the kept-module work named or met. parser/parse.rkt loads brag's parser of the grammar
(`lazy-require`, `g:parse-to-datum`) when a header or rule first needs it — a mistake, or one of
the rules the grammar reads two ways (a ValueSet's or RuleSet's caret or insert) — not with the
parser: 43 ms of every process that reads FSH. And `types.rkt` (new: `r4?`, `types-of`,
`types-in-force`, `ensure-types!`, `typed-resources`, moved from module.rkt) is what a built
module's `resources` loads: the version's types and the JSON reader, no compiler
(`tests/kept-module-test.rkt` checks `fsh/compile` stays undeclared after `resources`).

## What an author is told about the validator that will judge the guide (2026-11-30)
fhir-examples' value experiment N: sixteen guides written by agents in FSH with this toolkit were
right, by HL7's validator's verdict, on 86.9% of held-out records; the same guides written as JSON
and checked with HL7's validator on 99.1%. On every record lost, this toolkit's check had said
nothing. What `raco fsh check` (and every compile that collects diagnostics) now says, each a
WARNING — the guide compiles, as SUSHI compiles it — with a case in
`tests/reference-notes-test.rkt`:
- **An Invariant's expression, at the `obeys` rule that applies it** (compile.rkt
  `expression-notes`): it is no FHIRPath (the compiler wrote it as it stood; nothing looked);
  or HL7's engine is measured to read it otherwise than the specification
  (fhirpath/reference-notes: `toDate()`, a negative number before `and`/`or`).
- **A slice whose value is given beside its discriminator** (`slice-value-checks!`, read off the
  compiled differential, at the profile): `component` sliced by `code` with
  `* component[weight].code.coding.code = #29463-7` (below it), or sliced by `code.coding.code`
  with `* component[weight].code = $loinc#29463-7` (above it). HL7's validator refuses every
  record of such a profile ("Slicing cannot be evaluated"); the message says what to write.
guide.md has "Writing a guide that HL7's validator will judge" (an invariant answers true or it
fails; `$this` on a primitive; the notes above; a filter-made value set bound to a `code`, which
is not checked here). The validator's side is in the main repo's CLAUDE.md. Tests 884 -> 897.

## What N2 found: a typed choice's children, and two silences of the check (2026-12-01)
fhir-examples' value experiment N2 (the new-guide experiment on four use cases nobody had seen:
FSH with this toolkit 97.2% of held-out records right, JSON with HL7's validator 99.6%). Of the
twelve FSH stages whose own resources HL7's validator faulted, `raco fsh check` had passed every
one. What changed, each with a test:
- **A rule below a typed choice writes the choice's slicing and the typed slice** (sd.rkt
  `fold-sd-rules`): `* valueQuantity.code = #g/dL` (and `* component[hb].valueQuantity.code`,
  `* quantityQuantity.value ^maxValueDecimal = 30`) compiled to a bare `{sliceName}` at
  `value[x]:valueQuantity` with no slicing on `value[x]`; only a rule ON the typed path wrote
  them. SUSHI 3.21.1 (run on the same two profiles) writes `value[x]` with the type slicing and
  the slice with `min 0`, the base's max and its type, and HL7's validator could not place the
  children of ours ("No match found for … in the generated snapshot"), so it held no record to
  them. `tests/sushi-alignment-test.rkt`. Every corpus floor where it was (IPS 109, mCODE 345,
  Plan-Net 104, HRex 46, Genomics 136 exact; GoFSH 117 and 348).
- **Two warnings at the profile** (compile.rkt `judged-otherwise!`, read off the compiled
  resources after the document compiles; `tests/reference-notes-test.rkt`): a maximum above the
  base type's (`* component[doses].valueInteger 0..28`, a range written as a cardinality — HL7's
  validator: "derived max (28) cannot be greater than the base max (1)"), with the
  `^minValueInteger`/`^maxValueInteger` to write; and an element of type `code` bound (required)
  to a value set of the guide that takes codes from a code system nothing defines (not the guide,
  not its packages: `resolve-canonical-raw`) — HL7's validator cannot work out a bare code's
  system and refuses every code (75 of the FSH route's 229 wrong verdicts in N2, one lineage).
- guide.md, "Writing a guide that HL7's validator will judge": those two; `only Reference(X)` is
  not held against a record by either validator, and the invariant on the reference's text that
  is (101 of the 229); FSH says what changes, so a required element needs its `1..1` where the
  base has `0..1` (Observation.subject: seven of eight lineages left it out, no JSON lineage
  did); an Invariant must not take one of FHIR's own keys (`ref-1`, `obs-3`: not checked here).
Named, not done: a check for an Invariant named like one of FHIR's own constraints (the keys
are spread over every core definition); a note at `only Reference(X)` itself (it would fire on
every published guide).
- **`raco fsh <dir>` writes its files when there are only warnings** (cli.rkt `compile-path`):
  any diagnostic stopped it with exit 1 and nothing written, so a guide with a display in a
  pattern, or with one of the notes about HL7's validator, produced no file — and
  fhir-examples' `./try` for the FSH route gave no verdict until every warning was gone. Errors
  still stop it. Found scoring N2's guides again with the warnings above: the one lineage they
  flag was "not compiled". `tests/cli-test.rkt`. Suite 909.

## A project that states R6 is compiled as R6 (2026-12-02)
The owner: "I also want to note that I can handle r4 r5 and r6?" Checked by running, FSH could not:
a project whose `fhirVersion` is `6.0.0-ballot4` was compiled by R5's types against R5's core
package, without a word (`types-of`: "4.x by R4's, anything else by R5's") — `Parent:
InsuranceProduct`, a resource R6 has and R5 does not, was "not found". `types.rkt` is the one
place a version is mapped: `types-of` ("R4" | "R5" | "R6"), `types-module` (`fhir/r4/schemas`,
`fhir/r5/schemas`, `fhir/r6/types`), `core-package`; project.rkt, module.rkt and compile.rkt ask
it. `types-in-force` knows R6's types by their specification url (build.fhir.org: a ballot has no
release url). `raco fsh --fhir-version 6.0.0`. `tests/r6-test.rkt` (a process of its own): the
R6-only resource as a Parent, an Instance of it, the StructureDefinition's `fhirVersion`, the
example validated in R6 and one without its required element refused. The fhir repository's
`fhir-server/tests/versions-test.rkt` writes the same small guide for R4, R5 and R6 and serves each.
What is R4-or-not elsewhere (an Extension's type-characteristics, the ImplementationGuide's example
elements) treats R6 as R5, which is what R6 writes. No published guide is written for R6 yet, so
this is held by those two tests alone; every corpus floor where it was. Suite 915 -> 924.


## One table of versions (2026-12-02)
The main repo's CLAUDE.md, "Every version from every route". `types.rkt` reads the foundation's
`fhir/release` (its own patterns are gone). `raco fsh --fhir-version` takes a version, `6.0.0` or a
release's name, and refuses one the toolkit does not read (`3.0.2` was compiled as R5 without a
word; `asked-version` in cli.rkt). `raco fsh --decompile` reads by the version asked for, else the
resource's own `fhirVersion`, else R5 (it read every resource by R5's types). `pack.rkt`'s
`core-of`: a package for R6 depends on `hl7.fhir.r6.core` (it named R4's, for want of a row).

## A guide compiles faster for a change in the foundation (2026-12-06)
Measured, not built here: `resolve.rkt` asks the foundation's `full-field-specs` at every step of
every path it walks, and that list was rebuilt at each call. It is remembered per type there now
(the main repo's CLAUDE.md, "A second pass"; found profiling the mapping language). In process,
CPU time outside collection, the minimum of three compiles, three alternations of the memo off and
on in one build: mCODE 4.0.0 961-1,128 -> 866-914 ms, IPS 2.0.1 511-572 -> 376-383 ms. No file
of this package changed; every floor where it was.

## What an instance holds beyond what it writes, as SUSHI writes it (2026-12-07)
The owner, of the gaps the guide-language work had named: "These should be dealt with." The one
of this compiler: an Instance that writes `* component[systolic].valueQuantity.value = 128`
under a profile that fixes the unit, system and code of that slice's quantity had the number
alone, and `raco fsh check` then refused the example for the three required elements. SUSHI
3.21.1 was installed again (npm, a scratch directory) and run on the same texts; every case of
`tests/sushi-alignment-test.rkt`'s new test is what it wrote. Four things, in `instance.rkt`:
- **An element the instance writes into has what its profile gives the required children
  there** (`with-implied`, `implied-below`, `child-key`; `fill-used-patterns` is now the root's
  `implied-below`): a slice's typed choice (the case above), an optional element written into
  (`valueQuantity.value` under `* valueQuantity.unit = "kg" (exactly)`, `1..1`; `method.coding`
  under a required fixed `method.text`), each ENTRY of a list (`category.coding` under a
  required fixed `category.text`), at every depth. An optional element the instance leaves out
  has nothing, as before. It merged only the pattern on the written element itself.
- **A choice narrowed to one type is held under that type's key** (`single-type-key`:
  `value[x]` only Quantity is `valueQuantity`): in `required-children`, and in `assign-required*`
  for a required choice the instance does not write (`* value[x] 1..1` with a required fixed
  unit: `valueQuantity: {unit}`; it was an error, "`Observation.value[x]` is required").
- **An element that may repeat is a list, whatever the profile narrows it to** (`repeats?`,
  `path-kind`): `* category 1..1` with an assigned value was written as ONE OBJECT, which is no
  FHIR JSON (found by the validator's new check of that shape, fhir's CLAUDE.md). Which an
  element is, is its type's own definition (the registered types), else `base.max`, else `max`.
- **A datatype's own required element** (`required-in?`: an Annotation's `text`), which a
  profile that assigns it does not restate, is required.
And in `compile.rkt`: the warning for a slice whose value is given beside its discriminator
(`slice-value-checks!`) is not said of a slice told at ANOTHER discriminator of the slicing —
HL7's validator, asked with variants of FR Core's profile, refuses only a slice that says
nothing at any (`tests/reference-notes-test.rkt`).
Every corpus floor where it was (IPS 109/111, mCODE 345/348, Plan-Net 104/105, HRex 46/46,
Genomics 136/137, GoFSH 117 and 348, importer 514/515, golden 22/22): no published guide's
instance leans on the difference. fhir-examples' `examples/guide-language/fsh-examples/` writes
the demo guide's diary in FSH, checked in the guide's context.

## The parser that runs is written by hand; brag publishes the grammar (2026-12-07)
The owner: "I want the actual parse to be based on the hand written one for performance. Antlr and
brag are means as ways to publish the grammar and should be shown as equivalent to the faster
parser", and of the other languages, "I want the same treatment". Until now descent.rkt only
ACCEPTED: a header or rule with a mistake in it, and the rules the grammar reads two ways, went to
brag's parser (loaded on first need), which made every error. Now:
- **parser/descent.rkt is THE parser** (`descend-entity : tokens -> Datum | (refused at)`). It reads
  every entity the grammar reads, and for anything else answers the token it refuses: the first no
  FSH text could hold there, the end of the tokens counted as one, a rule that ends too soon
  refusing the next rule's `*`. Each rule kind's reader refuses the token it stops at (`refuse!`);
  the kinds of a rule are tried in the grammar's order, the first that reads all the tokens is the
  rule, and when none does the token refused is the farthest any reached (`rule`,
  `first-reading`). Two places need more than a token or two and try each reading: `* obeys …`
  (`obeys` is a path too) and `from valueset A and system …` (`system` is a name too:
  `vs-component-rule`).
- **The forms once left to brag, by a stated rule** (measured first: what brag's parser answers
  over generated instances; the file's header has them). A value: the earlier alternative. A rule
  two kinds read: the kind the grammar lists first (`* ^x = v` a caretValueRule, `* insert R` an
  insertRule, in a RuleSet `* #a "d"` a concept) — but in a RuleSet `* insert R(x)`, no path, is a
  codeInsertRule (`param-insert?`): brag's parser answers that for every parameter list tried, it
  is what such rules have been read as (an indented one takes the concept's codes above it), and
  it is kept. ANTLR would take the sdRule's insertRule there. (Since the next entry it does:
  ANTLR was asked, and SUSHI does the same.)
- **One form is NOT read as brag's parser reads it**: `codes from valueset A and system and where
  and x`. The grammar reads it two ways (the names A, `system`, `where`, x; or the system `and`
  filtered `where and x`). brag's parser answers the second when the names before `and system`
  are ODD in number and the first when they are even (measured: one to ten names, five headers,
  with and without include/exclude: 75 of 150). That is the order its parallel attempts finish, no
  rule; the official grammar's loop `(KW_AND name)*` takes the names (ANTLR goes on with a loop
  when both ways read), so the names are the reading, always. No guide, importer text or golden
  text holds the form. The test names it (`as-published`) and counts it.
- **parse.rkt makes the diagnostic of the refusal** (`refusal`, fhir/diagnostic's
  `refusal-diagnostic`): "unexpected <kind> `x`" at the token; "the entity ends after `x`" at the
  last token; "the rule ends after `x`" at a rule's last token when another rule follows. Gone from
  it: the brag fallback, the shape templates, the ran-out probe, the lazy-require of grammar.rkt.
  The `grammar` submodule is the published grammar's side for the test, and the only place
  grammar.rkt is required: `brag-refused-at` (the exact way to ask brag's parser where it
  refuses: it names its last token both for "cannot stand" and "more is needed", so an entity's
  keyword — which nothing but an entity's start takes — is put after the tokens: the parser stops
  at it exactly when every token before it could stand), `brag-refused-at/each-kind` (vcl's slow
  way, held equal on a sample), `brag-reading` (remembered by the list's token types), `brag-entity`
  (rule by rule), `document-diagnostics` (the document pipeline with any reader).
- **Held** (`tests/descent-test.rkt`, 13 test cases, about 2 minutes): the same tree or the same
  refused token at three levels — token lists (a header, a header with one rule, a short entity
  whole), entities, documents (entities, each rule's place, diagnostics) — over the guides (1,382
  entities), the importer texts (653), the guides' blocks, 1,035 values in place, 1,891 generated
  entities (696 refused), a group for each form above (9,155 texts), 14,828 entities with one token
  removed, doubled, swapped or replaced (13,759 refused), 4,000 token soups, every sequence of up
  to two tokens of each of the 83 kinds after each entity's keyword and each rule's `*` (43,243)
  and longer sequences over the kinds a rule holds (40,306): 0 disagreements, the one form aside
  (75 token lists, all of that form). Run once while writing it, not kept in the test: every
  sequence of up to THREE tokens of the 83 kinds (340,632) and of up to four to six over a rule's
  kinds (245,835): 0. A program that parses a good and a bad text has declared neither grammar.rkt nor
  br-parser-tools/cfg-parser (the last test case). A slip planted in descent.rkt (`where` left out
  of the keywords that are names) fails 7 of its cases (3 importer, 148 generated, 2,691
  valueset, 311 mutant and 73 soup disagreements, and the sequences).
- **Answers that changed**, over 14,853 texts read before and after (the corpora, the importer
  texts, generated and broken ones; no entity, AST or rule position differs; no diagnostic's
  position or span differs but the 16 below): a token is shown as written — a code was
  `#s(code-tok "#a")`, a quote `\"` (889 texts); a rule that ends too soon before another rule
  says "the rule ends after `=`" (54: it said "unexpected equal `=`", brag's word for its last
  token); an entity that ends in a token whose double would have read says "the entity ends
  after `from`" (31: the probe put a copy of the last token after it, and `from from`, `and and`,
  `or or`, `system system` are FSH, so it said "unexpected"); a mistake before a stray comma is
  said at the mistake (16: brag's parser refuses a comma, which the grammar has no rule for,
  before it reads anything). The importer oracle is where it was (514/515, the same lines).
- **Measured** (one machine, the two arms alternated, the minimum of five, first parse in a new
  process): the 291 guide files 714 -> 502 ms (lexing is 480 of it: the parser itself reads their
  113,037 tokens in 44 ms); SUSHI's 515 importer texts 98 -> 35 ms; 60 guide files each ending in
  a cut rule 655 -> 59 ms; IPS's CompositionUvIps.fsh (112 KB, one entity of hundreds of rules)
  with a cut rule at its END 102 s -> 20 ms — the probe gave the whole entity to brag's parser,
  which is superlinear; an editor at the end of that file waited a minute and a half for each
  diagnostic. With the mistake in the middle of the file it was 26 ms and is 23.
- **Left**: the lexer (br-parser-tools, a mode stack) is now nine tenths of a parse. `hinted`
  adds its UCUM hint to any "unexpected …" on a line that ends `= <number> <word>` (`* x = 3 ,`
  gets it for the comma), as before. grammar.rkt is still `#lang brag`, so `brag-lib` stays a
  dependency; nothing a program runs loads it.

## The official grammar asked of ANTLR; a tokenizer written by hand (2026-12-07)
The same day, the second half of the owner's rule ("Antlr and brag are means as ways to publish the
grammar and should be shown as equivalent to the faster parser"): the brag port was equal to
SUSHI's grammar by reading only, and lexing (br-parser-tools' generated lexer, a mode stack in a
box, a token rebuilt three times) was most of a parse.
- **SUSHI's grammar, vendored and recorded** (`parser/SOURCE.txt`): FSH.g4 is the file of SUSHI
  v3.21.0/v3.21.1 (commit bbddab8, sha256 recorded); FSHLexer.g4 is the file of v3.6.1–v3.20.1
  (commit 1450d27), ONE line behind 3.21.x: `MULTILINE_STRING: '"""' .*? '"""'` where 3.21.1 also
  takes a quote before the closing `"""`. The tokenizer follows the vendored file; SOURCE.txt says
  what to change in three places to follow 3.21.1. Neither file is edited.
- **tests/antlr-test.rkt** (with `tests/antlr-compare.rkt`, which decides, and
  `tests/antlr/Check.java`, which only runs ANTLR's generated lexer and parser over `doc` and
  prints: the first lex error, the first refused token's offset, the tree, the tokens). Run where
  `FSH_ANTLR` names antlr-4.13.2-complete.jar (the docs workflow fetches it from Maven Central,
  pinned by SHA-256, and runs this test after the lexer and descent tests); skipped with a note
  otherwise. ANTLR reads the two files with `-Werror` and nothing added (`doc : entity* EOF` is
  already a start rule). It is given WHOLE documents (this package reads entity by entity; the
  comparison joins its entities: `parse.rkt`'s `syntax` submodule, `document-syntax`, which is the
  parse alone — no indentation pass, no lint, a parameterized RuleSet's definition held to its
  form). Over 109,713 texts (the corpus of `tests/grammar-corpus.rkt`, now shared by the three
  grammar tests, every text of up to three of 31 characters and of four of 12, up to two
  characters after 34 mode-changing beginnings and after a rule's `*`, every pair of 83 words):
  108,890 cut into the same tokens; of those both parsers read 8,117 with the rules nested the
  same way in every one (the skeleton: rule names, kept tokens, `mostAlphaKeywords` spliced as
  grammar.rkt splices it), and both refuse 100,773 at the same token in every one. Named classes,
  counted, a difference of no class fails the test: tokens cut WIDER here on purpose (`reference`
  70, `characteristic` 614, `quoted-code` 139 — all 823 refused by ANTLR, each an error here); two
  forms the parser reads beyond FSH.g4 (`published-only?` in descent.rkt switches them off for the
  comparison): an added element with no short (203) and a Mapping's `Target:` unquoted (28), each
  reported by fsh/lint. Of the 101,596 texts ANTLR refuses, none passes here without an error.
- **What ANTLR showed, and what changed** (each now also in grammar.rkt and descent.rkt, and
  tests/descent-test.rkt at 0 disagreements):
  - **In a RuleSet, `* insert R(x)` is an insertRule** (the sdRule's, listed first), as ANTLR
    reads FSH.g4 — the last section's belief about ANTLR was right — and as SUSHI 3.21.1 compiles
    it (asked: a RuleSet with a concept and indented `* insert R(x)` and `* insert S` under it,
    inserted into a CodeSystem: both apply at the CodeSystem, neither to the concept). It was a
    codeInsertRule with no code (`param-insert?`, gone), brag's reading. Top-level, the two compile
    alike (compile.rkt turns a code insert with no code into an insert); under an indented PATH in
    a RuleSet the old reading dropped the path, under a concept it took the concept's codes —
    neither SUSHI's. Measured on the five guides: two mCODE RuleSets hold the form at the top
    level; every artifact and diagnostic of the six vendored corpora is byte-identical before and
    after (all changes of this entry together). brag's parser still answers the codeInsertRule;
    descent-test names the form and counts it (34 token lists).
  - **An added element with its short takes any type, a keyword too** (FSH.g4's `targetType`):
    `* address 1..* N TU "short"` is the flag N and the type TU, with SUSHI's own warning ("The
    targetType 'TU' appears to be a flag value…", fsh/lint); `* x 0..1 or "s"`, `* 7 0..1 from
    "s"` are read. Without a short the types are no keywords (elementType), so a RuleSet's `* name
    1..1 MS` stays a cardRule. `add-element-rule` tries the number of flags, most first.
  - **`addCRElementRule` keeps its reference** (ast.rkt `lower-add-cr`): the keyword
    `contentReference` was taken for the short and the reference dropped, so an element with no
    short had one and fsh/lint said nothing. (sd.rkt still compiles no contentReference element:
    a gap older than this, named.)
  - **A parameterized RuleSet's definition has FSH.g4's form** (`param-ruleset-refused-at`): its
    parameters, then a rule's `*` (`RuleSet: R(a)x = 1` was taken; it is refused at `x`).
  - **The token rules, as FSHLexer.g4 writes them** (lexer.rkt and lexer-rules.rkt together):
    `Reference(…)`, `CodeableReference(…)`, `Canonical(…)` are FSHLexer.g4's list of names joined
    by `or` to the LAST `)` it can reach — so `Reference(Patient) or Reference(Group)` is ONE
    token, as ANTLR and SUSHI cut it (SUSHI: "No definition for the type "Patient)""); it was two
    targets here, silently. Now fsh/lint says so at the token (`joined-references`), and a
    reference whose inside is no such list (`Reference(A B)`) too (`unreadable-references`). A
    string takes only FSH's escapes (`\n \r \t \u \" \\`): `"a\|b"` where a name may stand is a
    word, said by fsh/lint (`unclosed-strings`, also a string that does not end). A code's system
    may hold a `#`; UNIT comes before CODE (`'a#b'` is a unit); a block comment ends at its first
    `*/` and loses to a longer token (`/*#a*/` is a code); a comment before a rule's `*` ends in
    its line break; a text not ending in one is read as if it did (SUSHI's importer adds one);
    a context item or characteristic may be a code with a quoted part holding spaces; a `#"…"`
    whose part is no CONCEPT_STRING is said by fsh/lint.
- **parser/lexer.rkt is the tokenizer, written by hand** (`tokenize : string -> (listof Token)`,
  `tokenize/partial`): a rule is a function from a place to where its match ends; at each place
  the longest wins, of equals the first written (`consider!`); the modes (default, ruleset, param,
  contexts, codes) a list. One `substring` a token. Tokens are `parser/token.rkt`'s `token-struct`
  (brag's field names; brag/support brought the lexer generator with it), so parse.rkt, descent.rkt,
  lint.rkt and compile.rkt's `instantiate-ruleset` (which re-reads substituted text through
  parse-fsh-doc) did not notice. **parser/lexer-rules.rkt** is the old lexer, now the PUBLISHED
  token rules: FSHLexer.g4 as br-parser-tools rules, loaded by tests alone.
- **tests/lexer-test.rkt** holds the two equal — the same tokens (kind, value, offset, line,
  column, span, skip?) up to the first text no rule takes, and the same diagnostic for it — over
  1,716,310 texts: the corpus (the guides' files and the small texts also with Windows line ends),
  50,476 with one token changed, 20,000 character soups, EVERY text of up to four of 31 characters
  (one of each kind the rules tell apart; form feed is left out as the same kind as tab: 954,304),
  of up to five of 12 (271,452), of up to three of 22 after each of 34 mode-changing beginnings
  (379,270), every pair of 83 words: 0 differ, in 29 s. And in a fresh namespace, parsing right and
  wrong FSH leaves lexer-rules.rkt, br-parser-tools/lex, brag/support and the cfg parser undeclared.
- **Planted slips**: no-break space left out of the hand tokenizer's white space fails 2 of
  lexer-test's 3 cases (the IPS files: 1 text; every text of up to four characters: 115,990) and 3
  of antlr-test's 9; a reference's display not read in descent.rkt's `value!` fails 7 of
  descent-test's 13 cases (26 IPS disagreements, 69 values, 85 generated, 19 ValueSet carets, 140
  mutants) and 2 of antlr-test's 9. Both restored (cmp against the kept copies).
- **Texts read or told differently**, over the 75,509 distinct texts of the corpus, HEAD's parse
  (lexer, descent, lint) against this one: 397. Joined references now a lint error 65; a string
  that is not one, now a lint error 37; a missing short now said 50; a flag keyword as an added
  element's type, now read with SUSHI's warning 6; a RuleSet's `* insert R(x)` an insertRule 40
  (no diagnostic changes); contentReference elements carrying their reference and short 59;
  refused before and read now 3 (types `or`, `from`; a contentReference with no reference); read
  before and refused now 12 (malformed parameterized RuleSet definitions, mutants); the same
  refusal in other words or at another token 124 (the token as now cut: `unexpected codeable
  reference `CodeableReference(Y) or CodeableReference(Y)``; the first mistake said first). The
  importer oracle: 514 of 515 as before, now 408 + 95 + 11 (one case SUSHI logs without asserting
  now agrees outright). No published text of the six corpora is read differently in effect.
- **Measured** (one machine, the two alternated, the least of five, fresh processes, compiled):
  tokenizing the 291 guide files 299 -> 64 ms; parsing them (tokens, entities, lint) 485 -> 229
  ms; loading the parser and reading one entity 314 -> 264 ms; `raco fsh` over mCODE (racket -l
  fsh/cli) 2.68 -> 2.57 s — the compile is the rest of it now.
- Suite 961 -> 981 tests; every floor where it was: importer 514/515, IPS 109/111, mCODE 345/348,
  Plan-Net 104/105, HRex 46/46, Genomics 136/137, GoFSH 117 and 348, golden 22/22 and the round
  trip 22/22, sushi-reference.
- **Left**: the lexer's MULTILINE_STRING follows the vendored FSHLexer.g4, one line behind SUSHI
  3.21.1 (SOURCE.txt); `brag-lib` and `br-parser-tools-lib` stay dependencies (grammar.rkt and
  lexer-rules.rkt, for the tests); ANTLR itself is the arbiter only where FSH_ANTLR is set (the
  docs workflow). A method note: HEAD's parse was compared by loading a `git archive` copy of the
  package through `PLTCOLLECTS="<copy>:"` (collection paths come before the package links), never
  by stashing the working tree.
- **Found by the family suites after this entry, and fixed**: the lint said only errors until this
  entry added a WARNING (a flag keyword as an added element's type), and `compile-project` took
  ANY diagnostic of parsing as a reason to compile nothing: one warning dropped the whole project,
  no error, exit 0 (`raco fsh` wrote 0 artifacts). fhir-examples' comparison with SUSHI caught it
  (21 held-out texts where SUSHI's error — MS on a custom resource's element — went unsaid). Only
  an error stops the compile now; a warning is said beside what compiles (project.rkt's test).


## The grammar files as the specification posts them (2026-12-07)
The owner: "the cql and fhirpath and other grammars are posted. These should be the same." The FSH
specification's reference page links SUSHI v3.8.0's FSH.g4 and FSHLexer.g4; the vendored FSH.g4
was 3.21.x's. It is v3.8.0's now, byte for byte (`parser/SOURCE.txt`: commit 466cd7b, sha256);
FSHLexer.g4 was already that file. The two differ in two rules: 3.21 takes a `"""` string as an
Invariant's `Expression:` and as a mapping rule's comment, v3.8.0 a plain string only. This package
still reads both as 3.21 does (the SUSHI its output is held to); `published-only?` in descent.rkt
refuses them for the comparison, and tests/antlr-test.rkt counts them as a third class,
`multiline-string` (11 texts), the only texts ANTLR refuses that pass here without an error (4).
Pinned now: of the 108,890 texts cut alike, 8,110 read alike and 100,780 refused at the same token.

**FHIR's codes through the generated core sets** (2026-12-14; the fhir repository's CLAUDE.md, "The
spec-driven sweep, over the core"). The modules where this language meets FHIR name a code of a
published code system as `(code:<set> "x")` from `fhir/core/r4/codes` or `fhir/core/r5/codes`
(generated from the core packages), a core extension by `ext:<name>` from `fhir/core/r4/extensions`,
and a set's codes by `code-set-codes` where a list was typed. `tests/spec-driven-test.rkt` holds
them to it, each exception named with its reason; the language's own words (lexer, parser,
printer, editor support) are not held. No answer changed.
Here: the lint's filter operators are `codes:filter-operator` and SUSHI's spelling
`descendant-of`; a sushi-config.yaml's status is checked against `codes:publication-status`; the
standards status a TU/N/D flag states and an Extension's `can-bind` characteristic are R4 sets of
the core and extensions packages. The IG Publisher's `ig-parameter` extension stays text: its
package (hl7.fhir.uv.tools) is not vendored.
`check.rkt` names a server statement's SHALL by `code:conformance-expectation` (2026-12-14: the set
joined the generated core R4 catalogue, and fsh's spec-driven test then flagged the literal).

## A guide that is not only FSH: Da Vinci CRD (2026-12-19)
Found compiling Da Vinci CRD 2.2.1 (HL7/davinci-crd) to build its site with fhir-site. Each has a
test that fails without it.
- **SUSHI's predefined resources** (`predefined.rkt`: `predefined-folders`, `predefined-resources`,
  `predefined-package`). A guide keeps JSON resources beside its FSH (input/resources, capabilities,
  extensions, models, operations, profiles, vocabulary, examples, and `path-resource` parameters);
  SUSHI reads them so FSH can name them (`from NutrientCodes`). They are packed once per content as
  a package in the temporary directory and put FIRST in the project's SD context (project.rkt). An
  XML resource is not read (XML is out of scope).
- **`* url only uri` on an Extension** (compile.rkt `element-type-codes` through sd.rkt's
  `fhir-type-code`): `Extension.url` is a FHIRPath System.String whose
  `structuredefinition-fhir-type` says uri; the code read was "http://hl7.org/fhirpath/System.String".
- **An extension on a primitive in a caret path** (caret.rkt `set-typed`, `primitive-sibling?`):
  `^type[0].targetProfile[1].extension[$typeMS].valueBoolean = true` writes `_targetProfile[1]`;
  it replaced the canonical with an object.
- **`raco fsh <dir>` writes the ImplementationGuide** (cli.rkt `guide-resource`; ig.rkt
  `#:root`): with SUSHI's `page` tree — the config's `pages` (titles, generation, extensions,
  nested), else the files of input/pagecontent, pages and resource-docs (index first as "Home", a
  numeric prefix ordering, titles in SUSHI's title case), under a generated `toc.html` — and the
  config's `groups` as `grouping` and each resource's `groupingId`. Held to SUSHI's IPS guide's
  page tree (the same). `generation` is `code:guide-page-generation`.

## A map in an R4 guide is R4 (2027-01-01)
fml writes a StructureMap in R5's form; where artifacts are written for an R4 project (files and packages),
`pack.rkt`'s `with-maps-written` puts it in R4's (`r4-map`: typeMode, contextType, a call's `variable`,
`defaultValueString`, a concept map's `equivalence`). In a workspace the map stays as fml says it, or the two
languages would define one map differently. `r4-map-test.rkt` in fhir-examples validates a packed one.
