# Testing fsh

The real Implementation Guides are the measure: each one's own FSH, compiled here, is compared with
the package HL7 published from it, resource by resource, after normalising what only the IG Publisher
adds (narratives, snapshots, dates, OIDs). Floors only rise.

## Results

**Compiling the IGs' own FSH**

| IG | Compile errors | Resources paired | Identical | With all published content | Differential elements |
|---|---|---|---|---|---|
| International Patient Summary 2.0.1 | 0 | 114 | 109 | 111 | 438/438 |
| mCODE 4.0.0 (with US Core 6.1.0 and Genomics Reporting 2.0.0) | 0 | 349 | 345 | 348 | 472/473 |
| Da Vinci Plan-Net 1.2.0 | 0 | 109 | 104 | 105 | 321/321 |
| Da Vinci HRex 1.1.0 | 0 | 46 | 46 | 46 | 138/138 |
| Genomics Reporting 2.0.0 | 0 | 141 | 136 | 137 | 254/259 |

**Decompiling the published packages** (FHIR → FSH → FHIR, compared the same way)

| Package | Paired | Identical | With all published content |
|---|---|---|---|
| IPS 2.0.1 | 117 | 117 | 117 |
| mCODE 4.0.0 | 349 | 348 | 348 |

**The parser's diagnostics against SUSHI's own importer tests** (515 FSH texts from SUSHI 3.21.0,
111 with the error or warning SUSHI logs): 514 of 515 verdicts agree, 95 of them on SUSHI's own line;
no missed errors, no over-reports, no crashes. The one line elsewhere is an empty RuleSet, whose error
SUSHI positions at the next entity.

**The compiler against SUSHI, text by text** (fhir-examples `value-experiment/reference/
fsh-reference.rkt`; `tests/sushi-reference-test.rkt` holds what it found). SUSHI 3.21.1, run as a
library, and this compiler over 2,802 whole FSH texts: SUSHI's 515 importer test inputs, the 22
golden texts and the guide's blocks, and each changed in one rule line. A third of the published
texts were read, the rest only counted; a second pass opened every held-out difference by cause.
The same answer (an error, or the same resources) on 2,799 texts, 99.9% (98.8% after the second
pass, 84.0% after the first, 57.6% before any fix); the same verdict, error or not, on 2,799 (75.5% first). This
compiler reports an error on no text SUSHI accepts. Of the 3 differences left, 2 are SUSHI
failing inside its own code and 1 a SUSHI quirk (a flag on `value[x] 0..0` in an Extension with
sub-extensions). Every text has now been read: the figure describes the set, it tests nothing held
out.

**The parser against the published grammar** (`tests/descent-test.rkt`). FSH is read by a
hand-written parser (`parser/descent.rkt`), the only parser a program runs. The grammar ported
from SUSHI's FSH.g4 (`parser/grammar.rkt`, brag) publishes what it reads and is loaded by this
test alone. The law: for every list of tokens, the parser brag builds from the grammar gives the
tree the hand-written one gives, or refuses at the token it refuses at. It is held for token lists
(a header, a header with one rule, a short entity whole), for entities and for documents (the same
entities, each rule at the same place, the same diagnostics), over every vendored guide's FSH, the
golden corpus, SUSHI's importer texts, the guides' FSH blocks, every value form in every place a
value stands, 2,000 generated entities (one in four broken), a group for each form that takes more
than a token to read, 14,824 entities with one token removed, doubled, swapped or replaced, 4,000
token soups, and every sequence of up to two tokens of each of the 83 kinds of token after each
entity's keyword and after a rule's `*` (43,243), with longer sequences over the kinds a rule
holds (40,306). 0 disagreements. Two forms are read otherwise than brag's parser reads them, as
ANTLR's parser reads FSH.g4 (below), and the test counts them: `codes from valueset A and system
and where and x` is the value sets A, `system`, `where` and x (brag's parser answers that or "the
system `and`, filtered `where and x`" by whether the names before `and system` are even or odd in
number: 75 of the test's 150 such texts); and in a RuleSet `* insert R(x)` is an insertRule with no
path, where brag's parser answers a codeInsertRule with no code (34 token lists). The test also
checks that parsing FSH loads neither the grammar nor brag's parser.

**The tokenizer against the published token rules** (`tests/lexer-test.rkt`). FSH is tokenized
by hand (`parser/lexer.rkt`), a character at a time; SUSHI's FSHLexer.g4, modes and all, is
published as the rules of a generated lexer (`parser/lexer-rules.rkt`), loaded by this test alone.
The two give the same tokens (kind, value, offset, line, column, span, and the spaces and comments
among them) or refuse the same text with the same diagnostic, over 1,716,310 texts: the guides'
files (also with Windows line ends), the importer texts, blocks, values, generated entities and
the forms of more than a token (also with Windows line ends), 50,476 of them with one token
changed, 20,000 character soups, every text of up to four of 31 characters (one of each kind the
rules tell apart: 954,304), of up to five of 12 (271,452), of up to three of 22 after each of 34
beginnings that change the lexer's mode (379,270), and every pair of 83 words, joined and apart.
0 differ. A program that parses FSH, right and wrong, has declared neither the published rules nor
the lexer generator.

**Both against ANTLR, of SUSHI's own grammar** (`tests/antlr-test.rkt`, run where `FSH_ANTLR`
names antlr-4.13.2-complete.jar; the docs workflow fetches it, pinned by its SHA-256).
`parser/FSHLexer.g4` and `parser/FSH.g4`, vendored byte for byte as the FSH specification posts
them (SUSHI v3.8.0's; `parser/SOURCE.txt`),
given to the ANTLR tool unchanged (it reads them with no warning); its lexer and parser asked of
109,713 whole documents: the corpus above, every text of up to three of 31 characters, of up to
four of 12, up to two characters after each mode-changing beginning and after a rule's `*`, every
pair of words. 108,890 are cut into the same tokens; of those both parsers read 8,110, and the
rules nest the same way in every one, and both refuse 100,780, at the same token in every one. The
823 others are cut wider here on purpose (`Reference(A | B)` is one token, any word after
`Characteristics:` an item, any text to the closing quote of `#"…"` a code's): ANTLR refuses all
823, and each is an error here (fsh/lint says the mistake where it is written). The parser in use
reads three forms FSH.g4 does not: two for fsh/lint to report (an added element with no short, a
Mapping's `Target:` unquoted: 231 texts), and a `"""` string as an Invariant's `Expression:` or a
mapping comment, which SUSHI v3.21's grammar reads (11 texts); the comparison holds the parser to
FSH.g4 alone. Of the 101,603 texts ANTLR refuses, none passes here without an error but four of
those.

**The SUSHI golden corpus** (hand-authored FSH and JSON pairs): 22/22 compile to their JSON, and 22/22
survive FSH → FHIR → FSH → FHIR unchanged.

**The documentation.** `tests/guide-test.rkt`: every FSH block in guide.md is a project that checks
with no error and has an example to validate; the worked example's failure and each common problem
are reported as the guide quotes them. `tests/docs-test.rkt`: scribblings/fsh.scrbl renders with no
broken reference to its own sections or `fsh/…` bindings.

## What the remaining differences are

`tests/ig-harness.rkt` classifies every difference by kind, largest first, and the tests print the
classes: what the published resource has and ours lacks or has otherwise (`missing`, `differs`), and
what ours writes that the published one does not (`surplus`, `extra`). What is left: a quantity's
`unit` (written here from the UCUM code when the rule gives no display; SUSHI writes none — about
twenty examples across the guides); four Plan-Net profiles with an element SUSHI leaves out; an empty `^comment = ""` (two mCODE profiles); IPS's Bundle narratives; one mCODE
example whose published JSON is not what its FSH says; and in Genomics Reporting the SUSHI 2 shape
of a type-specific choice path, which SUSHI 3 and this compiler write as a type slice, and
OperationDefinitions that changed after publication. `CLAUDE.md` lists them in full.

## Running them

```sh
raco test .                              # everything, with the floors
raco test tests/ig-ips-test.rkt          # one IG (also ig-mcode, ig-genomics, gofsh-ips, gofsh-mcode)
raco test tests/sushi-importer-test.rkt  # the importer oracle
raco test tests/descent-test.rkt         # the parser against the published grammar (about 2 min)
raco test tests/golden-test.rkt tests/roundtrip-test.rkt
raco test tests/guide-test.rkt tests/docs-test.rkt   # the guide and the manual
raco test tests/sushi-alignment-test.rkt tests/cli-test.rkt   # SUSHI's behaviours, case by case; the command line
```

`tests/ig-plannet-test.rkt` and `tests/ig-hrex-test.rkt` fetch their packages from
packages.fhir.org once (checked against pinned checksums, kept in `tests/vendor/packages/`) and skip
with a note when offline.
