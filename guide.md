# FHIR Shorthand (FSH)

FSH is how you say what valid FHIR data looks like: profiles, extensions, value sets, code systems,
logical models, and example instances. A directory of `.fsh` files is one project. It compiles to
FHIR JSON (StructureDefinitions, ValueSets, CodeSystems, the instances), and every example instance
is validated against the profiles it claims. Each problem is reported at the rule that caused it,
with the profile rule that constrains it.

This guide is for writing FSH here: the language in brief, the ways to run it, and what to do when
something goes wrong. The specification is the reference for the language itself.

## Official references
- FHIR Shorthand specification: https://hl7.org/fhir/uv/shorthand/
- Language reference: https://hl7.org/fhir/uv/shorthand/reference.html
- FSH School (tutorials, SUSHI): https://fshschool.org/docs/

## Cheat sheet
```fsh
Alias: $loinc = http://loinc.org             // a name for a url

Profile: BloodPressurePanel                  // constrain a resource
Parent: Observation
Id: bp-panel
Title: "Blood pressure panel"
* status = #final                            // fixed value (a pattern)
* code = $loinc#85354-9                      // system#code
* subject 1..1 MS                            // cardinality, must-support
* subject only Reference(Patient)            // narrow a type
* component 2..*
* category from http://hl7.org/fhir/ValueSet/observation-category (required)   // binding
* obeys bp-1                                 // an invariant

Invariant: bp-1
Description: "A panel has a value or its components"
Expression: "value.exists() or component.exists()"
Severity: #error

Instance: bp-example                         // an example, validated against its profile
InstanceOf: BloodPressurePanel
* status = #final
* code = $loinc#85354-9
* subject = Reference(Patient/example)
* component[0].code = $loinc#8480-6          // [0], [1]: repeating elements by index
* component[0].valueQuantity = 120 'mm[Hg]'  // a UCUM quantity
* component[1].code = $loinc#8462-4
* component[1].valueQuantity = 80 'mm[Hg]'

ValueSet: HbA1cTests
Id: hba1c-tests
* $loinc#4548-4 "Hemoglobin A1c/Hemoglobin.total in Blood"
* include codes from system http://snomed.info/sct where concept is-a #44054006
```
Comments are `//` and `/* … */`. Paths are element names from the parent (`component.code`,
`value[x]`, `valueQuantity`). In instances, `[0]` indexes a repeating element, `[+]` takes the
next one and `[=]` the current one; a slice is `component[systolic]`. An Instance of a profile
need not repeat what the profile fixes: a required element's fixed value is written for it, and an
entry named by its slice gets the slice's (`* component[systolic].valueQuantity = 120 'mm[Hg]'`
alone, the code from the profile) — fewer lines, and nothing to get wrong. `Id:` gives the resource
id (and the canonical `<canonical>/StructureDefinition/<id>`); without it the name is used.
A quantity is `120 'mm[Hg]'` (its `code` and `system`, no `unit`, as SUSHI writes it), or
`120 'mm[Hg]' "mmHg"` to give a `unit` as well. A Reference or Canonical target may pin a
version, `Reference(USCorePatientProfile|7.0.0)`; several targets are joined with `or`.

## Worked example
A profile for HbA1c results, and an example that conforms to it:
```fsh
Alias: $loinc = http://loinc.org

Profile: HbA1cObservation
Parent: Observation
Id: hba1c-observation
* status = #final
* code = $loinc#4548-4
* subject 1..1
* value[x] only Quantity

Instance: hba1c-example
InstanceOf: HbA1cObservation
* status = #final
* code = $loinc#4548-4
* subject = Reference(Patient/example)
* valueQuantity = 7.2 '%'
```
`raco fsh check` on it: one example, no errors. Change the example's status to `#preliminary` and
the check reports, at that rule, that `Observation.status` does not match the pattern `final`, and
names the profile rule that set it.

## Running it
**Command line.** `fsh` (or `raco fsh`):
```
fsh check dir/                      # compile + validate every example; problems at their rules; exit 1 on an error
fsh dir/ -o out/                    # the resources as FHIR JSON files (default: dir/fsh-generated)
fsh dir/ --pack out.tgz             # a FHIR NPM package (needs sushi-config.yaml)
fsh --decompile resource.json       # FHIR -> FSH (GoFSH)
```
A project's `sushi-config.yaml` (as SUSHI reads it) gives its `canonical`, `fhirVersion` and
`dependencies`, so a `Parent` can be a dependency's profile (`USCorePatientProfile`). US Core, IPS,
mCODE and a few more packages come with the tools; `raco fhir fetch <package> [version]` gets any
other. Without one, `--canonical` and
`--fhir-version` set them. `--format json` (or `outcome`) puts the diagnostics on stdout.

**As a module.** A file that starts with `#lang fsh` is a Racket module providing `compiled` (the
resources as JSON), `resources` (typed nodes) and `document` (the FSH AST); its profiles, value sets
and code systems are registered when it is required, so other modules find them by canonical.
```
#lang fsh
Profile: AdultPatient
Parent: Patient
* birthDate 1..1
```
saved as `patients.fsh`, is used from Racket as `(require "patients.fsh")` (then `compiled`).
A built module (`raco make`) holds the resources its build compiled: loading it compiles nothing,
and `raco make` builds it again when the file, its `sushi-config.yaml` or a dependency package
changes. (A file that needs a name another file defines is compiled when it is loaded, after
the module that defines the name.)
Without the `#lang fsh` line, requiring the file fails with `default-load-handler: expected a
`module' declaration, but found something else`: add the line. `raco fsh` reads the file with or
without it.

**In a workspace** (fhir-mcp). The workspace's `.fsh` files are one project, compiled with
`workspace.yaml`'s canonical, FHIR version and packages. `write` answers a file's problems at their
lines; `check` checks the whole project. `run` of a file gives the resources its entities compile
to, each with its problems; `explain` of an entity gives its resource and its problems, an
example's validation issues traced to the rules that wrote the elements. `describe("Patient")`
lists a type's elements. What the FSH defines, the other languages see by canonical: a CQL library
uses its value sets, a VCL file is a value set beside it.

## Common problems
- `Patient.birthDate: minimum required = 1, but found 0 (no rule of bad-patient writes `birthDate`)`:
  a required element missing from an example is reported at the Instance's first line (no rule wrote
  it, so there is no rule line to point at); the profile's rule that requires it is named after it.
- `` `nmae` is not an element of Patient ``: a misspelled path, at its rule. The first step of a
  path must be an element of the Parent.
- `Observation.status: value does not match required pattern "final" (constrained by profile …)`:
  the example contradicts a fixed value in its profile; the message names the profile's rule.
- `instance fast: Observation: hr-range: A heart rate is between 20 and 250 /min (found
  valueQuantity = 300 '/min')`: an example breaks a profile's invariant; the problem is at the rule
  that wrote what the invariant found (`* valueQuantity = 300 '/min'`), and quotes it. A failing item
  of a list is named by its index (`found component[0].valueQuantity = 20 'kPa' (= 150 'mm[Hg]')`, the
  value in the rule's unit when it converts); something missing
  is said so (`found no component matching '8462-4'`), at the instance.
- `` Parent `X` not found ``: nothing defines the Parent — not a FHIR type, not a profile,
  extension or logical model in the project, not in the packages. Check the name, or add the
  package that defines it to `dependencies`. The profile is not compiled.
- `the StructureDefinition id `x` is already used (file:line)`: two definitions share an id (the
  name, when there is no `Id:`), so one would replace the other. Give one of them its own `Id:`.
  Instances too: `the Patient instance id `ann` is already used` — two instances of one type (or
  profile) with one id, often a file of data written beside a project's examples.
- `` unexpected sequence `%` — a quantity's UCUM unit is quoted: `7.1 '%'` ``: a unit written bare
  after a number (`* valueQuantity = 7.1 %`); FSH quotes it, `7.1 '%'`, or `7.1 'mm[Hg]' "mmHg"`.
- `` RuleSet `X` not found ``: an `insert` of a RuleSet no file of the project defines (a typo in
  its name, or a file missing from the directory).
- An example with `minimum required = 2, but found 0`: the profile's cardinality (`component 2..*`)
  — the example must have the elements its profile requires.
  Compiling alone (`raco fsh`, a `#lang fsh` module, a workspace) says it too, as SUSHI does, at the
  instance: `` `Questionnaire.status` is required (1 at least) and the instance gives it 0 times: add
  `* status = …` ``; and a value the profile assigns otherwise: `` the instance gives
  `Observation.status` the value "amended", and its profile assigns "final" there ``. The instance is
  still written. `raco fsh check` gives the validator's line instead, traced to the rules.
- `` Cannot assign "changed": it is no date `` (or `the number 64: it is no Address`, `0.45: it is
  no integer`): a value its element cannot hold, as SUSHI refuses it. In a profile or a caret rule
  the definition is not compiled; in an instance it is said at the instance.
- `valueString is not allowed in slice 'diastolic' (value[x]: Quantity)`: an entry of a slice
  uses a type the slice's `only` rule excludes. The error sits on the instance rule that wrote the
  entry and names the slice's rule in the profile.
- `fsh parse error: unexpected sequence `#``: a `#` comment; FSH comments are `//`.

### Writing a guide that HL7's validator will judge

A guide is checked here and judged, nearly everywhere, by HL7's validator. Where the two would
differ, the check says so (each of these was measured: guides written without them lost one
record in eight to the reference):

- **An invariant answers true, or it fails.** `Expression: "value > 0"` answers nothing of a
  record without a value, and nothing counts as not met (`… (the expression gave no answer, which
  counts as not met)`). Write what you mean: `value.exists() implies value > 0`. An expression that
  fails when evaluated (a text function asked of a date, several values given to a function of
  one) is not met either, and says why.
- **On a primitive element, the value is `$this`.** `* valueQuantity.value obeys in-range` with
  `Expression: "$this > 0 and $this <= 100"`: the focus is the number, and `value` of it is nothing.
- `` invariant `x`: HL7's validator misreads a negative number that `and`, `or`, `xor` or `implies`
  follows ``: put each comparison in brackets, `(v >= -0.3) and (v <= 1.0)`.
- `` invariant `x`: HL7's validator has no `toDate()` ``: compare the values as they are.
- `` invariant `x`: HL7's validator refuses a backslash in a string that begins no escape (`\.`) ``:
  in a regular expression write a class (`matches('^[0-9]+([.][0-9]+)?$')`), or double the
  backslash — four of them in an FSH `Expression:` string. The constraint otherwise fails for
  every record.
- `` invariant `x`: its expression is not FHIRPath ``: a validator fails such a constraint for
  every record.
- `` slice `component[weight]` is told by `code`, and its value is given below it, at
  `code.coding.code` ``: a slice is told by the value on its discriminator's own element. With
  `^slicing.discriminator.path = "code"`, write `* component[weight].code = $loinc#29463-7` (a
  pattern on `code`), not rules on `code.coding.code` or `code.coding.system`. A record of such a
  profile is refused (`the slicing of `component` cannot be evaluated`), as HL7's validator refuses it.
- What a slice says is held at every depth (`* component[weight].valueQuantity.system = $ucum`),
  and an invariant on an element of a slice is evaluated on that slice's entries.
- Not checked here, and refused by HL7's validator run without a terminology server: a value set
  made by a filter (`include codes from system X where …`) bound to an element of type `code`.
  List the codes.
- `` `severity` is a `code`, bound to SeverityVS, which takes codes from <url>: nothing here
  defines that code system ``: a `code` names no system, so HL7's validator works it out from the
  code system and, without one, refuses every code. Define the `CodeSystem` in the guide, or use
  the url FHIR gives (FHIR's own are lower case: `http://hl7.org/fhir/detectedissue-severity`).
- `` `component[doses].value[x]` is given a maximum of 28, and Observation.component.value[x] holds
  at most 1 ``: `* valueInteger 0..28` is a cardinality (how many values), not a range. The range
  of a number is `* valueInteger ^minValueInteger = 0` and `* valueInteger ^maxValueInteger = 28`
  (`…Decimal`, `…Quantity`, `…Date`): both ends are held, here and by HL7's validator.
- **`only Reference(Patient)` is not held against a record.** It says what the reference may
  point to; a validator given the record alone (HL7's, and this one) does not read the reference's
  text against it, so `"subject": {"reference": "Group/g1"}` passes. To refuse it, say it of the
  text: `Invariant: subject-is-patient`, `Expression: "reference.exists() implies
  reference.startsWith('Patient/')"`, `Severity: #error`, and `* subject obeys subject-is-patient`.
- **FSH says what changes, so know what the base says.** `* subject only Reference(Patient)` does
  not make `subject` required: it is `1..1` in Procedure and ServiceRequest and `0..1` in
  Observation. When a requirement says "required", write the cardinality (`* subject 1..1`).
- An Invariant's name is its key in the profile: do not take one of FHIR's own (`ref-1`, `obs-3`,
  `dom-6`, `ele-1`): HL7's validator faults the profile ("The constraint key 'ref-1' already
  exists … with a different expression"). Not checked here.
- An extension is refused where its `Context:` does not allow it (`Context: Observation.component`
  and the extension on the Observation itself), here and by HL7's validator.
