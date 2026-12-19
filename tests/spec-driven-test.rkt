#lang racket/base

;;; tests/spec-driven-test.rkt — the family's first rule (the fhir repository's CLAUDE.md, "The rule:
;;; everything is spec driven"), held for the modules where FHIR Shorthand meets FHIR: what a
;;; StructureDefinition, a ValueSet, a CodeSystem and an ImplementationGuide state as codes (kinds,
;;; derivations, binding strengths, discriminators, slicing rules, extension contexts, standards
;;; statuses, type characteristics, filter operators, content modes, statuses, contact systems) and
;;; the core extensions the compiler writes or reads are named through what the fhir package
;;; generates from the core packages (fhir/core/r4, fhir/core/r5), none typed as text. Each
;;; exception is named with its reason. FSH's own words (its lexer, parser, printer and editor
;;; support) are the language's, not FHIR's codes, and are not held here.

(module+ test
  (require rackunit fhir/kernel/spec-driven
           (prefix-in r4: fhir/core/r4/codes) (prefix-in r5: fhir/core/r5/codes))
  (define sets (append r5:code-sets r4:code-sets))
  (define (element name) (format "an element named ~a" name))
  (define (held file allowed)
    (test-case file
      (check-equal? (literal-problems (collection-file-path file "fsh") #:code-sets sets #:allowed allowed)
                    '())))
  (held "sd.rkt"
        `(("http://hl7.org/fhir/StructureDefinition/Extension" . "the Extension type's canonical, which a Parent may name")
          ("url" . ,(element "url")) ("pattern" . "the prefix of a pattern[x] key")
          ("0" . "a cardinality's maximum") ("string" . "the name of FHIR's string primitive type")))
  (held "compile.rkt"
        `(("extension" . ,(element "extension")) ("value" . ,(element "value")) ("url" . ,(element "url"))
          ("id" . ,(element "id")) ("instance" . "a word of an error message: an instance, or a definition")))
  (held "decompile.rkt" '())
  (held "terminology.rkt" '())
  (held "instance.rkt"
        `(("id" . ,(element "id")) ("extension" . ,(element "extension")) ("url" . ,(element "url"))
          ("resource" . "a word of an error message: what a value given by name must be")
          ("number" . "a word of an error message: what a value given was")
          ("date" . "the name of FHIR's date primitive type: the types whose text is held to the calendar")))
  (held "check.rkt" '())
  (held "ig-workspace.rkt"
        '(("reference" . "a column of the guide's table") ("example" . "a column of the guide's table")
          ("profile" . "a column of the guide's table")))
  (held "pack.rkt"
        '(("instance" . "the name of a file whose resource has no id")
          ("example" . "a package's folder of examples")))
  (held "ig.rkt"
        '(("http://hl7.org/fhir/tools/StructureDefinition/ig-parameter"
           . "the IG Publisher's tools package (hl7.fhir.uv.tools), which is not vendored")
          ("http://hl7.org/fhir/tools/CodeSystem/ig-parameters"
           . "the IG Publisher's tools package (hl7.fhir.uv.tools), which is not vendored")
          ("value" . "the name of the ig-parameter extension's value part")
          ("id" . "a key of sushi-config.yaml") ("url" . "a key of sushi-config.yaml")
          ("email" . "a key of sushi-config.yaml") ("status" . "a key of sushi-config.yaml")
          ("date" . "a key of sushi-config.yaml") ("uri" . "a key of sushi-config.yaml (a dependency's)")
          ("extension" . "a key of a page in sushi-config.yaml") ("in" . "a small word title case leaves in lower case")))
  (held "lint.rkt"
        '(("example" . "an FSH Usage word: #example") ("D" . "an FSH flag: D, draft"))))
