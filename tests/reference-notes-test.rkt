#lang racket/base

;;; reference-notes-test.rkt — what a guide's author is told when the guide is checked, about the
;;; validator the guide will be judged by.
;;;
;;; fhir-examples' value experiment N: sixteen guides written in FSH with this toolkit were right,
;;; by HL7's validator's verdict, on 86.9% of records; the same guides written as JSON and checked
;;; with HL7's validator on 99.1%. Four things an author wrote that this compiler took without a
;;; word and HL7's validator refuses every record (or some) for:
;;;   * an Invariant whose expression is no FHIRPath;
;;;   * one that HL7's FHIRPath engine reads otherwise than the specification (`toDate()`, which it
;;;     does not have; a negative number that `and`/`or` follows) — fhirpath/reference-notes;
;;;   * a slice whose value is given BELOW its discriminator, or ABOVE it.
;;; Each is a warning at the rule (the profile, for a slice): the guide still compiles, as SUSHI
;;; compiles it.

(require rackunit racket/list racket/string
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/sd/sd-index current-sd-packages)
         (only-in fhir/diagnostic diagnostic-severity diagnostic-message diagnostic-loc loc-line)
         (only-in fsh/parser/parse parse-fsh-doc)
         (only-in fsh/compile compile-doc/diagnostics canonical-base fsh-fhir-version))

(define r4-core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))

;; notes : string ... -> (listof (list severity line message))   the diagnostics of the FSH lines
(define (notes . lines)
  (parameterize ([current-sd-packages (list r4-core)] [fsh-fhir-version "4.0.1"] [canonical-base "http://example.org"])
    (define-values (_out errors found)
      (compile-doc/diagnostics (parse-fsh-doc (apply string-append (map (lambda (l) (string-append l "\n")) lines)))))
    (check-equal? errors '() "the guide compiles")
    (for/list ([d (in-list found)])
      (list (diagnostic-severity d) (and (diagnostic-loc d) (loc-line (diagnostic-loc d))) (diagnostic-message d)))))

(define (profile-with . rules)
  (append (list "Profile: Reading" "Parent: Observation") rules))

(when r4-core
  ;; an invariant as its author should write it: nothing is said
  (check-equal? (apply notes (append (profile-with "* obeys r-1")
                                     (list "Invariant: r-1" "Description: \"in range\""
                                           "Expression: \"value.exists() implies ((value.ofType(Quantity).value >= -0.3) and (value.ofType(Quantity).value <= 1.0))\""
                                           "Severity: #error")))
                '())
  ;; a negative number that `and` follows: a warning at the rule that applies the invariant
  (let ([ns (apply notes (append (profile-with "* obeys r-1")
                                 (list "Invariant: r-1" "Description: \"in range\""
                                       "Expression: \"value.ofType(Quantity).value >= -0.3 and value.ofType(Quantity).value <= 1.0\""
                                       "Severity: #error")))])
    (check-equal? (map car ns) '(warning))
    (check-equal? (cadar ns) 3)
    (check-regexp-match #rx"invariant `r-1`: HL7's validator misreads a negative number" (caddar ns)))
  ;; a function HL7's engine does not have
  (check-regexp-match #rx"invariant `r-2`: HL7's validator has no `toDate[(][)]`"
                      (caddar (apply notes (append (profile-with "* obeys r-2")
                                                   (list "Invariant: r-2" "Description: \"dated\""
                                                         "Expression: \"effective.ofType(dateTime).toDate() <= today()\"" "Severity: #error")))))
  ;; an expression that is no FHIRPath
  (check-regexp-match #rx"invariant `r-3`: its expression is not FHIRPath"
                      (caddar (apply notes (append (profile-with "* obeys r-3")
                                                   (list "Invariant: r-3" "Description: \"x\"" "Expression: \"value >\"" "Severity: #error")))))
  ;; a slice told by `code`, its value given below it
  (let ([ns (apply notes (profile-with "* component ^slicing.discriminator.type = #value"
                                       "* component ^slicing.discriminator.path = \"code\""
                                       "* component ^slicing.rules = #open"
                                       "* component contains weight 0..1"
                                       "* component[weight].code.coding.code = #29463-7"))])
    (check-equal? (map car ns) '(warning))
    (check-regexp-match #rx"slice `component\\[weight\\]` is told by `code`, and its value is given below it, at `code.coding.code`.*Give the value on `code` itself: `\\* component\\[weight\\].code = <system>#<code>`"
                        (caddar ns)))
  ;; a slice told by `code.coding.code`, its value given above it
  (let ([ns (apply notes (profile-with "* component ^slicing.discriminator.type = #value"
                                       "* component ^slicing.discriminator.path = \"code.coding.code\""
                                       "* component ^slicing.rules = #open"
                                       "* component contains weight 0..1"
                                       "* component[weight].code = http://loinc.org#29463-7"))])
    (check-regexp-match #rx"is told by `code.coding.code`, and its value is given above it, on `code`.*Slice by `code`" (caddar ns)))
  ;; several discriminators, the slice told at one of them and given a value below another
  ;; (FR Core's identifiers, by `system` and `type`): nothing is said — HL7's validator, asked,
  ;; accepts such a guide's records and refuses only a slice that says nothing at any
  (check-equal? (apply notes (profile-with "* identifier ^slicing.discriminator[0].type = #pattern"
                                           "* identifier ^slicing.discriminator[0].path = \"system\""
                                           "* identifier ^slicing.discriminator[1].type = #pattern"
                                           "* identifier ^slicing.discriminator[1].path = \"type\""
                                           "* identifier ^slicing.rules = #open"
                                           "* identifier contains finess 0..1"
                                           "* identifier[finess].system = \"https://finess.esante.gouv.fr\""
                                           "* identifier[finess].type.coding.system = \"http://example.org/types\""))
                '())
  ;; told at its discriminator: nothing is said
  (check-equal? (apply notes (profile-with "* component ^slicing.discriminator.type = #pattern"
                                           "* component ^slicing.discriminator.path = \"code\""
                                           "* component ^slicing.rules = #open"
                                           "* component contains weight 0..1"
                                           "* component[weight].code = http://loinc.org#29463-7"))
                '())

  ;; a regular expression with a backslash that begins no FHIRPath escape (N2's rerun)
  (let ([ns (apply notes (append (list "Invariant: when-form" "Description: \"a time to the second\""
                                       "Expression: \"$this.toString().matches('^[0-9]{2}(\\\\.[0-9]+)?$')\"" "Severity: #error" "")
                                 (profile-with "* effectiveDateTime obeys when-form")))])
    (check-equal? (map car ns) '(warning))
    (check-regexp-match #rx"invariant `when-form`: HL7's validator refuses a backslash in a string that begins no escape" (caddar ns)))

  ;; ---- fhir-examples' experiment N2: two more things that compile here and HL7's validator
  ;; does not take ----
  ;; a range written as a cardinality: a maximum above the base type's
  (let ([ns (apply notes (profile-with "* value[x] only integer" "* valueInteger 0..28"))])
    (check-equal? (map car ns) '(warning))
    (check-regexp-match #rx"`value\\[x\\]` is given a maximum of 28, and Observation.value\\[x\\] holds at most 1.*maxValueInteger" (caddar ns)))
  (check-equal? (apply notes (profile-with "* value[x] only integer" "* valueInteger 1..1" "* category 1..3")) '())
  ;; a `code` bound to a value set of codes from a code system nothing defines
  (let ([ns (notes "ValueSet: SeverityVS" "Id: issue-severity"
                   "* http://hl7.org/fhir/DetectedIssue-severity#high"
                   "* http://hl7.org/fhir/DetectedIssue-severity#low"
                   ""
                   "Profile: Problem" "Parent: DetectedIssue"
                   "* severity from SeverityVS (required)")])
    (check-equal? (map car ns) '(warning))
    (check-regexp-match #rx"`severity` is a `code`, bound to SeverityVS, which takes codes from http://hl7.org/fhir/DetectedIssue-severity: nothing here defines"
                        (caddar ns)))
  ;; the code system FHIR defines, and one this guide defines: nothing is said; nor of a
  ;; CodeableConcept, whose codings name their system
  (check-equal? (notes "ValueSet: SeverityVS" "Id: issue-severity"
                       "* http://hl7.org/fhir/detectedissue-severity#high"
                       ""
                       "Profile: Problem" "Parent: DetectedIssue"
                       "* severity from SeverityVS (required)")
                '())
  (check-equal? (notes "CodeSystem: Grades" "Id: grades" "* #high" "* #low"
                       ""
                       "ValueSet: GradeVS" "Id: grade-vs" "* include codes from system Grades"
                       ""
                       "Profile: Problem" "Parent: DetectedIssue"
                       "* severity from GradeVS (required)")
                '())
  (check-equal? (notes "ValueSet: KindVS" "Id: kind-vs" "* http://example.org/nowhere#a"
                       ""
                       "Profile: Problem" "Parent: DetectedIssue"
                       "* code from KindVS (required)")
                '()))
