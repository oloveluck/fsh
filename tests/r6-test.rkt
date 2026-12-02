#lang racket/base

;;; r6-test.rkt — a project that states FHIR R6 is compiled by R6's types against R6's core package.
;;; (It was compiled as R5, without a word: `Parent: InsuranceProduct`, a resource R6 has and R5
;;; does not, was "not found".) R6 is its fourth ballot, 6.0.0-ballot4, the newest core package
;;; the family ships. A process of its own: a process holds one FHIR version's types.

(require rackunit racket/file racket/list racket/string
         (only-in fhir/diagnostic diagnostic-severity diagnostic-message)
         "../project.rkt" "../check.rkt" (only-in "../types.rkt" types-in-force))

(define dir (make-temporary-directory "fsh-r6-~a"))
(display-to-file
 "id: example.r6\ncanonical: http://example.org/r6\nname: R6\nstatus: draft\nversion: 0.1.0\nfhirVersion: 6.0.0-ballot4\n"
 (build-path dir "sushi-config.yaml"))
(display-to-file
 (string-append
  "Profile: NamedProduct\nParent: InsuranceProduct\nId: named-product\n* name 1..1\n\n"
  "Instance: gold\nInstanceOf: NamedProduct\nUsage: #example\n* name = \"Gold\"\n\n"
  "Profile: DatedRequest\nParent: MedicationRequest\nId: dated-request\n* authoredOn 1..1\n* medication.concept 1..1\n")
 (build-path dir "r6.fsh"))

(define project (compile-project dir))
(define (errors ds) (filter (lambda (d) (eq? (diagnostic-severity d) 'error)) ds))
(check-equal? (map diagnostic-message (errors (project-diagnostics project))) '())
(check-equal? (types-in-force) "R6")
(check-equal? (project-fhir-version project) "6.0.0-ballot4")

(define (artifact id) (findf (lambda (r) (equal? (hash-ref r 'id #f) id)) (project-artifacts project)))
(let ([sd (artifact "named-product")])
  (check-equal? (hash-ref sd 'fhirVersion) "6.0.0-ballot4")
  (check-equal? (hash-ref sd 'type) "InsuranceProduct")
  (check-equal? (hash-ref sd 'baseDefinition) "http://hl7.org/fhir/StructureDefinition/InsuranceProduct"))
(check-equal? (hash-ref (artifact "gold") 'resourceType) "InsuranceProduct")

;; the examples are validated in R6 too: the conforming one is clean, one without the name is not
(check-equal? (errors (check-report-diagnostics (check-fsh-project dir))) '())
(display-to-file "Instance: nameless\nInstanceOf: NamedProduct\nUsage: #example\n* status = #active\n" (build-path dir "bad.fsh"))
(check-true (for/or ([d (in-list (check-report-diagnostics (check-fsh-project dir)))])
              (regexp-match? #rx"name" (diagnostic-message d))))
(delete-directory/files dir)
