#lang racket/base

;;; types.rkt — one FHIR version's types to a process, and resources read by them.
;;;
;;; The compiler reads element types from the registered types, which a process holds for ONE
;;; version (types are registered by name: fhir/model/registry). A type's specification url says
;;; which (https://hl7.org/fhir/R4/patient.html#Patient).
;;;
;;; Apart from module.rkt (which compiles) so that a built `#lang fsh` module asked for its
;;; `resources` — the kept JSON as typed nodes — loads the types and the reader, not the compiler.

(require racket/contract
         (only-in fhir/model/registry type-spec-of fhir-spec-url)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value))

(provide
 (contract-out
  ;; r4? : version -> boolean   is this a version of FHIR R4 ("4.0.1", "4.3.0")?
  [r4? (-> string? boolean?)]
  ;; types-of : version -> "R4" | "R5" | "R6"   the types a version is compiled by (as
  ;; compile-project: 4.x by R4's, 6.x by R6's, anything else by R5's)
  [types-of (-> string? string?)]
  ;; types-module : version -> module-path   the module that registers those types
  [types-module (-> string? symbol?)]
  ;; core-package : version -> path | #f   the version's core package, when it is installed
  [core-package (-> string? (or/c path? #f))]
  ;; types-in-force : -> "R4" | "R5" | … | #f   the FHIR version whose types this process reads by
  [types-in-force (-> (or/c string? #f))]
  ;; ensure-types! : version -> boolean   are the version's types in force? They are loaded when
  ;; the process has not loaded them yet — over another version's when those are not pinned.
  ;; Loaded before, and since replaced, they cannot be put back: #f.
  [ensure-types! (-> string? boolean?)]
  ;; typed-resources : (listof jsexpr) version -> (listof node|jsexpr)   each resource as a typed
  ;; node of the version's types (a resource that does not read stays JSON)
  [typed-resources (-> (listof hash?) string? list?)]))

(define (r4? version) (regexp-match? #rx"^4[.]" version))
(define (types-of version) (cond [(r4? version) "R4"] [(regexp-match? #rx"^6[.]" version) "R6"] [else "R5"]))
(define (types-module version)
  (case (types-of version) [("R4") 'fhir/r4/schemas] [("R6") 'fhir/r6/types] [else 'fhir/r5/schemas]))
(define (core-package version)
  (spec-package-path (case (types-of version) [("R4") "hl7.fhir.r4.core.tgz"] [("R6") "hl7.fhir.r6.core.tgz"] [else "hl7.fhir.r5.core.tgz"])
                     #:optional? #t))
;; A released version's types name their specification by its release (…/fhir/R4/patient.html);
;; the R6 ballot's name the build (build.fhir.org), which no release does.
(define (types-in-force)
  (define spec (type-spec-of 'Patient))
  (define url (and spec (fhir-spec-url spec)))
  (cond [(not url) #f]
        [(regexp-match #rx"/fhir/(R[0-9]+)/" url) => cadr]
        [(regexp-match? #rx"^https?://build[.]fhir[.]org/" url) "R6"]
        [else #f]))
(define (ensure-types! version)
  (define want (types-of version))
  (unless (equal? (types-in-force) want)
    (dynamic-require (types-module version) #f))
  (equal? (types-in-force) want))

(define (typed-resources compiled version)
  (ensure-types! version)
  (for/list ([j (in-list compiled)])
    (let ([r (from-json j #:lenient? #t)]) (if (ok? r) (ok-value r) j))))

(module+ test
  (require rackunit)
  (check-true (r4? "4.0.1"))
  (check-false (r4? "5.0.0"))
  (check-equal? (types-of "4.0.1") "R4")
  (check-equal? (types-of "4.3.0") "R4")
  (check-equal? (types-of "5.0.0") "R5")
  (check-equal? (types-of "6.0.0-ballot4") "R6")
  (check-equal? (map types-module '("4.0.1" "5.0.0" "6.0.0")) '(fhir/r4/schemas fhir/r5/schemas fhir/r6/types))
  (check-regexp-match #rx"r6[.]core" (path->string (core-package "6.0.0-ballot4"))))
