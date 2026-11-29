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
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value))

(provide
 (contract-out
  ;; r4? : version -> boolean   is this a version of FHIR R4 ("4.0.1", "4.3.0")?
  [r4? (-> string? boolean?)]
  ;; types-of : version -> "R4" | "R5"   the types a version is compiled by (as compile-project:
  ;; 4.x by R4's, anything else by R5's)
  [types-of (-> string? string?)]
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
(define (types-of version) (if (r4? version) "R4" "R5"))
(define (types-in-force)
  (define spec (type-spec-of 'Patient))
  (define m (and spec (regexp-match #rx"/fhir/(R[0-9]+)/" (fhir-spec-url spec))))
  (and m (cadr m)))
(define (ensure-types! version)
  (define want (types-of version))
  (unless (equal? (types-in-force) want)
    (dynamic-require (if (r4? version) 'fhir/r4/schemas 'fhir/r5/schemas) #f))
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
  (check-equal? (types-of "5.0.0") "R5"))
