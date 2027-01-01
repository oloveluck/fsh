#lang racket/base

;;; pack.rkt — an FSH project's compiled resources as a FHIR NPM package (.tgz).
;;;
;;; The package is what the rest of the toolchain consumes (`raco fhir-server serve-ig <pkg.tgz>`, an SD
;;; index, a validator): package/package.json from the project's sushi-config.yaml (name = packageId
;;; or id, version, fhirVersions, canonical, title, description, license, author = publisher, and the
;;; dependencies plus the core package for the FHIR version); conformance resources and
;;; `Usage: #definition` instances in package/; every other instance (FSH's default usage is
;;; #example) in package/example/; a .index.json per folder (filename, resourceType, id, url,
;;; version, kind, type), as package tooling expects. Built entirely by this compiler — no SUSHI.

(require racket/contract racket/file racket/match json file/tar
         (only-in fhir/release release-of release-core release-name)
         (only-in fhir/core/r4/codes code:map-group-type-mode code:map-context-type code:concept-map-equivalence)
         (only-in fhir/core/r5/codes [code:concept-map-relationship code:relationship])
         "ig-config.rkt")

(provide (contract-out
          [pack-package! (->* (path-string? ig-config? (listof hash?) (hash/c string? string?))
                              (#:unnamed (listof string?)) path?)]
          [with-maps-written (-> (listof hash?) string? (listof hash?))]
          [artifact-file-names (->* ((listof hash?)) ((listof string?)) (listof string?))]
          [conformance-type? (-> string? boolean?)]))

(define conformance-types
  '("StructureDefinition" "ValueSet" "CodeSystem" "ConceptMap" "NamingSystem" "CapabilityStatement"
    "OperationDefinition" "SearchParameter" "StructureMap" "GraphDefinition" "MessageDefinition"
    "CompartmentDefinition" "ImplementationGuide" "TerminologyCapabilities" "Library" "Measure"
    "PlanDefinition" "ActivityDefinition" "Questionnaire" "ExampleScenario" "TestScript"))
(define (conformance-type? t) (and (member t conformance-types) #t))

;; core-of : fhir-version -> string   the core package a version's package depends on: the
;; release's (R6's ballot is hl7.fhir.r6.core — it was written as R4's, for want of a row), and
;; R4B's own for 4.3.0, which the registry publishes apart
(define (core-of fv)
  (define r (release-of fv))
  (cond [(regexp-match? #rx"^4[.]3" fv) "hl7.fhir.r4b.core"]
        [r (regexp-replace #rx"[.]tgz$" (release-core r) "")]
        [else "hl7.fhir.r4.core"]))

;; package-json : ig-config -> jsexpr
(define (package-json cfg)
  (define fv (or (ig-config-fhir-version cfg) "4.0.1"))
  (define deps (for/fold ([h (hasheq (string->symbol (core-of fv)) fv)])
                         ([d (in-list (ig-config-dependencies cfg))])
                 (hash-set h (string->symbol (car d)) (cdr d))))
  (for/fold ([h (hasheq 'name (or (ig-config-id cfg) "fsh.generated")
                        'version (or (ig-config-version cfg) "0.1.0")
                        'fhirVersions (list fv)
                        'type "fhir.ig"
                        'dependencies deps)])
            ([k '(canonical url title description license author)]
             [v (list (ig-config-canonical cfg) (ig-config-canonical cfg) (ig-config-title cfg)
                      (ig-config-description cfg) (ig-config-license cfg) (ig-config-publisher cfg))]
             #:when v)
    (hash-set h k v)))

(define (index-entry file r)
  (for/fold ([h (hasheq 'filename file 'resourceType (hash-ref r 'resourceType) 'id (hash-ref r 'id ""))])
            ([k '(url version kind type)] #:when (string? (hash-ref r k #f)))
    (hash-set h k (hash-ref r k))))

;; with-maps-written : (listof resource) fhir-version -> (listof resource)   the StructureMaps as they
;; are written out: one that states no id takes its url's last step, so that it is a file (and a
;; resource of a package) of its own name; in an R4 project it is in R4's form. Only where artifacts
;; are written: in a workspace the map is also what fml says it is.
(define (with-maps-written artifacts fhir-version)
  (define r4? (equal? (release-name (or (release-of fhir-version) (release-of "5.0.0"))) "R4"))
  (for/list ([a (in-list artifacts)])
    (cond
      [(equal? (hash-ref a 'resourceType #f) "StructureMap")
       (define step (and (not (hash-ref a 'id #f)) (regexp-match #px"([A-Za-z0-9.-]{1,64})$" (hash-ref a 'url ""))))
       (define named (if step (hash-set a 'id (cadr step)) a))
       (if r4? (r4-map named) named)]
      [else a])))

;; r4-map : StructureMap -> StructureMap   fml writes R5's form, which R4 refuses. What R4 has
;; otherwise: every group says its typeMode, a target with a context says what the context is, a
;; call's arguments are `variable` texts, a default is `defaultValueString`, and a contained
;; ConceptMap's targets have an `equivalence`.
(define (r4-map m)
  (define (each js key f) (if (hash-ref js key #f) (hash-update js key (lambda (xs) (map f xs))) js))
  (define (missing js key value) (if (hash-ref js key #f) js (hash-set js key value)))
  (define (renamed js from to f) (if (hash-has-key? js from) (hash-set (hash-remove js from) to (f (hash-ref js from))) js))
  (define (argument p) (for/first ([(k v) (in-hash p)] #:when (regexp-match? #rx"^value" (symbol->string k))) (if (string? v) v (format "~a" v))))
  (define (rule r)
    (let* ([r (each r 'source (lambda (s) (renamed s 'defaultValue 'defaultValueString values)))]
           [r (each r 'target (lambda (t) (if (hash-ref t 'context #f) (missing t 'contextType (code:map-context-type "variable")) t)))]
           [r (each r 'dependent (lambda (d) (renamed d 'parameter 'variable (lambda (ps) (map argument ps)))))])
      (each r 'rule rule)))
  (define (group g) (each (missing g 'typeMode (code:map-group-type-mode "none")) 'rule rule))
  (define (concept-map c)
    (if (equal? (hash-ref c 'resourceType #f) "ConceptMap")
        (each c 'group (lambda (g) (each g 'element (lambda (e) (each e 'target (lambda (t) (renamed t 'relationship 'equivalence equivalence-of)))))))
        c))
  (each (each m 'group group) 'contained concept-map))

;; equivalence-of : R5 relationship -> R4 equivalence   (R4's is of the target to the source)
(define (equivalence-of relationship)
  (match relationship
    [(code:relationship "equivalent") (code:concept-map-equivalence "equivalent")]
    [(code:relationship "source-is-narrower-than-target") (code:concept-map-equivalence "wider")]
    [(code:relationship "source-is-broader-than-target") (code:concept-map-equivalence "narrower")]
    [(code:relationship "not-related-to") (code:concept-map-equivalence "disjoint")]
    [_ (code:concept-map-equivalence "relatedto")]))

;; artifact-file-names : (listof resource) [(listof string)] -> (listof string)   <Type>-<id>.json,
;; one name per artifact. A resource with no id (an instance of a logical model, which has no `id`
;; element) is named by `unnamed` — the names of the Instances that made the id-less resources, in
;; order — when there is one name for each, else "instance". A name already given gets -2, -3 …
;; instead of overwriting the first.
(define (artifact-file-names artifacts [unnamed '()])
  (define id-less (for/sum ([a (in-list artifacts)]) (if (hash-ref a 'id #f) 0 1)))
  (define names (if (= (length unnamed) id-less) unnamed '()))
  (for/fold ([out '()] [seen (hash)] [names names] #:result (reverse out)) ([a (in-list artifacts)])
    (define id (hash-ref a 'id #f))
    (define stem (format "~a-~a" (hash-ref a 'resourceType "Resource")
                         (cond [id id] [(pair? names) (car names)] [else "instance"])))
    (define n (add1 (hash-ref seen stem 0)))
    (values (cons (if (= n 1) (format "~a.json" stem) (format "~a-~a.json" stem n)) out)
            (hash-set seen stem n)
            (if (and (not id) (pair? names)) (cdr names) names))))

;; pack-package! : out.tgz config resources usages [#:unnamed names] -> out path
;; usages: instance id -> "#example" | "#definition" (default #example)
(define (pack-package! out cfg given usages #:unnamed [unnamed '()])
  (define resources (with-maps-written given (or (ig-config-fhir-version cfg) "4.0.1")))
  (define dir (make-temporary-file "fsh-pack-~a" 'directory))
  (define pkg (build-path dir "package"))
  (make-directory* (build-path pkg "example"))
  (define (definitional? r)
    (define t (hash-ref r 'resourceType))
    (or (conformance-type? t)
        (equal? (hash-ref usages (hash-ref r 'id "") "#example") "#definition")))
  (define placed
    (for/list ([r (in-list resources)] [file (in-list (artifact-file-names resources unnamed))])
      (define sub (if (definitional? r) pkg (build-path pkg "example")))
      (call-with-output-file (build-path sub file) #:exists 'replace (lambda (o) (write-json r o)))
      (list sub file r)))
  (for ([sub (list pkg (build-path pkg "example"))])
    (define here (filter (lambda (p) (equal? (car p) sub)) placed))
    (call-with-output-file (build-path sub ".index.json") #:exists 'replace
      (lambda (o) (write-json (hasheq 'index-version 1 'files (for/list ([p (in-list here)]) (index-entry (cadr p) (caddr p)))) o))))
  (call-with-output-file (build-path pkg "package.json") #:exists 'replace
    (lambda (o) (write-json (package-json cfg) o)))
  (define out* (path->complete-path out))
  (when (file-exists? out*) (delete-file out*))
  (parameterize ([current-directory dir]) (tar-gzip out* "package"))
  (delete-directory/files dir)
  out*)

(module+ test
  (require rackunit)
  ;; one file name per artifact: <Type>-<id>.json; a resource with no id (an instance of a logical
  ;; model) is named by its Instance when every id-less resource has a name, else "instance"; a name
  ;; taken gets -2 (two such instances used to be written to ONE file, the later over the earlier)
  (define as (list (hasheq 'resourceType "StructureDefinition" 'id "intake")
                   (hasheq 'resourceType "intake" 'name "Ann")
                   (hasheq 'resourceType "Patient" 'id "p")
                   (hasheq 'resourceType "intake" 'name "Bob")))
  ;; the core package a package of each FHIR version depends on
  (check-equal? (map core-of '("4.0.1" "4.3.0" "5.0.0" "6.0.0-ballot4" "6.0.0"))
                '("hl7.fhir.r4.core" "hl7.fhir.r4b.core" "hl7.fhir.r5.core" "hl7.fhir.r6.core" "hl7.fhir.r6.core"))
  (check-equal? (artifact-file-names as '("ann-intake" "bob-intake"))
                '("StructureDefinition-intake.json" "intake-ann-intake.json" "Patient-p.json" "intake-bob-intake.json"))
  (check-equal? (artifact-file-names as)
                '("StructureDefinition-intake.json" "intake-instance.json" "Patient-p.json" "intake-instance-2.json"))
  ;; R4's form of a map (fhir-examples' r4-map-test validates a packed one); R5's is left as it is
  (define a-map
    (hasheq 'resourceType "StructureMap" 'id "m"
            'group (list (hasheq 'name "g" 'rule
                                 (list (hasheq 'name "r" 'target (list (hasheq 'context "t" 'element "e") (hasheq 'variable "v"))
                                               'dependent (list (hasheq 'name "h" 'parameter (list (hasheq 'valueId "s") (hasheq 'valueString "x"))))))))))
  (check-equal? (with-maps-written (list a-map) "5.0.0") (list a-map))
  (check-equal? (hash-ref (car (with-maps-written (list a-map) "4.0.1")) 'group)
                (list (hasheq 'name "g" 'typeMode "none" 'rule
                              (list (hasheq 'name "r" 'target (list (hasheq 'context "t" 'element "e" 'contextType "variable") (hasheq 'variable "v"))
                                            'dependent (list (hasheq 'name "h" 'variable '("s" "x"))))))))
  ;; a map beside an instance with no id: each has a name
  (check-equal? (artifact-file-names
                 (with-maps-written (list (hasheq 'resourceType "Form") (hasheq 'resourceType "StructureMap" 'url "http://x.org/StructureMap/FormToBP")) "5.0.0")
                 '("form-1"))
                '("Form-form-1.json" "StructureMap-FormToBP.json"))
  (check-equal? (artifact-file-names as '("only-one")) (artifact-file-names as)))
