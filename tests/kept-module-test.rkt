#lang racket/base

;;; kept-module-test.rkt — a `#lang fsh` module keeps the resources its build compiled.
;;;
;;; A file that compiles on its own (from its text, its sushi-config.yaml and the packages) is
;;; compiled ONCE, when it is built: the built module holds the resources, and loading it loads
;;; neither the compiler nor any FHIR version's types. What it holds is what `compile-project`
;;; writes for the same folder — for an R4 project too, whose Instances the module language used to
;;; compile by R5's types. It names its configuration as a dependency and is built again when that
;;; changes. A file that needs a name another module defines, or that defines a type (a Logical
;;; model), is compiled when it is loaded, as before.

(require rackunit racket/file compiler/cm
         (only-in fsh/project compile-project project-artifacts))

(define dir (make-temporary-directory "fsh-kept-~a"))
(define (put! name text)
  (define f (build-path dir name))
  (let-values ([(d _n _x) (split-path f)]) (make-directory* d))
  (call-with-output-file f #:exists 'truncate (lambda (o) (void (write-string text o))))
  f)
(define (config canonical)
  (string-append "id: clinic\ncanonical: " canonical "\nfhirVersion: 4.0.1\nname: Clinic\nstatus: draft\nversion: 0.1.0\n"))
(put! "sushi-config.yaml" (config "http://example.org/clinic"))

;; an R4 project: a profile, and an example with an element only R4 has (R5 renamed it `medication`)
(define text
  (string-append "Profile: ClinicOrder\nParent: MedicationRequest\nId: clinic-order\n* authoredOn 1..1\n\n"
                 "Instance: order-1\nInstanceOf: ClinicOrder\nUsage: #example\n"
                 "* status = #active\n* intent = #order\n* authoredOn = \"2025-03-01\"\n"
                 "* medicationCodeableConcept = http://www.nlm.nih.gov/research/umls/rxnorm#1049502\n"
                 "* subject = Reference(Patient/ann)\n"))
(define orders (put! "input/orders.fsh" (string-append "#lang fsh\n" text)))

;; built : file -> void   the module built if it needs to be, as `raco make` decides
(define (built! file) (parameterize ([current-namespace (make-base-empty-namespace)]) (managed-compile-zo file)))
;; loaded : file (namespace-thunk) -> value   the module loaded in a namespace of its own
(define (loaded file thunk) (parameterize ([current-namespace (make-base-empty-namespace)]) (dynamic-require file #f) (thunk)))
(define (declared? m) (module-declared? `(lib ,m) #f))
(define (id-of j) (hash-ref j 'id #f))

(built! orders)
(define-values (compiled compiler? r4? r5?)
  (loaded orders (lambda () (values (dynamic-require orders 'compiled)
                                    (declared? "fsh/compile.rkt") (declared? "fhir/r4/schemas.rkt") (declared? "fhir/r5/schemas.rkt")))))
(check-false compiler? "a built module whose resources were kept loads without the compiler")
(check-false (or r4? r5?) "… and without a FHIR version's types")
(check-equal? (map id-of compiled) '("clinic-order" "order-1"))
(check-equal? (hash-ref (car compiled) 'url) "http://example.org/clinic/StructureDefinition/clinic-order")
;; the R4 element is there, as R4 writes it
(check-true (hash-has-key? (cadr compiled) 'medicationCodeableConcept))

;; what the module holds is what the project compiler writes for the folder
(define by-project (project-artifacts (compile-project (build-path dir "input"))))
(check-equal? compiled by-project)

;; the values made on demand: the typed nodes and the entity ASTs. The typed nodes take the
;; version's types and no compiler (fsh/types)
(define-values (resources compiler-for-nodes? r4-for-nodes? document)
  (loaded orders (lambda ()
                   (define nodes (dynamic-require orders 'resources))
                   (values nodes (declared? "fsh/compile.rkt") (declared? "fhir/r4/schemas.rkt")
                           (dynamic-require orders 'document)))))
(check-equal? (length resources) 2)
(check-false compiler-for-nodes? "`resources` loads no compiler")
(check-true r4-for-nodes? "`resources` loads the module's own FHIR version's types")
(check-equal? (length document) 2)
(check-equal? (prefab-struct-key (car document)) 'fsh-profile)

;; its configuration is a dependency: changed, the module is built again and says the new canonical
(define dep (call-with-input-file (build-path dir "input" "compiled" "orders_fsh.dep") read))
(check-true (for/or ([d (in-list (cdddr dep))]) (and (pair? d) (eq? (car d) 'ext) (regexp-match? #rx"sushi-config[.]yaml" (format "~s" d))))
            (format "~s" dep))
(define cfg (put! "sushi-config.yaml" (config "http://example.org/hospital")))
(file-or-directory-modify-seconds cfg (+ (current-seconds) 5))
(built! orders)
(check-equal? (hash-ref (car (loaded orders (lambda () (dynamic-require orders 'compiled)))) 'url)
              "http://example.org/hospital/StructureDefinition/clinic-order")

;; a file that needs what another module defines is compiled when it is loaded (the compiler is
;; there), after the module that defines it
(define profile (put! "split/profile.fsh" "#lang fsh\nProfile: SplitPatient\nParent: Patient\nId: split-patient\n* birthDate 1..1\n"))
(define example (put! "split/example.fsh" "#lang fsh\nInstance: ann\nInstanceOf: SplitPatient\nUsage: #example\n* birthDate = \"1980-02-28\"\n"))
(built! profile)
(built! example)
(define-values (claimed compiler-after-profile? compiler-after-example?)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (dynamic-require profile #f)
    (define before (declared? "fsh/compile.rkt"))
    (define c (dynamic-require example 'compiled))
    (values (hash-ref (hash-ref (car c) 'meta) 'profile) before (declared? "fsh/compile.rkt"))))
(check-equal? claimed '("http://example.org/hospital/StructureDefinition/split-patient"))
(check-false compiler-after-profile?)
(check-true compiler-after-example?)

;; a file that defines a Logical model registers a type when it compiles: it is compiled when loaded
(define model (put! "model/intake.fsh" "#lang fsh\nLogical: Intake\nId: intake\nTitle: \"Intake\"\n* born 0..1 date \"Born\"\n"))
(built! model)
(check-true (loaded model (lambda () (declared? "fsh/compile.rkt"))))

(delete-directory/files dir)
