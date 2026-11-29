#lang racket/base

;;; module.rkt — what a `#lang fsh` module is made of.
;;;
;;; A module is compiled under its SETTING: the nearest sushi-config.yaml's canonical, FHIR version
;;; and dependencies (as `raco fsh` reads them), else the compiler's defaults. Its build
;;; (lang/reader.rkt) compiles it once and, when the result depends on nothing but the file, the
;;; setting's files and the packages, KEEPS the resources in the compiled module
;;; (`module-compilation`): loading the module then compiles nothing and loads no compiler. What
;;; cannot be kept is compiled when the module is loaded, as it always was (`compile-module`):
;;;   - a file that needs a name another file defines (a Parent, an InstanceOf, a RuleSet): FSH has
;;;     no import, so the name is found only among what the modules required before it registered;
;;;   - a build whose process reads resources by another FHIR version's types than the setting's
;;;     (a process holds one version's types: fhir/model/registry);
;;;   - a file that defines a Logical model or a Resource: compiling it registers the type, which a
;;;     module loaded after it may name.
;;;
;;; base.rkt (the module language) loads this module only for a file of the second kind, and for
;;; `resources` (the typed nodes).

(require racket/contract
         (only-in racket/fasl s-exp->fasl fasl->s-exp)
         (only-in fhir/model/registry type-spec-of fhir-spec-url)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhir/sd/sd-index current-sd-packages)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/diagnostic diagnostic diagnostic? diagnostic-severity raise-diagnostic)
         (only-in "project.rkt" find-config)
         (only-in "context-hint.rkt" with-context-hint)
         (only-in "ig-config.rkt" read-ig-config ig-config-canonical ig-config-fhir-version ig-config-dependencies
                  ig-config-status ig-config-version ig-config-yaml dependency-packages implicit-packages)
         (only-in "yaml.rkt" yref yaml-boolean)
         (only-in "context.rkt" fsh-config-status fsh-config-version)
         (only-in "instance.rkt" consult-registry?)
         (only-in "parser/ast.rkt" fsh-logical? fsh-resource?)
         "compile.rkt")

(provide
 (contract-out
  ;; with-config : module-source thunk -> value   the thunk under the module's setting
  [with-config (-> any/c (-> any) any)]
  ;; module-compilation : entities module-source -> (values Kept files version)
  ;; the module compiled for its build. Raises the first rule-level error, positioned at its rule.
  ;; Kept: the resources (a list of jsexpr) when they can be kept, else #f; files: what the
  ;; compilation read besides the file (complete paths: the module is built again when one
  ;; changes); version: the FHIR version of its setting
  [module-compilation (-> list? any/c (values (or/c (listof hash?) #f) (listof path?) string?))]
  ;; compile-module : entities (listof loc|#f) module-source -> (listof jsexpr)   the module compiled
  ;; when it is loaded; an entity that fails raises one positioned line at its header
  [compile-module (-> list? list? any/c (listof hash?))]
  ;; typed-resources : (listof jsexpr) version -> (listof node|jsexpr)   each resource as a typed
  ;; node of the version's types (as it stands when it does not read)
  [typed-resources (-> (listof hash?) string? list?)]
  ;; types-in-force : -> "R4" | "R5" | … | #f   the FHIR version whose types this process reads by
  [types-in-force (-> (or/c string? #f))]))

;; ---- the setting -------------------------------------------------------------------------------
;; A Setting is (setting canonical version packages status own-version files): the canonical base,
;; the FHIR version, the package context (#f: the default), the status and version its definitions
;; take (#f: the compiler's own), and the files it was read from (the configuration, its dependency
;; packages) — what compile-project reads from the same configuration.
(struct setting (canonical version packages status own-version files))

;; source-directory : module-source -> path|#f
(define (source-directory src)
  (and (path? src) (let-values ([(d _n _x) (split-path src)]) (and (path? d) d))))

;; setting-of : module-source -> Setting   the nearest sushi-config.yaml's, else what is in force
(define (setting-of src)
  (define dir (source-directory src))
  (define file (and dir (find-config dir)))
  (define cfg (and file (read-ig-config file)))
  (cond
    [(not cfg) (setting (canonical-base) (fsh-fhir-version) (current-sd-packages) (fsh-config-status) (fsh-config-version) '())]
    [else
     (define-values (deps _missing) (dependency-packages (or (ig-config-dependencies cfg) '())))
     (define version (or (ig-config-fhir-version cfg) (fsh-fhir-version)))
     (define implicit (implicit-packages version))
     (setting (or (ig-config-canonical cfg) (canonical-base))
              version
              (config-packages deps implicit version (current-sd-packages))
              ;; a configuration that states no status means draft, as SUSHI's does; its version is
              ;; the definitions' only when it says `FSHOnly: true` (the IG Publisher sets it otherwise)
              (or (ig-config-status cfg) "draft")
              (and (eq? (yaml-boolean (yref (ig-config-yaml cfg) "FSHOnly")) #t) (ig-config-version cfg))
              (map complete (cons file (append deps implicit))))]))
(define (complete f) (simplify-path (path->complete-path f)))

;; config-packages : (listof path) (listof path) version (listof path)|#f -> (listof path)
;; the package context of a module under a configuration: its dependencies ahead of the caller's
;; packages; when the caller set none, ahead of what a project gets — the packages SUSHI loads
;; implicitly, then the VERSION's core package — as compile-project builds it. One list for equal
;; contexts (what is derived from a package context is remembered by the list itself).
(define contexts (make-hash))
(define (config-packages deps implicit version given)
  (define packages
    (cond [given (append deps given)]
          [else
           (define core (spec-package-path (if (r4? version) "hl7.fhir.r4.core.tgz" "hl7.fhir.r5.core.tgz") #:optional? #t))
           (append deps implicit (if core (list core) '()))]))
  (hash-ref! contexts packages (lambda () packages)))

;; in-setting : Setting thunk -> value
(define (in-setting s thunk)
  (parameterize ([canonical-base (setting-canonical s)]
                 [fsh-fhir-version (setting-version s)]
                 [fsh-config-status (setting-status s)]
                 [fsh-config-version (setting-own-version s)]
                 [current-sd-packages (setting-packages s)])
    (thunk)))

(define (with-config src thunk) (in-setting (setting-of src) thunk))

;; ---- one FHIR version's types to a process -------------------------------------------------------
;; The compiler reads element types from the registered types, which a process holds for ONE
;; version (types are registered by name: fhir/model/registry). A type's specification url says
;; which (https://hl7.org/fhir/R4/patient.html#Patient).
(define (r4? version) (regexp-match? #rx"^4[.]" version))
;; types-of : version -> "R4" | "R5"   the types a version is compiled by (as compile-project: 4.x
;; by R4's, anything else by R5's)
(define (types-of version) (if (r4? version) "R4" "R5"))
(define (types-in-force)
  (define spec (type-spec-of 'Patient))
  (define m (and spec (regexp-match #rx"/fhir/(R[0-9]+)/" (fhir-spec-url spec))))
  (and m (cadr m)))
;; ensure-types! : version -> boolean   are the version's types in force? They are loaded when the
;; process has not loaded them yet — over another version's when those are not pinned. Loaded
;; before, and since replaced, they cannot be put back: #f.
(define (ensure-types! version)
  (define want (types-of version))
  (unless (equal? (types-in-force) want)
    (dynamic-require (if (r4? version) 'fhir/r4/schemas 'fhir/r5/schemas) #f))
  (equal? (types-in-force) want))

;; ---- built ---------------------------------------------------------------------------------------
(define (module-compilation entities src)
  (define s (setting-of src))
  (define-values (out errors ds right-types?)
    (in-setting s
      (lambda ()
        (define right-types? (ensure-types! (setting-version s)))
        ;; alone: what other modules registered is not asked (it is no dependency of the build).
        ;; A compile that cannot run decides nothing.
        (with-handlers ([exn:fail? (lambda (_) (values #f '(failed) '() right-types?))])
          (define-values (out errors ds)
            (parameterize ([consult-registry? #f]) (compile-doc/diagnostics entities)))
          (values out errors ds right-types?)))))
  ;; the first rule-level error, at its rule. Only the rule checks: what another file defines (a
  ;; Parent, a RuleSet) is not this file's mistake, and what an example's values are against its
  ;; profile (a required element, a value it contradicts) is `raco fsh check`'s to say
  (define first-error
    (for/first ([d (in-list ds)]
                #:when (and (eq? (diagnostic-severity d) 'error) (not (required-element-diagnostic? d))))
      d))
  (when first-error (raise-diagnostic first-error))
  (values (and right-types? (null? errors) (not (ormap defines-type? entities)) (literal? out) out)
          (setting-files s)
          (setting-version s)))

;; defines-type? : entity -> boolean   a Logical model or a Resource: its compilation registers a type
(define (defines-type? e) (or (fsh-logical? e) (fsh-resource? e)))

;; literal? : any -> boolean   does the value come back the same from the bytes a compiled file holds?
(define (literal? v)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (equal? (fasl->s-exp (s-exp->fasl v)) v)))

;; ---- loaded --------------------------------------------------------------------------------------
(define (compile-module document locations src)
  (define s (setting-of src))
  (define-values (out errors)
    (in-setting s
      (lambda ()
        (unless (ensure-types! (setting-version s)) (warn-of-types! src (setting-version s)))
        (compile-doc/errors document))))
  (when (pair? errors)
    (define label (car (car errors)))
    (define at (for/first ([e (in-list document)] [l (in-list locations)] #:when (equal? (entity-label e) label)) l))
    (define dir (source-directory src))
    (define d (diagnostic 'fsh 'compile 'error (format "~a: ~a" label (exn-message (cdr (car errors)))) at))
    (raise-diagnostic (if dir (with-context-hint d dir '() #:module? #t) d)))
  out)

;; warn-of-types! : module-source version -> void   said once a module: it is compiled by the types
;; of another FHIR version than its setting's (the process loaded those first and they cannot be
;; replaced), so an element only its own version has is not written as that version writes it
(define warned (make-hash))
(define (warn-of-types! src version)
  (unless (hash-ref warned src #f)
    (hash-set! warned src #t)
    (eprintf "~a: written for FHIR ~a, compiled here by ~a's types (this program loaded them first): an element only FHIR ~a has is not written as it should be. Load this module before whatever loads ~a's types.\n"
             (if (path? src) (path->string src) "fsh") version (types-in-force) version (types-in-force))))

(define (typed-resources compiled version)
  (ensure-types! version)
  (for/list ([j (in-list compiled)])
    (let ([r (from-json j #:lenient? #t)]) (if (ok? r) (ok-value r) j))))

(module+ test
  (require rackunit)
  (check-equal? (types-of "4.0.1") "R4")
  (check-equal? (types-of "5.0.0") "R5")
  (check-true (literal? (list (hasheq 'a 1 'b (list "x" 2.5 #t 'null)))))
  (check-false (literal? (list (lambda () 1))))
  ;; the caller's packages after the dependencies; with none given, the version's own core package
  (check-equal? (config-packages (list (string->path "/d.tgz")) '() "4.0.1" (list (string->path "/c.tgz")))
                (list (string->path "/d.tgz") (string->path "/c.tgz")))
  (check-regexp-match #rx"r4[.]core" (path->string (car (config-packages '() '() "4.0.1" #f))))
  (check-regexp-match #rx"r5[.]core" (path->string (car (config-packages '() '() "5.0.0" #f))))
  ;; equal contexts are one list
  (check-eq? (config-packages '() '() "4.0.1" #f) (config-packages '() '() "4.0.1" #f)))
