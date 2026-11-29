#lang racket/base

;;; base.rkt — the module language for #lang fsh.
;;;
;;; The reader (lang/reader.rkt) parses a .fsh file into its entity ASTs, compiles them once, and
;;; emits ONE form here:
;;;   (fsh-module-form <kept> <document> (<loc> …) (<file> …) <fhir-version>)
;;; kept: the resources the file compiles to (FHIR jsexprs), when the build could keep them, else #f;
;;; document: the entity ASTs, as bytes (racket/fasl); loc: where each entity begins; file: what the
;;; compilation read besides the file (its sushi-config.yaml, the dependency packages).
;;; This custom #%module-begin gives the module:
;;;   compiled       the resources — the kept ones, as literals of the compiled module, else the
;;;                  document compiled now (module.rkt: a file that needs what another module
;;;                  defines, or built where its FHIR version's types could not be had)
;;;   resources      the same as typed nodes, made when first asked for
;;;   document       the entity ASTs, read when first asked for
;;;   canonical-of   a definition's url by name or id
;;; and registers what it defines with fhir/registry. A built module whose resources were kept loads
;;; no compiler and no FHIR types: it is the resources and their registration. `raco make` builds it
;;; again when the file, its configuration, a dependency package or the compiler changes.

(require (for-syntax racket/base syntax/parse compiler/cm-accomplice)
         racket/lazy-require
         (only-in racket/promise delay force)
         (only-in fhir/registry register-resources!)
         (only-in fhir/suggest did-you-mean)
         (only-in racket/string string-join))

;; what only some modules need, loaded when one does: the compiler (a module whose resources were
;; not kept), the typed nodes (`resources`), the entity ASTs (`document`), printing (`racket x.fsh`)
(lazy-require ["module.rkt" (compile-module)]
              ["types.rkt" (typed-resources)]
              [racket/fasl (fasl->s-exp)]
              [fhir/serialize/fhir-json (write-fhir-json)])

;; canonicals : compiled -> (hash name|id -> url)
;; unknown-canonical : name names -> raises   one line, the nearest name and the others (a raw
;; arguments error with a stack was what a misspelt `canonical-of` gave)
(define (unknown-canonical name names)
  (raise-user-error 'canonical-of "this file defines nothing named ~s~a; it defines ~a"
                    name (did-you-mean name names) (string-join (map (lambda (n) (format "`~a`" n)) (sort names string<?)) ", ")))

(define (canonicals compiled)
  (for*/fold ([h (hash)]) ([j (in-list compiled)] #:when (string? (hash-ref j 'url #f))
                          [k (in-list (list (hash-ref j 'name #f) (hash-ref j 'id #f)))] #:when (string? k))
    (hash-set h k (hash-ref j 'url))))

(provide (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [fsh-module-begin #%module-begin])
         fsh-module-form)

;; (fsh-module-form …) is only read by the module-begin below
(define-syntax (fsh-module-form stx)
  (raise-syntax-error #f "the form of a `#lang fsh` module's body, as its reader writes it" stx))

;; (define-forced name promise): `name` is the promise's value wherever it is used — a value of
;; the module that is made the first time it is asked for
(define-syntax-rule (define-forced name promise)
  (define-syntax name
    (lambda (stx)
      (syntax-case stx ()
        [id (identifier? #'id) #'(force promise)]
        [(id . args) #'((force promise) . args)]))))

(define-syntax (fsh-module-begin stx)
  (syntax-parse stx
    [(_ ((~datum fsh-module-form) kept asts:bytes (at ...) (file:str ...) version:str))
     ;; what the compilation read besides this file: `raco make` builds the module again when one changes
     (for ([f (in-list (syntax->list #'(file ...)))]) (register-external-file (string->path (syntax-e f))))
     #'(#%module-begin
        (define source (variable-reference->module-source (#%variable-reference)))
        (define the-document (delay (fasl->s-exp asts)))
        (define compiled                                  ; (listof FHIR jsexpr)
          (or 'kept (compile-module (force the-document) '(at ...) source)))
        ;; canonical-of : name|id -> url   a profile's, extension's, value set's or code system's
        (define (canonical-of name)
          (hash-ref (canonicals compiled) name
                    (lambda () (unknown-canonical name (hash-keys (canonicals compiled))))))
        ;; the module system as the FHIR registry: what this file defines resolves by canonical
        ;; (fhir/registry) — a profile for `#:profile`, a value set for `$expand`, a logical model
        ;; for a map's `uses` — once the module is required
        (register-resources! compiled #:source source)
        (define the-resources (delay (typed-resources compiled version)))   ; (listof typed fhir node | jsexpr)
        (define-forced document the-document)
        (define-forced resources the-resources)
        (provide document compiled resources canonical-of)
        (module+ main
          (for ([j (in-list compiled)]) (write-fhir-json j #:indent 2) (newline))))]))
