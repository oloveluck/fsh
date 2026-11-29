#lang s-exp syntax/module-reader

;;; reader.rkt — the #lang fsh reader.
;;;
;;; Reads the whole source as FSH, parses it into entity ASTs (the same parser the embedded API and
;;; the `raco fsh` CLI use), compiles them once (fsh/module: under the nearest sushi-config.yaml,
;;; raising the first rule-level error at its rule), and emits one form for the module language
;;; fsh/base:
;;;   (fsh-module-form <kept> <document> (<loc> …) (<file> …) <fhir-version>)
;;; the resources when the build can keep them (else #f: compiled when the module is loaded), the
;;; ASTs as bytes, each entity's position, and the files the compilation read.

fsh/base

#:read        fsh-read
#:read-syntax fsh-read-syntax
#:whole-body-readers? #t

(require (only-in fsh/parser/parse parse-fsh-doc/located)
         (only-in fsh/module module-compilation)
         (only-in racket/fasl s-exp->fasl)
         (only-in racket/port port->string))

(define (source-name src) (cond [(path? src) (path->string src)] [(string? src) src] [else #f]))
;; a parse error raises exn:fail:diagnostic, positioned in this file (fhir/diagnostic); so does a
;; rule the compiler finds wrong on its own (`* birthdate 1..1`: `birthdate` is not an element of
;; Patient), as `raco make` fails on `#lang fml`'s and `#lang cql`'s. Each entity's position (a
;; prefab `loc`) goes with it, so an entity that fails when the module runs (an InstanceOf another
;; file defines) is reported at its header, not with a stack trace
(define (fsh-read-syntax src in)
  (define located (parse-fsh-doc/located (port->string in) #:source (source-name src)))
  (define entities (map car located))
  (define-values (kept files version) (module-compilation entities src))
  (list (datum->syntax #f (list 'fsh-module-form kept (s-exp->fasl entities) (map cdr located)
                                (map path->string files) version))))

(define (fsh-read in)
  (map syntax->datum (fsh-read-syntax #f in)))
