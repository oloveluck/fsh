#lang racket/base
;;; predefined.rkt — a guide's predefined resources, as SUSHI reads them.
;;;
;;; A guide may keep resources it did not write in FSH beside its FSH: SUSHI reads the JSON files
;;; of the folders the IG Publisher reads (input/capabilities, extensions, models, operations,
;;; profiles, resources, vocabulary, examples, and each `path-resource` parameter of
;;; sushi-config.yaml), and a name, id or url in the FSH may name one of them (Da Vinci CRD binds
;;; `* modifier from NutrientCodes`, a ValueSet it keeps in input/resources). Here they are put in
;;; context as one more package, ahead of the dependencies: written once a content as an archive in
;;; the temporary directory, named by the SHA-1 of the files it holds.
;;;
;;; Only JSON is read (the toolkit reads no XML); a file that is no FHIR resource is passed over.
;;;
;;; Data:
;;;   A Predefined is (cons file jsexpr): a resource and the file it was read from.

(require racket/contract racket/file racket/list racket/string json file/sha1 file/tar
         (only-in fhir/ig-config ig-config-yaml)
         (only-in fhir/yaml yref))

(provide (contract-out
          [predefined-folders (-> path-string? any/c (listof path?))]
          [predefined-resources (-> path-string? any/c (listof (cons/c path? hash?)))]
          [predefined-package (-> path-string? any/c (or/c path? #f))]))

;; the folders under input/ the IG Publisher reads resources from, as SUSHI lists them
(define input-folders '("capabilities" "extensions" "models" "operations" "profiles" "resources" "vocabulary" "examples"))

;; path-resources : ig-config|#f -> (listof string)   the `path-resource` parameters (one or a list)
(define (path-resources cfg)
  (define v (and cfg (yref (ig-config-yaml cfg) "parameters" "path-resource")))
  (cond [(string? v) (list v)]
        [(list? v) (filter string? v)]
        [else '()]))

;; predefined-folders : dir config -> (listof path)   the folders that exist, under the guide's root
(define (predefined-folders root cfg)
  (remove-duplicates
   (for/list ([rel (in-sequences (in-list (map (lambda (f) (string-append "input/" f)) input-folders))
                                 (in-list (path-resources cfg)))]
              #:when (directory-exists? (build-path root rel)))
     (simplify-path (path->complete-path (build-path root rel))))))

;; resource-of : path -> jsexpr|#f   a JSON file's resource, or #f
(define (resource-of f)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define j (call-with-input-file f read-json))
    (and (hash? j) (string? (hash-ref j 'resourceType #f)) j)))

;; predefined-resources : dir config -> (listof Predefined)   the JSON resources of those folders,
;; each folder's files in name order (not into subfolders, as the IG Publisher reads them)
(define (predefined-resources root cfg)
  (for*/list ([d (in-list (predefined-folders root cfg))]
              [f (in-list (sort (directory-list d #:build? #t) string<? #:key path->string))]
              #:when (and (file-exists? f) (regexp-match? #rx"[.]json$" (path->string f)))
              [r (in-value (resource-of f))]
              #:when r)
    (cons f r)))

;; predefined-package : dir config -> path|#f   the predefined resources as a package (an archive in
;; the temporary directory), or #f when there are none
(define (predefined-package root cfg)
  (define rs (predefined-resources root cfg))
  (cond
    [(null? rs) #f]
    [else
     (define files
       (for/list ([p (in-list rs)] [i (in-naturals)])
         (define r (cdr p))
         (cons (format "~a-~a-~a.json" (hash-ref r 'resourceType) i (or (hash-ref r 'id #f) "x"))
               (jsexpr->bytes r))))
     (define key (sha1 (open-input-bytes (apply bytes-append (for/list ([f (in-list files)]) (bytes-append (string->bytes/utf-8 (car f)) #"\0" (cdr f)))))))
     (define out (build-path (find-system-path 'temp-dir) (format "fsh-predefined-~a.tgz" key)))
     (unless (file-exists? out)
       (define dir (make-temporary-directory "fsh-predefined-~a"))
       (define pkg (build-path dir "package"))
       (make-directory pkg)
       (call-with-output-file (build-path pkg "package.json")
         (lambda (o) (write-json (hasheq 'name "fsh.predefined" 'version "0.0.0") o)))
       (for ([f (in-list files)]) (call-with-output-file (build-path pkg (car f)) (lambda (o) (write-bytes (cdr f) o))))
       (define tmp (build-path (find-system-path 'temp-dir) (format "fsh-predefined-~a.part" key)))
       (parameterize ([current-directory dir]) (tar-gzip tmp "package"))
       (rename-file-or-directory tmp out #t)
       (delete-directory/files dir))
     out]))

(module+ test
  (require rackunit racket/file)
  (define root (make-temporary-directory))
  (make-directory* (build-path root "input" "resources"))
  (make-directory* (build-path root "input" "vocabulary"))
  (define (put rel j) (call-with-output-file (build-path root rel) (lambda (o) (write-json j o))))
  (put "input/resources/vs.json" (hasheq 'resourceType "ValueSet" 'id "nutrient" 'name "NutrientCodes" 'url "http://x/ValueSet/nutrient"))
  (put "input/resources/notes.json" (hasheq 'title "not a resource"))
  (put "input/vocabulary/cs.json" (hasheq 'resourceType "CodeSystem" 'id "c" 'url "http://x/CodeSystem/c"))
  (call-with-output-file (build-path root "input" "resources" "broken.json") (lambda (o) (display "{" o)))
  (call-with-output-file (build-path root "input" "resources" "x.xml") (lambda (o) (display "<ValueSet/>" o)))
  ;; the two folders, the resources of each, nothing that is no resource
  (check-equal? (length (predefined-folders root #f)) 2)
  (check-equal? (map (lambda (p) (hash-ref (cdr p) 'id)) (predefined-resources root #f)) '("nutrient" "c"))
  ;; the package: written once a content, found again by its name
  (define p (predefined-package root #f))
  (check-true (file-exists? p))
  (check-equal? (predefined-package root #f) p)
  ;; it is read as any package is: the value set by its name
  (parameterize ([(dynamic-require 'fhir/sd/sd-index 'current-sd-packages) (list p)])
    (check-equal? (hash-ref ((dynamic-require 'fhir/sd/sd-index 'resolve-canonical-raw) "ValueSet" "NutrientCodes") 'url)
                  "http://x/ValueSet/nutrient"))
  ;; none: no package
  (define empty (make-temporary-directory))
  (check-false (predefined-package empty #f))
  (delete-file p)
  (delete-directory/files root)
  (delete-directory/files empty))
