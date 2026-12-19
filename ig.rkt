#lang racket/base

;;; ig.rkt — the implementation guide as a language: sushi-config.yaml compiled to the
;;; ImplementationGuide resource it states, and what is wrong with it, each problem at its line.
;;;
;;; The syntax is SUSHI's (https://fshschool.org/docs/sushi/configuration/): no new one. What the
;;; file gives is read as SUSHI reads it; what the project's other files define is listed under
;;; `definition.resource`. Pages are listed as SUSHI lists them (`#:root`: the guide's directory):
;;; the file's `pages`, else the page files of input/pagecontent; groups are the file's `groups`.
;;; Menus and templates are the IG Publisher's and are not written.
;;;
;;; An ImplementationGuide here is a jsexpr with, when the file gives them:
;;;   id url version name title status experimental date publisher contact description jurisdiction
;;;   copyright packageId license fhirVersion
;;;   dependsOn   one per `dependencies` entry: id, uri, packageId, version
;;;   global      one per `global` type and profile
;;;   definition  resource — one per resource of the project: its reference, name, description and
;;;               whether it is an example (R4: exampleBoolean / exampleCanonical; R5: isExample and
;;;               profile); parameter — `parameters`, as the FHIR version writes them
;;; `status` is `draft` when the file gives none (a guide under development), `name` is made from
;;; the id when the file gives none (FHIR requires both).

(require (only-in fhir/core/r5/codes code:contact-point-system code:publication-status codes:publication-status)
         (only-in fhir/core/r4/codes code:guide-page-generation)
         (only-in fhir/core/r4/extensions ext:cqf-expansionParameters)
         (prefix-in r4: (only-in fhir/core/r4/codes codes:guide-parameter-code))
         (only-in fhir/kernel/extension-definition extension-definition-url)
         (only-in fhir/kernel/code-set code-set-codes)
         racket/contract racket/list racket/string racket/match racket/set
         (only-in fhir/diagnostic diagnostic diagnostic? loc)
         (only-in fhir/package read-package)
         (only-in fhir/suggest did-you-mean)
         (only-in "parser/ast.rkt" fsh-instance? fsh-instance-metadata)
         (only-in "compile.rkt" instance-id)
         "ig-config.rkt" "yaml.rkt")

(provide
 (contract-out
  ;; implementation-guide : ig-config resources -> jsexpr   `#:fhir-version` and `#:canonical` are
  ;; used where the file gives none
  [implementation-guide (->* (ig-config? (listof hash?))
                             (#:fhir-version (or/c string? #f) #:canonical (or/c string? #f) #:labels (hash/c string? list?)
                              #:root (or/c path-string? #f))
                             hash?)]
  ;; implementation-guide->config-text : ImplementationGuide -> string   the sushi-config.yaml that
  ;; states the guide (the compiler's inverse: compiling the text gives the guide's header,
  ;; dependencies, globals and parameters back; what it lists is derived, not written)
  [implementation-guide->config-text (-> hash? string?)]
  ;; instance-labels : entities -> (hash id -> (listof (cons title|#f description|#f)))   what FSH
  ;; Instances say of themselves (`Title:`, `Description:`), in document order under each id: the
  ;; name and description of an example in the guide, which the compiled resource has no element for
  [instance-labels (-> list? (hash/c string? list?))]
  ;; ig-diagnostics : text file -> diagnostics   `#:defined?` says whether a profile's canonical is
  ;; defined (default: every one is — undecidable without a context); `#:resource-types` are the
  ;; names `global` may constrain (default: any)
  [ig-diagnostics (->* (string? path-string?) (#:defined? (-> string? any/c) #:resource-types (or/c #f (listof string?)))
                       (listof diagnostic?))]
  ;; key-line : text key [#:under parent] -> (cons line column) | #f   where a top-level key, or a
  ;; key in the block under a top-level one, is written (1-based)
  [key-line (->* (string? string?) (#:under (or/c string? #f)) (or/c (cons/c exact-positive-integer? exact-positive-integer?) #f))]))

;; ---- reading the file's values -----------------------------------------------------------------
(define (str v) (and (string? v) (not (string=? v "")) v))
(define (strings v) (cond [(string? v) (list v)] [(list? v) (filter string? v)] [else '()]))
(define (drop-absent h) (for/hasheq ([(k v) (in-hash h)] #:unless (or (not v) (null? v) (eq? v 'absent))) (values k v)))

;; machine-name : string -> string   a name FHIR accepts (cnl-0): letters and digits, a capital first
(define (machine-name id)
  (define words (filter (lambda (w) (not (string=? w ""))) (regexp-split #rx"[^A-Za-z0-9]+" id)))
  (define joined (apply string-append (map (lambda (w) (string-append (string-upcase (substring w 0 1)) (substring w 1))) words)))
  (cond [(string=? joined "") "ImplementationGuide"]
        [(char-alphabetic? (string-ref joined 0)) joined]
        [else (string-append "IG" joined)]))

;; fsh-coding : string -> jsexpr   `system#code "display"`, as sushi-config writes a jurisdiction
(define (fsh-coding s)
  (match (regexp-match #px"^\\s*([^#\\s]*)#(\\S+)(?:\\s+\"(.*)\")?\\s*$" s)
    [(list _ system code display)
     (drop-absent (hasheq 'system (str system) 'code code 'display (str display)))]
    [_ (hasheq 'code s)]))

;; Each function below builds one element of the ImplementationGuide, and is named for it.

;; ---- contact -----------------------------------------------------------------------------------
;; contact : ig-config -> (listof ContactDetail)   the publisher's url and email, under its name
(define (contact c)
  (define publisher (match (yref (ig-config-yaml c) "publisher") [(? ymap? m) m] [(cons (? ymap? m) _) m] [_ #f]))
  (define telecom
    (for*/list ([system (in-list (list (code:contact-point-system "url") (code:contact-point-system "email")))]
                [value (in-value (and publisher (str (yref publisher system))))] #:when value)
      (hasheq 'system system 'value value)))
  (if (null? telecom) '() (list (drop-absent (hasheq 'name (ig-config-publisher c) 'telecom telecom)))))

;; ---- dependsOn ---------------------------------------------------------------------------------
;; package-canonical : tgz -> string|#f   the `canonical` of its package.json (read once per file)
(define canonicals (make-hash))
(define (package-canonical tgz)
  (hash-ref! canonicals tgz
             (lambda ()
               (with-handlers ([exn:fail? (lambda (_) #f)])
                 (define-values (manifest _rs _es) (read-package tgz #:select (lambda (_) #f)))
                 (and (hash? manifest) (str (hash-ref manifest 'canonical #f)))))))

;; depends-on-element : DependsOn -> jsexpr   the uri is the file's, else the dependency's own guide
;; when its package is at hand, else the registry's form for a package's guide (as SUSHI writes them)
(define (depends-on-element d)
  (define package (depends-on-package d))
  (define-values (found _missing) (dependency-packages (list (cons package (depends-on-version d)))))
  (define base (and (pair? found) (package-canonical (car found))))
  (hasheq 'id (or (depends-on-id d) (regexp-replace* #rx"[^A-Za-z0-9]" package "_"))
          'uri (or (depends-on-uri d)
                   (and base (format "~a/ImplementationGuide/~a" (regexp-replace #rx"/+$" base "") package))
                   (format "http://fhir.org/packages/~a/ImplementationGuide/~a" package package))
          'packageId package
          'version (depends-on-version d)))

;; ---- definition.resource -----------------------------------------------------------------------
;; A Label is (cons title|#f description|#f): what an FSH Instance says of itself.
(define no-label (cons #f #f))

;; instance-labels : entities -> (hash id -> (listof Label))   every instance has an entry, so the
;; k-th resource with an id is the k-th instance with it (several types may share an id: IPS's
;; eumfh-39-07-1 is an AllergyIntolerance, a Condition and a Procedure)
(define (instance-labels entities)
  (for/fold ([h (hash)]) ([e (in-list entities)] #:when (fsh-instance? e))
    (define meta (fsh-instance-metadata e))
    (define (field k) (let ([p (assq k meta)]) (and p (str (cdr p)))))
    (hash-update h (instance-id e) (lambda (l) (append l (list (cons (field 'title) (field 'description))))) '())))
;; made-by-instance? : resource -> boolean   not what a Profile, ValueSet or CodeSystem entity makes
(define (made-by-instance? r)
  (not (member (hash-ref r 'resourceType #f) '("StructureDefinition" "ValueSet" "CodeSystem"))))

;; resource-element : resource r5? Label (canonical -> boolean) -> jsexpr | #f
;; A resource with a `url` is a definition, named and described by itself. Any other is an example,
;; of the first profile it claims that THIS guide defines (SUSHI: an example of a dependency's
;; profile is an example, of no profile here), named and described as its FSH Instance says.
(define (resource-element r r5? label local-profile?)
  (define type (hash-ref r 'resourceType #f))
  (define id (hash-ref r 'id #f))
  (define definition? (string? (hash-ref r 'url #f)))
  (define profile
    (and (not definition?)
         (for/first ([p (in-list (hash-ref (let ([m (hash-ref r 'meta #f)]) (if (hash? m) m (hasheq))) 'profile '()))]
                     #:when (and (string? p) (local-profile? p)))
           p)))
  (and (string? type) (string? id) (not (equal? type "ImplementationGuide"))
       (let ([base (drop-absent
                    (hasheq 'reference (hasheq 'reference (string-append type "/" id))
                            'name (if definition?
                                      (or (str (hash-ref r 'title #f)) (str (hash-ref r 'name #f)) id)
                                      (or (car label) id))
                            'description (if definition? (str (hash-ref r 'description #f)) (cdr label))))])
         (cond [r5? (let ([h (hash-set base 'isExample (not definition?))]) (if profile (hash-set h 'profile (list profile)) h))]
               [definition? (hash-set base 'exampleBoolean #f)]
               [profile (hash-set base 'exampleCanonical profile)]
               [else (hash-set base 'exampleBoolean #t)]))))

;; resource-elements : resources labels r5? -> (listof jsexpr)   one per resource, each instance-made
;; resource taking the next label of its id
(define (resource-elements resources labels r5?)
  (define local (for/set ([r (in-list resources)]
                          #:when (equal? (hash-ref r 'resourceType #f) "StructureDefinition")
                          #:when (string? (hash-ref r 'url #f)))
                  (hash-ref r 'url)))
  (define (local-profile? p) (set-member? local (car (regexp-split #rx"[|]" p))))
  (define-values (elements _left)
    (for/fold ([elements '()] [left labels]) ([r (in-list resources)])
      (define id (hash-ref r 'id #f))
      (define mine (if (and (string? id) (made-by-instance? r)) (hash-ref left id '()) '()))
      (define element (resource-element r r5? (if (pair? mine) (car mine) no-label) local-profile?))
      (values (if element (cons element elements) elements)
              (if (pair? mine) (hash-set left id (cdr mine)) left))))
  (reverse elements))

;; ---- definition.parameter ----------------------------------------------------------------------
;; R4 binds `definition.parameter.code` to ten codes; any other is the tools' ig-parameter extension
;; on `definition`. R5's code is a Coding of the tools' code system.
(define r4-parameter-codes (code-set-codes r4:codes:guide-parameter-code))
(define ig-parameter-extension "http://hl7.org/fhir/tools/StructureDefinition/ig-parameter")
(define ig-parameter-system "http://hl7.org/fhir/tools/CodeSystem/ig-parameters")
;; parameters : ig-config -> (listof (cons code value))
(define (parameters c)
  (match (yref (ig-config-yaml c) "parameters")
    [(ymap es) (for*/list ([e (in-list es)] [v (in-list (strings (cdr e)))]) (cons (car e) v))]
    [_ '()]))

;; definition : ig-config resource-elements r5? -> jsexpr | #f   R4 requires a resource in a
;; definition: a guide that lists none has no definition yet
(define (definition c elements r5? [page #f] [groups '()])
  (define-values (bound unbound)
    (partition (lambda (p) (or r5? (member (car p) r4-parameter-codes))) (parameters c)))
  (and (or (pair? elements) (and r5? (pair? bound)))
       (drop-absent
        (hasheq 'grouping (for/list ([g (in-list groups)]) (drop-absent (hasheq 'id (group-id g) 'name (group-name g) 'description (group-description g))))
                'page page
                'extension (for/list ([p (in-list unbound)])
                             (hasheq 'url ig-parameter-extension
                                     'extension (list (hasheq 'url "code" 'valueString (car p))
                                                      (hasheq 'url "value" 'valueString (cdr p)))))
                'resource elements
                'parameter (for/list ([p (in-list bound)])
                             (hasheq 'code (if r5? (hasheq 'system ig-parameter-system 'code (car p)) (car p))
                                     'value (cdr p)))))))

;; ---- definition.page ---------------------------------------------------------------------------
;; A guide's pages, as SUSHI lists them: under a root page `toc.html` ("Table of Contents", made by
;; the IG Publisher), the file's `pages` (each key a page file; `title`, `extension` and
;; `modifierExtension` beside the pages under it), else the page files of input/pagecontent,
;; input/pages and input/resource-docs (`index` first, then by a numeric `N_` prefix, then by name;
;; a resource's own intro and notes are no pages). A page's title is the one given, else its name in
;; title case. A Markdown page is made from markdown, any other from html.

(define page-file-rx #px"[.](md|xml|html)$")
;; small words title case leaves in lower case but first (title-case, which SUSHI uses)
(define small-words '("a" "an" "and" "as" "at" "but" "by" "en" "for" "if" "in" "nor" "of" "on" "or" "per" "the" "to" "v" "v." "via" "vs" "vs."))

;; title-cased : string -> string   `Data-Types-Defined-in-this-Guide` -> "Data Types Defined in This Guide"
(define (title-cased name)
  (define words (filter (lambda (w) (not (string=? w ""))) (regexp-split #rx"[-_ ]+" name)))
  (string-join
   (for/list ([w (in-list words)] [i (in-naturals)])
     (if (and (> i 0) (member (string-downcase w) small-words))
         (string-downcase w)
         (string-append (string-upcase (substring w 0 1)) (substring w 1))))
   " "))

;; yaml->json : YamlValue -> jsexpr   an extension as the file writes it: a value key of a number or
;; boolean type read as one (the file's scalars are text)
(define (yaml->json v [key #f])
  (match v
    [(ymap es) (for/hasheq ([e (in-list es)]) (values (string->symbol (car e)) (yaml->json (cdr e) (car e))))]
    [(? list? l) (for/list ([x (in-list l)]) (yaml->json x key))]
    [(? string? x)
     (cond [(and key (member key '("valueInteger" "valuePositiveInt" "valueUnsignedInt" "valueDecimal")) (string->number x))
            => values]
           [(and key (equal? key "valueBoolean")) (equal? x "true")]
           [else x])]
    [x x]))

;; page-element : file title generation children extras r5? -> jsexpr
(define (page-element file title generation children extras r5?)
  (define html (regexp-replace page-file-rx file ".html"))
  (drop-absent
   (for/fold ([h (if r5?
                     (hasheq 'sourceUrl file 'name html 'title title 'generation generation 'page children)
                     (hasheq 'nameUrl html 'title title 'generation generation 'page children))])
             ([x (in-list extras)])
     (hash-set h (car x) (cdr x)))))

;; page-title : file -> string   a page's title when none is given: `index` is "Home"
(define (page-title file)
  (define name (regexp-replace page-file-rx file ""))
  (if (equal? name "index") "Home" (title-cased name)))

;; generation-of : file -> code
(define (generation-of file)
  (if (regexp-match? #rx"[.]md$" file) (code:guide-page-generation "markdown") (code:guide-page-generation "html")))

;; configured-pages : ymap r5? -> (listof jsexpr)   the file's `pages`, nested
(define (configured-pages m r5?)
  (for/list ([e (in-list (match m [(ymap es) es] [_ '()]))]
             #:when (regexp-match? page-file-rx (car e)))
    (define v (cdr e))
    (define file (car e))
    (page-element file
                  (or (str (yref v "title")) (page-title (regexp-replace #px"^[0-9]+_" file "")))
                  (or (str (yref v "generation")) (generation-of file))
                  (configured-pages v r5?)
                  (for*/list ([k (in-list '("extension" "modifierExtension"))]
                              [x (in-value (yref v k))] #:when x)
                    (cons (string->symbol k) (yaml->json x)))
                  r5?)))

;; found-pages : root r5? -> (listof jsexpr)   the page files of the guide's page folders
(define (found-pages root r5?)
  (define files
    (for*/list ([d (in-list '("pagecontent" "pages" "resource-docs"))]
                [dir (in-value (build-path root "input" d))] #:when (directory-exists? dir)
                [f (in-list (directory-list dir))]
                [n (in-value (path->string f))]
                #:when (and (file-exists? (build-path dir f)) (regexp-match? page-file-rx n)
                            (not (regexp-match? #px"-(intro|notes|search|summary)[.][a-z]+$" n))))
      n))
  (define (key n)
    (define m (regexp-match #px"^([0-9]+)_(.*)$" n))
    (list (if (regexp-match? #px"^(?:[0-9]+_)?index[.]" n) 0 1)
          (if m (string->number (cadr m)) +inf.0)
          (string-downcase (if m (caddr m) n))))
  (for/list ([n (in-list (sort (remove-duplicates files)
                               (lambda (a b)
                                 (let loop ([x (key a)] [y (key b)])
                                   (cond [(null? x) #f]
                                         [(equal? (car x) (car y)) (loop (cdr x) (cdr y))]
                                         [(string? (car x)) (string<? (car x) (car y))]
                                         [else (< (car x) (car y))])))))])
    (define bare (regexp-replace #px"^[0-9]+_" n ""))
    (page-element bare (page-title bare) (generation-of n) '() '() r5?)))

;; guide-pages : ig-config root r5? -> jsexpr   the root page and the guide's under it
(define (guide-pages c root r5?)
  (define m (yref (ig-config-yaml c) "pages"))
  (define children (if (ymap? m) (configured-pages m r5?) (found-pages root r5?)))
  (page-element "toc.html" "Table of Contents" (code:guide-page-generation "html") children '() r5?))

;; ---- definition.grouping ------------------------------------------------------------------------
;; A Group is (group id name description members): the file's `groups`, each member a resource as
;; the file names it (`Type/id`, an id or a name).
(struct group (id name description members))

;; config-groups : ig-config -> (listof Group)
(define (config-groups c)
  (match (yref (ig-config-yaml c) "groups")
    [(ymap es) (for/list ([e (in-list es)])
                 (group (car e) (or (str (yref (cdr e) "name")) (car e)) (str (yref (cdr e) "description"))
                        (strings (yref (cdr e) "resources"))))]
    [_ '()]))

;; grouped-elements : elements groups resources -> elements   each listed resource's groupingId
(define (grouped-elements elements groups resources)
  (define (names-of ref)
    (define r (findf (lambda (r) (equal? (format "~a/~a" (hash-ref r 'resourceType #f) (hash-ref r 'id #f)) ref)) resources))
    (filter string? (list ref (and r (hash-ref r 'id #f)) (and r (hash-ref r 'name #f)))))
  (for/list ([e (in-list elements)])
    (define ref (hash-ref (hash-ref e 'reference) 'reference))
    (define g (for/first ([g (in-list groups)] #:when (for/or ([n (in-list (names-of ref))]) (member n (group-members g)))) g))
    (if g (hash-set e 'groupingId (group-id g)) e)))

;; ---- the guide ---------------------------------------------------------------------------------
;; expansion-parameters : ig-config resources -> Parameters | #f   the guide's pinned versions: the
;; Parameters resource the file names (ig-config-expansion-parameters) among the project's
(define expansion-parameters-extension (extension-definition-url ext:cqf-expansionParameters))
(define (expansion-parameters c resources)
  (define id (ig-config-expansion-parameters c))
  (and id (findf (lambda (r) (and (equal? (hash-ref r 'resourceType #f) "Parameters") (equal? (hash-ref r 'id #f) id))) resources)))

(define (implementation-guide c resources #:fhir-version [fhir-version* #f] #:canonical [canonical* #f] #:labels [labels (hash)]
                              #:root [root #f])
  (define y (ig-config-yaml c))
  ;; the pins travel with the guide: contained, and named by CRMI's extension (CRMIImplementationGuide)
  (define pins (expansion-parameters c resources))
  (define (given k) (str (yref y k)))
  (define versions (let ([vs (ig-config-fhir-versions c)]) (if (pair? vs) vs (list (or fhir-version* "4.0.1")))))
  (define r5? (not (regexp-match? #rx"^4[.]" (car versions))))
  (define canonical (regexp-replace #rx"/+$" (or (ig-config-canonical c) canonical* "http://example.org") ""))
  (define id (or (given "id") (given "packageId") "ig"))
  (drop-absent
   (hasheq 'resourceType "ImplementationGuide"
           'id id
           'contained (if pins (list (hash-remove (hash-remove pins 'meta) 'text)) '())
           'extension (if pins
                          (list (hasheq 'url expansion-parameters-extension
                                        'valueReference (hasheq 'reference (string-append "#" (hash-ref pins 'id)))))
                          '())
           'url (or (given "url") (format "~a/ImplementationGuide/~a" canonical id))
           'version (ig-config-version c)
           'name (or (ig-config-name c) (machine-name id))
           'title (ig-config-title c)
           'status (or (ig-config-status c) (code:publication-status "draft"))
           'experimental (if (eq? (ig-config-experimental c) #t) #t 'absent)
           'date (given "date")
           'publisher (ig-config-publisher c)
           'contact (contact c)
           'description (ig-config-description c)
           'jurisdiction (for/list ([j (in-list (strings (yref y "jurisdiction")))]) (hasheq 'coding (list (fsh-coding j))))
           'copyright (given "copyright")
           'packageId (or (given "packageId") id)
           'license (ig-config-license c)
           'fhirVersion versions
           'dependsOn (map depends-on-element (ig-config-depends-on c))
           'global (for/list ([g (in-list (ig-config-globals c))]) (hasheq 'type (car g) 'profile (cdr g)))
           'definition (let ([groups (config-groups c)])
                         (definition c (grouped-elements (resource-elements resources labels r5?) groups resources)
                                     r5? (and root (guide-pages c root r5?)) groups)))))

;; ---- back to the file ---------------------------------------------------------------------------
;; A stored ImplementationGuide is handed back as the text that states it, to edit: SUSHI's keys in
;; the order its documentation lists them. `definition.resource` is not written — the guide lists
;; what the project's files define, whatever they are when it is compiled again.

;; A YamlOut is a string | (listof string) | (listof (cons key YamlOut)): a scalar, a list of
;; scalars, a mapping in order. #f and the empty list are nothing to write.

;; yaml-scalar : string -> string   plain when yaml.rkt reads it back as the same text, else quoted
(define (yaml-scalar s)
  (if (and (regexp-match? #px"^[A-Za-z0-9_./][^\n\r\t]*$" s)
           (not (regexp-match? #px": | #|:$|\\s$" s))
           (not (member s '("null" "Null" "NULL"))))
      s
      (string-append "\""
                     (regexp-replace* #px"[\\\\\"\n\r\t]" s
                                      (lambda (c) (match c ["\\" "\\\\"] ["\"" "\\\""] ["\n" "\\n"] ["\r" "\\r"] ["\t" "\\t"])))
                     "\"")))

;; block-text? : string -> boolean   several lines a `|-` block scalar gives back exactly
(define (block-text? s)
  (define lines (string-split s "\n" #:trim? #f))
  (and (pair? (cdr lines))
       (not (regexp-match? #px"[\r\t]" s))
       (not (string=? (car lines) "")) (not (string=? (last lines) ""))
       (not (regexp-match? #px"^\\s" (car lines)))
       (for/and ([l (in-list lines)]) (or (string=? l "") (not (regexp-match? #px"^\\s*$|\\s$" l))))))

;; yaml-lines : key YamlOut indent -> (listof string)
(define (yaml-lines key v [indent ""])
  (define k (string-append indent (yaml-scalar key) ":"))
  (match v
    [(or #f '()) '()]
    [(? string? s)
     (if (block-text? s)
         (cons (string-append k " |-")
               (for/list ([l (in-list (string-split s "\n" #:trim? #f))]) (if (string=? l "") "" (string-append indent "  " l))))
         (list (string-append k " " (yaml-scalar s))))]
    [(list (? string? items) ...)
     (cons k (for/list ([i (in-list items)]) (string-append indent "  - " (yaml-scalar i))))]
    [(list (cons (? string? keys) values) ...)
     (define inner (append* (for/list ([key (in-list keys)] [value (in-list values)]) (yaml-lines key value (string-append indent "  ")))))
     (if (null? inner) '() (cons k inner))]))

;; one-or-list : (listof string) -> YamlOut   a single value as a scalar, as the file is written
(define (one-or-list l) (if (and (pair? l) (null? (cdr l))) (car l) l))
;; grouped : (listof (cons key string)) -> (listof (cons key YamlOut))   repeated keys as one list,
;; at the key's first place (`global` of one type, a parameter given several times)
(define (grouped pairs)
  (for/list ([key (in-list (remove-duplicates (map car pairs)))])
    (cons key (one-or-list (for/list ([p (in-list pairs)] #:when (equal? (car p) key)) (cdr p))))))

;; coding-text : CodeableConcept -> string | #f   `system#code "display"`, as fsh-coding reads it
(define (coding-text cc)
  (match (hash-ref cc 'coding '())
    [(cons (? hash? c) _)
     (and (str (hash-ref c 'code #f))
          (string-append (or (str (hash-ref c 'system #f)) "") "#" (hash-ref c 'code)
                         (let ([d (str (hash-ref c 'display #f))]) (if d (format " \"~a\"" d) ""))))]
    [_ #f]))

;; dependency-out : dependsOn -> (cons package YamlOut) | #f   `package: version` when that compiles
;; back to this entry, else the id and uri it states as well; an entry naming no package or version
;; has no line in the file
(define (dependency-out d)
  (define package (str (hash-ref d 'packageId #f)))
  (define version (str (hash-ref d 'version #f)))
  (and package version
       (let* ([default (depends-on-element (depends-on package version #f #f))]
              [stated (lambda (k) (let ([v (str (hash-ref d k #f))]) (and v (not (equal? v (hash-ref default k))) v)))]
              [id (stated 'id)] [uri (stated 'uri)])
         (cons package (if (or id uri) (list (cons "id" id) (cons "uri" uri) (cons "version" version)) version)))))

;; parameters-out : definition -> (listof (cons code value))   the tools' parameters (the
;; ig-parameter extensions), then FHIR's own (R4: a code; R5: a Coding), each once
(define (parameters-out definition)
  ;; the code is a string as SUSHI writes it and a code as the IG Publisher writes it again: one entry
  (define (sub e url) (for/first ([x (in-list (hash-ref e 'extension '()))] #:when (equal? (hash-ref x 'url #f) url))
                        (or (str (hash-ref x 'valueString #f)) (str (hash-ref x 'valueCode #f)))))
  (remove-duplicates
   (append (for*/list ([e (in-list (hash-ref definition 'extension '()))]
                      #:when (equal? (hash-ref e 'url #f) ig-parameter-extension)
                      [code (in-value (sub e "code"))] [value (in-value (sub e "value"))] #:when (and code value))
            (cons code value))
          (for*/list ([p (in-list (hash-ref definition 'parameter '()))]
                      [code (in-value (match (hash-ref p 'code #f) [(? string? c) c] [(? hash? c) (str (hash-ref c 'code #f))] [_ #f]))]
                      [value (in-value (str (hash-ref p 'value #f)))] #:when (and code value))
            (cons code value)))))

(define (implementation-guide->config-text ig)
  (define (get k) (str (hash-ref ig k #f)))
  (define id (or (get 'id) (get 'packageId) "ig"))
  (define url (get 'url))
  ;; the canonical base the url was made from; a url of another shape is stated as it is
  (define canonical (and url (match (regexp-match #rx"^(.*)/ImplementationGuide/[^/]*$" url) [(list _ base) base] [_ #f])))
  (define derived? (and canonical (equal? url (format "~a/ImplementationGuide/~a" canonical id))))
  (define telecom (match (hash-ref ig 'contact '()) [(cons (? hash? c) _) (hash-ref c 'telecom '())] [_ '()]))
  (define (reached-by system) (for/first ([t (in-list telecom)] #:when (equal? (hash-ref t 'system #f) system)) (str (hash-ref t 'value #f))))
  (define publisher
    (if (or (reached-by (code:contact-point-system "url")) (reached-by (code:contact-point-system "email")))
        (list (cons "name" (get 'publisher)) (cons "url" (reached-by (code:contact-point-system "url"))) (cons "email" (reached-by (code:contact-point-system "email"))))
        (get 'publisher)))
  (define definition (let ([d (hash-ref ig 'definition #f)]) (if (hash? d) d (hasheq))))
  (define entries
    (list (cons "id" id)
          (cons "canonical" canonical)
          (cons "url" (and (not derived?) url))
          (cons "packageId" (let ([p (get 'packageId)]) (and p (not (equal? p id)) p)))
          (cons "name" (get 'name))
          (cons "title" (get 'title))
          (cons "description" (get 'description))
          (cons "status" (get 'status))
          (cons "version" (get 'version))
          (cons "fhirVersion" (one-or-list (strings (hash-ref ig 'fhirVersion '()))))
          (cons "experimental" (and (eq? (hash-ref ig 'experimental #f) #t) "true"))
          (cons "date" (get 'date))
          (cons "publisher" publisher)
          (cons "license" (get 'license))
          (cons "copyright" (get 'copyright))
          (cons "jurisdiction" (one-or-list (filter-map coding-text (filter hash? (hash-ref ig 'jurisdiction '())))))
          (cons "dependencies" (filter-map dependency-out (filter hash? (hash-ref ig 'dependsOn '()))))
          (cons "global" (grouped (for*/list ([g (in-list (hash-ref ig 'global '()))]
                                              [type (in-value (str (hash-ref g 'type #f)))] [profile (in-value (str (hash-ref g 'profile #f)))]
                                              #:when (and type profile))
                                    (cons type profile))))
          (cons "parameters" (grouped (parameters-out definition)))))
  (string-append (string-join (append* (for/list ([e (in-list entries)]) (yaml-lines (car e) (cdr e)))) "\n") "\n"))

;; ---- problems ----------------------------------------------------------------------------------
;; key-line : text key [#:under parent] -> (cons line column) | #f
(define (key-line text key #:under [parent #f])
  (define lines (regexp-split #rx"\r?\n" text))
  (define (key-rx indent) (pregexp (string-append "^(" indent ")(?:-\\s+)?[\"']?" (regexp-quote key) "[\"']?\\s*:")))
  (define (find rx from to)
    (for/first ([l (in-list lines)] [n (in-naturals 1)]
                #:when (and (>= n from) (< n to))
                #:when (regexp-match? rx l))
      (cons n (add1 (string-length (cadr (regexp-match rx l)))))))
  (cond
    [(not parent) (find (key-rx "") 1 +inf.0)]
    [else
     (define top (find (key-rx "") 1 +inf.0))
     (define start (let ([p (key-line text parent)]) (and p (car p))))
     (define end (and start
                      (or (for/first ([l (in-list lines)] [n (in-naturals 1)]
                                      #:when (and (> n start) (regexp-match? #px"^[^\\s#]" l)))
                            n)
                          +inf.0)))
     (and start (find (key-rx "\\s+") (add1 start) end))]))

(define (ig-diagnostics text file #:defined? [defined? (lambda (_) #t)] #:resource-types [resource-types #f])
  (define source (if (path? file) (path->string file) file))
  (define (problem severity message at) (diagnostic 'ig 'check severity message (loc source (and at (car at)) (and at (cdr at)) #f #f)))
  (define c (with-handlers ([exn:fail:yaml? (lambda (e) e)]) (parse-ig-config text)))
  (cond
    [(exn? c)
     (list (diagnostic 'ig 'parse 'error (regexp-replace #rx"^sushi-config[.]yaml:[0-9]+: " (exn-message c) "")
                       (loc source (exn:fail:yaml-line c) 1 #f #f)))]
    [else
     (define y (ig-config-yaml c))
     (define top (cons 1 1))
     (append
      (if (or (str (yref y "id")) (str (yref y "packageId"))) '()
          (list (problem 'error "an implementation guide has an `id`: its package id, as in `id: example.clinic`" top)))
      (if (ig-config-canonical c) '()
          (list (problem 'error "an implementation guide has a `canonical`: the base of the urls it defines, as in `canonical: http://example.org/clinic`" top)))
      (if (ig-config-version c) '()
          (list (problem 'warning "no `version`: every artifact has one (`version: 0.1.0`)" top)))
      (if (ig-config-fhir-version c) '()
          (list (problem 'warning "no `fhirVersion`: 4.0.1 is used" top)))
      (let ([s (ig-config-status c)])
        (if (or (not s) (member s (code-set-codes codes:publication-status))) '()
            (list (problem 'error (format "status `~a` is not draft, active, retired or unknown~a" s
                                          (did-you-mean s (code-set-codes codes:publication-status)))
                           (key-line text "status")))))
      ;; a dependency no package at hand provides: what it defines will not resolve
      (let-values ([(_found missing) (dependency-packages (ig-config-dependencies c))])
        (for/list ([m (in-list missing)])
          (problem 'warning
                   (format "package ~a ~a is not at hand: what it defines will not resolve (put ~a-~a.tgz in fhir-spec or on FHIR_PACKAGE_PATH)"
                           (car m) (cdr m) (car m) (cdr m))
                   (or (key-line text (car m) #:under "dependencies") (key-line text "dependencies")))))
      (for*/list ([g (in-list (ig-config-globals c))]
                  [p (in-value
                      (cond [(and resource-types (not (member (car g) resource-types)))
                             (problem 'error (format "global: `~a` is not a resource type~a" (car g) (did-you-mean (car g) resource-types))
                                      (or (key-line text (car g) #:under "global") (key-line text "global")))]
                            [(not (defined? (cdr g)))
                             (problem 'error (format "global: nothing defines the profile ~a that every ~a is held to" (cdr g) (car g))
                                      (or (key-line text (car g) #:under "global") (key-line text "global")))]
                            [else #f]))]
                  #:when p)
        p))]))

(module+ test
  (require rackunit racket/file (only-in fhir/diagnostic diagnostic-message diagnostic-severity diagnostic-loc loc-line loc-column))
  ;; pages, as SUSHI lists them (held to SUSHI 3's own on IPS 2.0.1, whose pages it finds, and on Da
  ;; Vinci CRD, whose file lists them): from the page folders, `index` first and titled Home, a
  ;; numbered page by its number, the rest by name in any case, a resource's intro and notes left out
  (define (page-tree p) (cons (list (hash-ref p 'nameUrl) (hash-ref p 'title) (hash-ref p 'generation))
                              (map page-tree (hash-ref p 'page '()))))
  (define root (make-temporary-directory))
  (make-directory* (build-path root "input" "pagecontent"))
  (for ([f '("zeta.md" "Alpha-and-the-Beta.md" "index.md" "2_second.md" "1_first.xml" "Patient-intro.md")])
    (call-with-output-file (build-path root "input" "pagecontent" f) (lambda (o) (display "x" o))))
  (define found (implementation-guide (parse-ig-config "id: x\ncanonical: http://x\n")
                                      (list (hasheq 'resourceType "Patient" 'id "p")) #:root root))
  (check-equal? (page-tree (hash-ref (hash-ref found 'definition) 'page))
                '(("toc.html" "Table of Contents" "html")
                  (("index.html" "Home" "markdown")) (("first.html" "First" "html")) (("second.html" "Second" "markdown"))
                  (("Alpha-and-the-Beta.html" "Alpha and the Beta" "markdown")) (("zeta.html" "Zeta" "markdown"))))
  ;; the file's pages, nested, with their extensions; its groups, and the resources they hold
  (define listed
    (implementation-guide
     (parse-ig-config (string-append "id: x\ncanonical: http://x\npages:\n  index.md:\n    title: Start\n  a.md:\n"
                                     "    extension:\n      - url: http://e\n        valueInteger: 4\n    b.html:\n      title: Inner\n"
                                     "groups:\n  g1:\n    name: Group one\n    resources:\n      - Patient/p\n"))
     (list (hasheq 'resourceType "Patient" 'id "p") (hasheq 'resourceType "Patient" 'id "q")) #:root root))
  (define page (hash-ref (hash-ref listed 'definition) 'page))
  (check-equal? (page-tree page)
                '(("toc.html" "Table of Contents" "html") (("index.html" "Start" "markdown"))
                  (("a.html" "A" "markdown") (("b.html" "Inner" "html")))))
  (check-equal? (hash-ref (cadr (hash-ref page 'page)) 'extension) (list (hasheq 'url "http://e" 'valueInteger 4)))
  (check-equal? (hash-ref (hash-ref listed 'definition) 'grouping) (list (hasheq 'id "g1" 'name "Group one")))
  (check-equal? (map (lambda (r) (hash-ref r 'groupingId #f)) (hash-ref (hash-ref listed 'definition) 'resource)) '("g1" #f))
  (delete-directory/files root)
  (define text
    (string-append "id: example.clinic\ncanonical: http://example.org/clinic\nname: ClinicGuide\ntitle: Clinic\n"
                   "status: draft\nversion: 0.2.0\nfhirVersion: 4.0.1\nlicense: CC0-1.0\n"
                   "publisher:\n  name: Example Clinic\n  url: http://example.org\n"
                   "jurisdiction: urn:iso:std:iso:3166#US \"United States of America\"\n"
                   "dependencies:\n  hl7.fhir.us.core: 6.1.0\n  no.such.package:\n    version: 1.0.0\n    uri: http://nowhere.example/ImplementationGuide/x\n"
                   "global:\n  Observation: http://example.org/clinic/StructureDefinition/lab\n"
                   "parameters:\n  path-resource: input/extra\n  pin-canonicals: pin-all\n"))
  (define resources
    (list (hasheq 'resourceType "StructureDefinition" 'id "lab" 'url "http://example.org/clinic/StructureDefinition/lab"
                  'name "Lab" 'title "A lab result" 'description "A laboratory result.")
          (hasheq 'resourceType "Observation" 'id "a1c-1" 'meta (hasheq 'profile '("http://example.org/clinic/StructureDefinition/lab")))
          (hasheq 'resourceType "Patient" 'id "ann" 'name (list (hasheq 'family "Lee")))
          (hasheq 'resourceType "Basic")))
  (define ig (implementation-guide (parse-ig-config text) resources))
  (check-equal? (hash-ref ig 'url) "http://example.org/clinic/ImplementationGuide/example.clinic")
  (check-equal? (hash-ref ig 'packageId) "example.clinic")
  (check-equal? (hash-ref ig 'fhirVersion) '("4.0.1"))
  (check-equal? (hash-ref ig 'publisher) "Example Clinic")
  (check-equal? (hash-ref ig 'contact) (list (hasheq 'name "Example Clinic" 'telecom (list (hasheq 'system "url" 'value "http://example.org")))))
  (check-equal? (hash-ref ig 'jurisdiction)
                (list (hasheq 'coding (list (hasheq 'system "urn:iso:std:iso:3166" 'code "US" 'display "United States of America")))))
  (check-equal? (hash-ref ig 'global) (list (hasheq 'type "Observation" 'profile "http://example.org/clinic/StructureDefinition/lab")))
  ;; a dependency: its own guide's url when the package is at hand, the file's uri when it gives one
  (check-equal? (map (lambda (d) (hash-ref d 'packageId)) (hash-ref ig 'dependsOn)) '("hl7.fhir.us.core" "no.such.package"))
  (check-equal? (hash-ref (cadr (hash-ref ig 'dependsOn)) 'uri) "http://nowhere.example/ImplementationGuide/x")
  (check-equal? (hash-ref (cadr (hash-ref ig 'dependsOn)) 'id) "no_such_package")
  ;; the resources: a definition, an example of a profile, an example; a name is always a string
  (check-equal? (hash-ref (hash-ref ig 'definition) 'resource)
                (list (hasheq 'reference (hasheq 'reference "StructureDefinition/lab") 'name "A lab result"
                              'description "A laboratory result." 'exampleBoolean #f)
                      (hasheq 'reference (hasheq 'reference "Observation/a1c-1") 'name "a1c-1"
                              'exampleCanonical "http://example.org/clinic/StructureDefinition/lab")
                      (hasheq 'reference (hasheq 'reference "Patient/ann") 'name "ann" 'exampleBoolean #t)))
  ;; R4 parameters: a code FHIR binds, and one it does not (the tools' extension)
  (check-equal? (hash-ref (hash-ref ig 'definition) 'parameter) (list (hasheq 'code "path-resource" 'value "input/extra")))
  (check-equal? (hash-ref (car (hash-ref (hash-ref ig 'definition) 'extension)) 'url) ig-parameter-extension)
  ;; R5 writes examples and parameters its own way; no status, no name: draft, a name from the id
  (define ig5 (implementation-guide (parse-ig-config "id: my-guide.x\ncanonical: http://x\nfhirVersion: 5.0.0\nparameters:\n  pin-canonicals: pin-all\n")
                                    resources))
  (check-equal? (hash-ref ig5 'status) "draft")
  (check-equal? (hash-ref ig5 'name) "MyGuideX")
  (check-equal? (map (lambda (e) (hash-ref e 'isExample)) (hash-ref (hash-ref ig5 'definition) 'resource)) '(#f #t #t))
  (check-equal? (hash-ref (cadr (hash-ref (hash-ref ig5 'definition) 'resource)) 'profile) '("http://example.org/clinic/StructureDefinition/lab"))
  (check-equal? (hash-ref (car (hash-ref (hash-ref ig5 'definition) 'parameter)) 'code) (hasheq 'system ig-parameter-system 'code "pin-canonicals"))
  ;; an R4 guide that lists nothing has no definition (FHIR requires a resource in one)
  (check-false (hash-ref (implementation-guide (parse-ig-config "id: a\ncanonical: http://x\n") '()) 'definition #f))
  ;; where keys are
  (check-equal? (key-line text "status") '(5 . 1))
  (check-equal? (key-line text "no.such.package" #:under "dependencies") '(15 . 3))
  (check-equal? (key-line text "Observation" #:under "global") '(19 . 3))
  (check-false (key-line text "nope"))
  ;; problems, each at its line
  (define (lines ds) (for/list ([d (in-list ds)]) (list (diagnostic-severity d) (loc-line (diagnostic-loc d)) (diagnostic-message d))))
  (define ds (lines (ig-diagnostics text "sushi-config.yaml" #:defined? (lambda (u) #f) #:resource-types '("Observation" "Patient"))))
  (check-equal? (map car ds) '(warning error))
  (check-equal? (map cadr ds) '(15 19))
  (check-regexp-match #rx"package no.such.package 1.0.0 is not at hand" (caddr (car ds)))
  (check-regexp-match #rx"nothing defines the profile http://example.org/clinic/StructureDefinition/lab that every Observation is held to" (caddr (cadr ds)))
  (define bad (lines (ig-diagnostics "name: X\nstatus: actve\nglobal:\n  Observaton: http://x/p\n" "sushi-config.yaml" #:resource-types '("Observation" "Patient"))))
  (check-equal? (map car bad) '(error error warning warning error error))
  (check-regexp-match #rx"has an `id`" (caddr (car bad)))
  (check-regexp-match #rx"status `actve` is not draft, active, retired or unknown \\(did you mean `active`\\?\\)" (caddr (list-ref bad 4)))
  (check-equal? (cadr (list-ref bad 4)) 2)
  (check-regexp-match #rx"`Observaton` is not a resource type \\(did you mean `Observation`\\?\\)" (caddr (list-ref bad 5)))
  (check-equal? (cadr (list-ref bad 5)) 4)
  ;; what is not YAML is one problem at its line
  (define broken (ig-diagnostics "id: a\nx: &anchor y\n" "sushi-config.yaml"))
  (check-equal? (length broken) 1)
  (check-equal? (loc-line (diagnostic-loc (car broken))) 2)
  (check-equal? (machine-name "hl7.fhir.uv.ips") "Hl7FhirUvIps")
  (check-equal? (machine-name "9lives") "IG9lives"))
