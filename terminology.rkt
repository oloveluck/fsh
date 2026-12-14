#lang racket/base
;;; terminology.rkt — ValueSet / CodeSystem -> compose / concept.
(require (only-in fhir/core/r5/codes code:publication-status code:filter-operator code:codesystem-content-mode)
         racket/match racket/string racket/list
         racket/contract
         "parser/ast.rkt"
         (only-in fhir/serialize/jsexpr-util drop-false)
         "context.rkt"
         "caret-apply.rkt")
(provide
 (contract-out
  [compile-valueset (-> fsh-valueset? hash? hash?)]
  [compile-codesystem (-> fsh-codesystem? hash? hash?)]))
;; ---- ValueSet / CodeSystem -----------------------------------------------------------------
(define (compile-valueset e aliases)
  (define meta (fsh-valueset-metadata e))
  (define id (or (assoc-ref meta 'id) (fsh-valueset-name e)))
  (define-values (incl excl)
    (for/fold ([incl '()] [excl '()]) ([r (in-list (fsh-valueset-rules e))])
      (match r
        [(vs-component include? body)
         (define comp (vs-body->jsexpr body aliases))
         (if include? (values (cons comp incl) excl) (values incl (cons comp excl)))]
        [_ (values incl excl)])))
  ;; a compose of excludes alone selects nothing to exclude from (SUSHI: "must contain at least one
  ;; inclusion rule or be empty")
  (when (and (null? incl) (pair? excl))
    (raise (exn:fail (format "value set ~a excludes codes but includes none: a value set without an include holds nothing to exclude from"
                             (fsh-valueset-name e))
                     (current-continuation-marks))))
  (apply-vs-concept-carets
   (apply-carets
   (drop-false
    (hasheq 'resourceType "ValueSet" 'id id
            'url (string-append (canonical-base) "/ValueSet/" id)
            'version (fsh-config-version) 'name (fsh-valueset-name e) 'status (or (fsh-config-status) (code:publication-status "active"))
            'title (assoc-ref meta 'title) 'description (assoc-ref meta 'description)
            ;; no compose for a value set that includes and excludes nothing (it was `{}`)
            'compose (and (or (pair? incl) (pair? excl))
                          (drop-false (hasheq 'include (and (pair? incl) (merge-concept-components (reverse incl)))
                                              'exclude (and (pair? excl) (merge-concept-components (reverse excl))))))))
   (fsh-valueset-rules e))
   (fsh-valueset-rules e) aliases))
;; apply-vs-concept-carets : ValueSet rules aliases -> ValueSet   a caret on a concept the value set
;; lists (`* ZOO#hippo ^designation.value = "hipopótamo"`) sets that concept of the compose (they
;; were dropped); a concept the compose does not list is an error (SUSHI: "Could not find concept")
(define (apply-vs-concept-carets vs rules aliases)
  (for/fold ([vs vs]) ([r (in-list rules)] #:when (and (rule-code-caret? r) (pair? (rule-code-caret-codes r))))
    (define-values (sys code) (split-code (strip# (car (rule-code-caret-codes r)))))
    (define system (and sys (let ([a (resolve-alias sys aliases)]) (or ((current-local-canonical) a) (external-canonical "CodeSystem" a) a))))
    (define (matches? comp c)
      (and (equal? (hash-ref c 'code #f) code) (or (not system) (equal? (hash-ref comp 'system #f) system))))
    (define compose (hash-ref vs 'compose (hasheq)))
    (define found? (for*/or ([part (in-list '(include exclude))] [comp (in-list (hash-ref compose part '()))]
                             [c (in-list (hash-ref comp 'concept '()))])
                     (matches? comp c)))
    (unless found?
      (raise (exn:fail (format "concept `~a` is not listed by value set ~a: a caret rule on a concept needs the concept included or excluded first"
                               (car (rule-code-caret-codes r)) (hash-ref vs 'name ""))
                       (current-continuation-marks))))
    (hash-set vs 'compose
              (for/hasheq ([(part comps) (in-hash compose)])
                (values part
                        (if (list? comps)
                            (for/list ([comp (in-list comps)])
                              (if (hash-has-key? comp 'concept)
                                  (hash-set comp 'concept
                                            (for/list ([c (in-list (hash-ref comp 'concept))])
                                              (if (matches? comp c)
                                                  (typed-caret-set c (rule-code-caret-caret-path r) (rule-code-caret-value r)
                                                                   'ValueSetComposeIncludeConcept (make-hash))
                                                  c)))
                                  comp))
                            comps))))))
;; merge-concept-components : (listof component) -> (listof component)
;; SUSHI adds an enumerated concept to the existing component for the same system+version (one
;; that enumerates concepts and has no filter / valueSet); components keep first-seen order.
(define (merge-concept-components comps)
  (define (key c) (and (hash-has-key? c 'concept) (not (hash-has-key? c 'filter)) (not (hash-has-key? c 'valueSet))
                       (list (hash-ref c 'system #f) (hash-ref c 'version #f))))
  (for/fold ([out '()] #:result (reverse out)) ([c (in-list comps)])
    (define k (key c))
    (define existing (and k (findf (lambda (o) (equal? (key o) k)) out)))
    (if existing
        (map (lambda (o) (if (eq? o existing) (hash-set o 'concept (append (hash-ref o 'concept) (hash-ref c 'concept))) o)) out)
        (cons c out))))
;; vs-body->jsexpr : vsComponent body datum -> ValueSet.compose.include|exclude component
;;   `from system X[|ver]`  -> system (+ version);  `from valueset A and B` -> valueSet [A B]
;;   `where p op v and …`    -> filter [{property op value}];  enumerated codes -> concept [{code display}]
;; Names resolve through Aliases, then through this document's own ValueSet/CodeSystem entities
;; (name or id -> canonical URL), as SUSHI does.
(define (vs-body->jsexpr body aliases)
  (define tree (cons 'root body))
  (define (canon n [kind "CodeSystem"])
    (let ([r (resolve-alias n aliases)]) (or ((current-local-canonical) r) (external-canonical kind r) r)))
  (define (split-version u) (match (regexp-match #px"^([^|]*)[|](.*)$" u) [(list _ a v) (values a v)] [#f (values u #f)]))
  (define from-system
    (for/or ([n (in-list (find-nodes tree 'vsFromSystem))])
      (for/or ([x (in-list (cdr n))]) (and (pair? x) (eq? (car x) 'name) (canon (cadr x))))))
  (define value-sets
    (for*/list ([n (in-list (find-nodes tree 'vsFromValueset))]
                [x (in-list (cdr n))] #:when (and (pair? x) (eq? (car x) 'name)))
      (canon (cadr x) "ValueSet")))
  (define filters
    (for/list ([d (in-list (find-nodes tree 'vsFilterDefinition))])
      (match-define (list _ (list 'name prop) (list 'vsFilterOperator op) val ...) d)
      ;; FHIR's FilterOperator code is spelled `descendent-of`; FSH accepts `descendant-of` for it
      (drop-false (hasheq 'property prop 'op (if (equal? op "descendant-of") (code:filter-operator "descendent-of") op)
                          'value (and (pair? val) (filter-value (car val)))))))
  (define codes (find-nodes (cons 'root (find-nodes tree 'vsConceptComponent)) 'code))
  (define split (for/list ([c (in-list codes)]) (call-with-values (lambda () (split-code (code-text* (cadr c)))) cons)))
  (define sys+ver (or from-system (and (pair? split) (car (car split)) (canon (car (car split))))))
  (define-values (sys ver) (if sys+ver (split-version sys+ver) (values #f #f)))
  ;; a system and a value set are named by a URI: an alias or the name of a definition of this
  ;; project or its packages resolved to one, or a url written out (SUSHI: "is not a valid URI").
  ;; `* ZOO#bear` with nothing named ZOO was written as the system "ZOO".
  (define (uri! what u)
    (unless (regexp-match? #rx":" u)
      (raise (exn:fail (format "`~a` is no ~a: it is not an alias, nor the name of a ~a of this project or its packages, nor a url"
                               u (if (equal? what "ValueSet") "value set" "code system") what)
                       (current-continuation-marks)))))
  (when sys (uri! "CodeSystem" sys))
  (for ([v (in-list value-sets)]) (uri! "ValueSet" v))
  (define concepts
    (for/list ([c (in-list codes)] [sp (in-list split)])
      (drop-false (hasheq 'code (cdr sp) 'display (code-display c)))))
  (drop-false (hasheq 'system sys 'version ver
                      'concept (and (pair? concepts) concepts)
                      'filter (and (pair? filters) filters)
                      'valueSet (and (pair? value-sets) value-sets))))
;; a vsFilterValue datum -> the filter's value string
(define (filter-value v)
  (match v
    [(list 'vsFilterValue (list 'code c _ ...)) (let-values ([(_s code) (split-code (code-text* c))]) code)]
    [(list 'vsFilterValue (list 'bool b)) b]
    [(list 'vsFilterValue (? string? s))
     (cond [(regexp-match #px"^/(.*)/$" s) => cadr] [else s])]
    [(list 'vsFilterValue x) (format "~a" x)]
    [_ #f]))
;; a (code CODE STRING?) datum's optional display string
(define (code-display c) (for/or ([x (in-list (cddr c))] #:when (string? x)) x))
(define (find-nodes tree tag)
  (cond [(and (pair? tree) (eq? (car tree) tag)) (list tree)]
        [(pair? tree) (append (find-nodes (car tree) tag) (find-nodes (cdr tree) tag))]
        [else '()]))
(define (compile-codesystem e aliases)
  (define meta (fsh-codesystem-metadata e))
  (define id (or (assoc-ref meta 'id) (fsh-codesystem-name e)))
  ;; `* #a #b "..."` nests concept b under a; concepts accumulate into a hierarchy tree
  (define concepts
    (for/fold ([tree '()]) ([r (in-list (fsh-codesystem-rules e))] #:when (concept-rule? r))
      (insert-concept tree (map strip# (concept-rule-codes r))
                      (concept-rule-display r) (concept-rule-definition r))))
  (apply-carets
   (drop-false
    (hasheq 'resourceType "CodeSystem" 'id id
            'url (string-append (canonical-base) "/CodeSystem/" id)
            'version (fsh-config-version) 'name (fsh-codesystem-name e) 'status (or (fsh-config-status) (code:publication-status "active"))
            'title (assoc-ref meta 'title) 'description (assoc-ref meta 'description)
            'content (code:codesystem-content-mode "complete") 'concept (let ([cs (apply-concept-carets concepts (fsh-codesystem-rules e))]) (and (pair? cs) cs))
            'count (and (pair? concepts) (count-concepts concepts))))
   (fsh-codesystem-rules e)))
;; apply-concept-carets : concepts rules -> concepts   a caret on a concept (`* #a ^property[0].code =
;; #abstract`, or indented under the concept) sets that concept's property, designation, …
(define (apply-concept-carets concepts rules)
  (for/fold ([cs concepts]) ([r (in-list rules)] #:when (and (rule-code-caret? r) (pair? (rule-code-caret-codes r))))
    (define chain (map strip# (rule-code-caret-codes r)))
    ;; a caret on a concept the code system does not have (SUSHI: "The element or path you
    ;; referenced does not exist"); it was silently dropped
    (unless (concept-at cs chain)
      (raise (exn:fail (format "concept ~a is not in the code system: a caret rule on a concept needs the concept defined first"
                               (string-join (map (lambda (c) (string-append "#" c)) chain) " "))
                       (current-continuation-marks))))
    (update-concept cs chain
                    (lambda (c) (typed-caret-set c (rule-code-caret-caret-path r) (rule-code-caret-value r) 'CodeSystemConcept (make-hash))))))
;; concept-at : concepts code-chain -> concept | #f   the concept a chain of codes names
(define (concept-at concepts codes)
  (define c (findf (lambda (c) (equal? (hash-ref c 'code #f) (car codes))) concepts))
  (cond [(not c) #f] [(null? (cdr codes)) c] [else (concept-at (hash-ref c 'concept '()) (cdr codes))]))
;; update-concept : concepts code-chain f -> concepts   f applied to the concept the chain names
(define (update-concept concepts codes f)
  (for/list ([c (in-list concepts)])
    (cond [(not (equal? (hash-ref c 'code #f) (car codes))) c]
          [(null? (cdr codes)) (f c)]
          [else (hash-update c 'concept (lambda (sub) (update-concept sub (cdr codes) f)) '())])))
;; insert a code (chain of ancestor codes ending in the defined code) into the concept tree
(define (insert-concept concepts codes display def)
  (define code (car codes))
  (define rest (cdr codes))
  (define existing (findf (lambda (c) (equal? (hash-ref c 'code) code)) concepts))
  ;; an ancestor is a concept already defined (SUSHI: "Could not find bear in concept hierarchy to
  ;; use as ancestor of sunbear"); it was made, with no display, where it was named
  (when (and (pair? rest) (not existing))
    (raise (exn:fail (format "concept `~a` is not defined, so it cannot be the parent of `~a`: define `* #~a` first"
                             code (last rest) code)
                     (current-continuation-marks))))
  (define base (or existing (hasheq 'code code)))
  (define updated
    (if (null? rest)
        ;; a concept named again (`* #anteater` to set a path context or a caret) keeps the display
        ;; and definition it was given (they were dropped)
        (drop-false (hash-set (hash-set base 'display (or display (hash-ref base 'display #f)))
                              'definition (or def (hash-ref base 'definition #f))))
        (hash-set base 'concept (insert-concept (hash-ref base 'concept '()) rest display def))))
  (if existing
      (for/list ([c (in-list concepts)]) (if (equal? (hash-ref c 'code) code) updated c))
      (append concepts (list updated))))
(define (count-concepts concepts)
  (for/sum ([c (in-list concepts)]) (+ 1 (count-concepts (hash-ref c 'concept '())))))
