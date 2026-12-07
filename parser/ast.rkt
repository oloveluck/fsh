#lang racket/base

;;; ast.rkt — the FSH AST and lowering from the parser's tree (descent.rkt's Datum: the shape of
;;; brag's parse-to-datum for grammar.rkt).
;;;
;;; Structs are #:prefab so entity ASTs cross the #lang reader -> expander boundary as
;;; literal data. `lower-entity` turns one entity's parse-datum into an entity struct;
;;; metadata becomes an assoc list, rules become rule structs. FSH path strings are kept raw
;;; (parsed on demand by path.rkt). `code-tok` tags CODE tokens so concept/codeCaret can
;;; tell codes from display strings in the flattened datum.

(require racket/match
         racket/contract)

(provide (struct-out code-tok)
         ;; entities
         (struct-out fsh-alias) (struct-out fsh-profile) (struct-out fsh-extension)
         (struct-out fsh-logical) (struct-out fsh-resource) (struct-out fsh-instance)
         (struct-out fsh-invariant) (struct-out fsh-valueset) (struct-out fsh-codesystem)
         (struct-out fsh-ruleset) (struct-out fsh-param-ruleset) (struct-out fsh-mapping)
         ;; rules
         (struct-out rule-card) (struct-out rule-flag) (struct-out rule-binding)
         (struct-out rule-assign) (struct-out rule-contains) (struct-out rule-only)
         (struct-out rule-obeys) (struct-out rule-caret) (struct-out rule-code-caret)
         (struct-out rule-mapping) (struct-out rule-insert) (struct-out rule-code-insert)
         (struct-out rule-add-element) (struct-out rule-add-cr-element) (struct-out rule-path)
         (struct-out vs-component) (struct-out concept-rule) (struct-out contains-item)
         ;; values
         (struct-out fsh-code) (struct-out fsh-quantity) (struct-out fsh-ratio)
         (struct-out fsh-reference) (struct-out fsh-canonical)
         ;; the accessors every stage shares (one definition each; see below)
         entity-name entity-metadata entity-rules with-entity-rules rule-target-path map-rule-path
         (contract-out
          [lower-entity (-> any/c any/c)]))   ; the parser's tree -> an FSH entity AST

;; CODE token tag (set by the lexer)
(struct code-tok (text) #:prefab)

;; entities — metadata is (listof (cons symbol any)); rules is (listof rule-struct)
(struct fsh-alias     (name value) #:prefab)
(struct fsh-profile   (name metadata rules) #:prefab)
(struct fsh-extension (name metadata rules) #:prefab)
(struct fsh-logical   (name metadata rules) #:prefab)
(struct fsh-resource  (name metadata rules) #:prefab)
(struct fsh-instance  (name metadata rules) #:prefab)
(struct fsh-invariant (name metadata rules) #:prefab)
(struct fsh-valueset  (name metadata rules) #:prefab)
(struct fsh-codesystem(name metadata rules) #:prefab)
(struct fsh-ruleset   (name rules) #:prefab)
;; parameterized RuleSet: body captured raw (list of (cons type value)) for insert-time expansion
(struct fsh-param-ruleset (name params body) #:prefab)
(struct fsh-mapping   (name metadata rules) #:prefab)

;; rules (path strings are raw; parse with path.rkt)
(struct rule-card        (path card flags) #:prefab)
(struct rule-flag        (path extra-paths flags) #:prefab)
(struct rule-binding     (path valueset strength) #:prefab)
(struct rule-assign      (path value exact?) #:prefab)
(struct rule-contains    (path items) #:prefab)
(struct rule-only        (path types) #:prefab)
(struct rule-obeys       (path invariants) #:prefab)
(struct rule-caret       (path caret-path value) #:prefab)
(struct rule-code-caret  (codes caret-path value) #:prefab)
(struct rule-mapping     (path target comment code) #:prefab)
(struct rule-insert      (path ref) #:prefab)
(struct rule-code-insert (codes ref) #:prefab)
(struct rule-add-element (path card flags types short definition) #:prefab)
(struct rule-add-cr-element (path card flags ref short definition) #:prefab)
(struct rule-path        (path) #:prefab)
(struct vs-component     (include? body) #:prefab)
(struct concept-rule     (codes display definition) #:prefab)
(struct contains-item    (name named-as card flags) #:prefab)

;; values
(struct fsh-code      (code display) #:prefab)
(struct fsh-quantity  (value unit display) #:prefab)
(struct fsh-ratio     (numerator denominator) #:prefab)
(struct fsh-reference (target display) #:prefab)
(struct fsh-canonical (target) #:prefab)

;; -------------------------------------------------------------------
;; lowering
;; -------------------------------------------------------------------
;; names and path segments are TEXT even when they lex as NUMBER/DATETIME/TIME (`Instance: 75680`,
;; `Id: 2024`): normalise every (name x) / (path x) node to a string before lowering
(define (textual-names d)
  (match d
    [(list (and tag (or 'name 'path)) (? number? n)) (list tag (number->string n))]
    [(? list?) (map textual-names d)]
    [_ d]))

;; ---- shared accessors ------------------------------------------------------------------------
;; An Entity is one of: fsh-alias | fsh-profile | fsh-extension | fsh-logical | fsh-resource
;;   | fsh-instance | fsh-invariant | fsh-valueset | fsh-codesystem | fsh-mapping | fsh-ruleset
;;   | fsh-param-ruleset.  All but the alias and the rule sets are (name metadata rules).
;; entity-name : entity -> string | #f   the name every kind of entity is declared with
(define (entity-name e)
  (match e
    [(fsh-profile n _ _) n] [(fsh-extension n _ _) n] [(fsh-logical n _ _) n] [(fsh-resource n _ _) n]
    [(fsh-instance n _ _) n] [(fsh-invariant n _ _) n] [(fsh-valueset n _ _) n] [(fsh-codesystem n _ _) n]
    [(fsh-mapping n _ _) n] [(fsh-ruleset n _) n] [(fsh-param-ruleset n _ _) n] [(fsh-alias n _) n]
    [_ #f]))
;; entity-metadata : entity -> (listof (cons symbol any))   its keyword lines (`Id:`, `Parent:` …);
;; none for an alias or a rule set
(define (entity-metadata e)
  (match e
    [(fsh-profile _ m _) m] [(fsh-extension _ m _) m] [(fsh-logical _ m _) m] [(fsh-resource _ m _) m]
    [(fsh-instance _ m _) m] [(fsh-invariant _ m _) m] [(fsh-valueset _ m _) m] [(fsh-codesystem _ m _) m]
    [(fsh-mapping _ m _) m] [_ '()]))
;; with-entity-rules : entity ((listof rule) -> (listof rule)) -> entity   the entity with its rules
;; passed through f; one without rules (an alias, a parameterized RuleSet's raw body) as it is.
;; The one rebuilding of an entity around new rules: indentation contexts (parse), inserts (compile).
(define (with-entity-rules e f)
  (match e
    [(fsh-profile n m r) (fsh-profile n m (f r))]
    [(fsh-extension n m r) (fsh-extension n m (f r))]
    [(fsh-logical n m r) (fsh-logical n m (f r))]
    [(fsh-resource n m r) (fsh-resource n m (f r))]
    [(fsh-instance n m r) (fsh-instance n m (f r))]
    [(fsh-invariant n m r) (fsh-invariant n m (f r))]
    [(fsh-valueset n m r) (fsh-valueset n m (f r))]
    [(fsh-codesystem n m r) (fsh-codesystem n m (f r))]
    [(fsh-mapping n m r) (fsh-mapping n m (f r))]
    [(fsh-ruleset n r) (fsh-ruleset n (f r))]
    [_ e]))
;; entity-rules : entity -> (listof rule) | #f   the rules of an entity that has them
(define (entity-rules e)
  (match e
    [(fsh-profile _ _ r) r] [(fsh-extension _ _ r) r] [(fsh-logical _ _ r) r] [(fsh-resource _ _ r) r]
    [(fsh-instance _ _ r) r] [(fsh-valueset _ _ r) r] [(fsh-codesystem _ _ r) r] [(fsh-mapping _ _ r) r]
    [(fsh-invariant _ _ r) r] [(fsh-ruleset _ r) r] [_ #f]))
;; rule-target-path : rule -> string | #f   the element path a rule is written at (#f: a rule with
;; none — a concept, a code caret, a value set component — or a path-less one)
(define (rule-target-path r)
  (match r
    [(rule-card p _ _) p] [(rule-flag p _ _) p] [(rule-binding p _ _) p] [(rule-assign p _ _) p]
    [(rule-contains p _) p] [(rule-only p _) p] [(rule-obeys p _) p] [(rule-caret p _ _) p]
    [(rule-mapping p _ _ _) p] [(rule-insert p _) p] [(rule-add-element p _ _ _ _ _) p]
    [(rule-add-cr-element p _ _ _ _ _) p] [(rule-path p) p] [_ #f]))
;; map-rule-path : (path|#f -> path|#f) rule -> rule   the rule with every path it is written at
;; (a flag rule's `and` paths too) passed through f; a rule without a path is returned as it is.
;; The one rewriting of rule paths: an indented rule's context (parse), an `insert` under a path
;; (compile), an extension slice renamed (sd).
(define (map-rule-path f r)
  (match r
    [(rule-card p c fl) (rule-card (f p) c fl)]
    [(rule-flag p ps fl) (rule-flag (f p) (map f ps) fl)]
    [(rule-binding p v st) (rule-binding (f p) v st)]
    [(rule-assign p v x) (rule-assign (f p) v x)]
    [(rule-contains p items) (rule-contains (f p) items)]
    [(rule-only p ts) (rule-only (f p) ts)]
    [(rule-obeys p is) (rule-obeys (f p) is)]
    [(rule-caret p cp v) (rule-caret (f p) cp v)]
    [(rule-mapping p t c cd) (rule-mapping (f p) t c cd)]
    [(rule-insert p ref) (rule-insert (f p) ref)]
    [(rule-add-element p c fl ts sh d) (rule-add-element (f p) c fl ts sh d)]
    [(rule-add-cr-element p c fl ref sh d) (rule-add-cr-element (f p) c fl ref sh d)]
    [(rule-path p) (rule-path (f p))]
    [_ r]))

(define (lower-entity datum0)
  (define datum (textual-names datum0))
  (match datum
    [(list 'entity inner) (lower-entity inner)]

    [(list 'alias (list 'name n) v)        (fsh-alias n (code-text v))]
    [(list-rest 'profile (list 'name n) rest)   (apply fsh-profile n (split rest))]
    [(list-rest 'extension (list 'name n) rest) (apply fsh-extension n (split rest))]
    [(list-rest 'logical (list 'name n) rest)   (apply fsh-logical n (split rest))]
    [(list-rest 'resource (list 'name n) rest)  (apply fsh-resource n (split rest))]
    [(list-rest 'instance (list 'name n) rest)  (apply fsh-instance n (split rest))]
    [(list-rest 'invariant (list 'name n) rest) (apply fsh-invariant n (split rest))]
    [(list-rest 'valueSet (list 'name n) rest)  (apply fsh-valueset n (split rest))]
    [(list-rest 'codeSystem (list 'name n) rest)(apply fsh-codesystem n (split rest))]
    [(list-rest 'mapping (list 'name n) rest)   (apply fsh-mapping n (split rest))]
    [(list-rest 'ruleSet ref rest)
     (fsh-ruleset (if (string? ref) ref (code-text ref))
                  (map (lambda (w) (lower-rule (wrapper-inner w))) rest))]
    [_ (error 'lower-entity "unrecognized entity: ~s" datum)]))

;; partition entity children into (metadata-alist rules-list)
(define (split children)
  (let loop ([cs children] [meta '()] [rules '()])
    (cond
      [(null? cs) (list (reverse meta) (reverse rules))]
      [else
       (define inner (wrapper-inner (car cs)))
       (define head (and (pair? inner) (car inner)))
       (if (metadata-head? head)
           (loop (cdr cs) (cons (lower-meta inner) meta) rules)
           (loop (cdr cs) meta (cons (lower-rule inner) rules)))])))

(define (wrapper-inner w)
  ;; unwrap nested wrappers: (ruleSetRule (sdRule (cardRule …))) -> (cardRule …)
  (let loop ([w w])
    (match w
      [(list (? wrapper-tag?) inner) (loop inner)]
      [_ w])))

(define (wrapper-tag? s)
  (memq s '(sdMetadata instanceMetadata invariantMetadata vsMetadata csMetadata
            mappingMetadata sdRule lrRule instanceRule invariantRule vsRule csRule
            ruleSetRule mappingEntityRule)))

(define (metadata-head? h)
  (memq h '(parent id title description expression xpath severity instanceOf usage
            source target context characteristics)))

(define (lower-meta inner)
  (match inner
    [(list 'parent (list 'name n))     (cons 'parent n)]
    [(list 'id (list 'name n))         (cons 'id n)]
    [(list 'instanceOf (list 'name n)) (cons 'instanceOf n)]
    [(list 'source (list 'name n))     (cons 'source n)]
    [(list 'title s)                   (cons 'title s)]
    [(list 'description s)             (cons 'description s)]
    [(list 'expression s)             (cons 'expression s)]
    [(list 'xpath s)                  (cons 'xpath s)]
    [(list 'target s)                 (cons 'target s)]
    [(list 'usage c)                  (cons 'usage (code-text c))]
    [(list 'severity c)              (cons 'severity (code-text c))]
    [(list-rest 'context items)       (cons 'context items)]
    [(list-rest 'characteristics items) (cons 'characteristics (map code-text items))]
    [_ (cons 'unknown inner)]))

(define (lower-rule inner)
  (match inner
    [(list 'cardRule (list 'path p) card flags ...)
     (rule-card p card (map flag-sym flags))]
    [(list 'flagRule (list 'path p) rest ...)
     (define-values (paths flags) (split-paths/flags rest))
     (rule-flag p paths (map flag-sym flags))]
    [(list 'valueSetRule (list 'path p) _from (list 'name vs) maybe-strength ...)
     (rule-binding p vs (and (pair? maybe-strength) (strength-sym (car maybe-strength))))]
    [(list 'fixedValueRule (list 'path p) (list 'value v) rest ...)
     (rule-assign p (lower-value v) (and (member "(exactly)" rest) #t))]
    [(list 'containsRule (list 'path p) _contains items ...)
     (rule-contains p (lower-items items))]
    [(list 'onlyRule (list 'path p) _only types ...)
     (rule-only p (filter-map-targettypes types))]
    [(list 'obeysRule rest ...)
     (define-values (path invs) (lower-obeys rest))
     (rule-obeys path invs)]
    [(list 'caretValueRule rest ...)
     (lower-caret rest)]
    [(list 'codeCaretValueRule rest ...)
     (lower-code-caret rest)]
    [(list 'mappingRule rest ...) (lower-mapping rest)]
    [(list 'insertRule rest ...)  (lower-insert rest)]
    [(list 'codeInsertRule rest ...) (lower-code-insert rest)]
    [(list 'pathRule (list 'path p)) (rule-path p)]
    [(list 'addElementRule (list 'path p) card rest ...)
     (lower-add-element p card rest)]
    [(list 'addCRElementRule (list 'path p) card rest ...)
     (lower-add-cr p card rest)]
    [(list-rest 'vsComponent rest) (lower-vscomponent rest)]
    [(list-rest 'concept rest) (lower-concept rest)]
    [_ (error 'lower-rule "unrecognized rule: ~s" inner)]))

;; ---- rule helpers --------------------------------------------------
(define (flag-sym f) (match f [(list 'flag s) (string->symbol s)] [_ f]))
(define (strength-sym s)
  (match s [(list 'strength t) (string->symbol (regexp-replace* #px"[()]" t ""))] [_ s]))

(define (split-paths/flags rest)
  ;; rest = ("and" (path p))* (flag f)+   after the first path
  (let loop ([rest rest] [paths '()] [flags '()])
    (match rest
      ['() (values (reverse paths) (reverse flags))]
      [(list-rest "and" (list 'path p) more) (loop more (cons p paths) flags)]
      [(list-rest (and f (list 'flag _)) more) (loop more paths (cons f flags))]
      [(list-rest _ more) (loop more paths flags)])))

(define (filter-map-targettypes types)
  (for/list ([t (in-list types)] #:when (and (pair? t) (memq (car t) '(targetType elementType))))
    (lower-targettype (cadr t))))

(define (lower-targettype t)
  (match t
    [(list 'name n) n]
    [(list 'referenceType s) s]
    [(list 'canonical s) s]
    [(list 'codeableReferenceType s) s]
    [(? string? s) s]
    [(? number? n) (number->string n)]
    [_ t]))

(define (lower-items items)
  ;; items separated by "and"
  (for/list ([it (in-list items)] #:when (and (pair? it) (eq? (car it) 'item)))
    (match it
      [(list 'item (list 'name n) "named" (list 'name a) card flags ...)
       (contains-item n a card (map flag-sym flags))]
      [(list 'item (list 'name n) card flags ...)
       (contains-item n #f card (map flag-sym flags))])))

(define (lower-obeys rest)
  ;; rest = path? KW_OBEYS name (KW_AND name)*
  (let loop ([rest rest] [path #f] [invs '()])
    (match rest
      ['() (values path (reverse invs))]
      [(list-rest (list 'path p) more) (loop more p invs)]
      [(list-rest "obeys" more) (loop more path invs)]
      [(list-rest "and" more) (loop more path invs)]
      [(list-rest (list 'name n) more) (loop more path (cons n invs))]
      [(list-rest _ more) (loop more path invs)])))

(define (lower-caret rest)
  ;; rest = path? caretPath value
  (define path (match rest [(cons (list 'path p) _) p] [_ #f]))
  (define cp   (for/or ([x (in-list rest)]) (match x [(list 'caretPath c) c] [_ #f])))
  (define v    (for/or ([x (in-list rest)]) (match x [(list 'value vv) (lower-value vv)] [_ #f])))
  (rule-caret path cp v))

(define (lower-code-caret rest)
  (define codes (for/list ([x (in-list rest)] #:when (code-tok? x)) (code-tok-text x)))
  (define cp (for/or ([x (in-list rest)]) (match x [(list 'caretPath c) c] [_ #f])))
  (define v  (for/or ([x (in-list rest)]) (match x [(list 'value vv) (lower-value vv)] [_ #f])))
  (rule-code-caret codes cp v))

(define (lower-mapping rest)
  ;; path? ARROW STRING (STRING|MULTILINE)? CODE?
  (define path (match rest [(cons (list 'path p) _) p] [_ #f]))
  (define strs (filter string? rest))
  (define code (for/or ([x (in-list rest)]) (and (code-tok? x) (code-tok-text x))))
  (rule-mapping path (and (pair? strs) (car strs)) (and (pair? strs) (pair? (cdr strs)) (cadr strs)) code))

(define (lower-insert rest)
  (define path (match rest [(cons (list 'path p) _) p] [_ #f]))
  (rule-insert path (lower-ref rest)))
(define (lower-code-insert rest)
  (define codes (for/list ([x (in-list rest)] #:when (code-tok? x)) (code-tok-text x)))
  (rule-code-insert codes (lower-ref rest)))
(define (lower-ref rest)
  (for/or ([x (in-list rest)])
    (cond [(string? x) x]                                   ; RULESET_REFERENCE
          [(and (pair? x) (eq? (car x) 'paramRuleSetRef)) (cdr x)]
          [else #f])))

(define (lower-add-element p card rest)
  (define strs (filter string? (filter-non-target rest)))
  (rule-add-element p card (collect-flags rest) (filter-map-targettypes rest)
                    (and (pair? strs) (car strs))
                    (and (pair? strs) (pair? (cdr strs)) (cadr strs))))
;; addCRElementRule after its path and cardinality: flags, the keyword, the reference (a word's text
;; or a code), then the short and the definition. (The keyword was taken for the short and the
;; reference dropped: an element with no short had one, so fsh/lint said nothing of it.)
(define (lower-add-cr p card rest)
  (match-define (list _keyword ref strs ...) (filter-non-target rest))
  (rule-add-cr-element p card (collect-flags rest) (code-text ref)
                       (and (pair? strs) (car strs))
                       (and (pair? strs) (pair? (cdr strs)) (cadr strs))))
(define (filter-non-target rest)
  (filter (lambda (x) (not (and (pair? x) (memq (car x) '(targetType elementType flag))))) rest))
(define (collect-flags rest)
  (for/list ([x (in-list rest)] #:when (and (pair? x) (eq? (car x) 'flag))) (flag-sym x)))

(define (lower-vscomponent rest)
  (define include? (cond [(member "include" rest) #t] [(member "exclude" rest) #f] [else #t]))
  (vs-component include? (filter (lambda (x) (not (member x '("include" "exclude")))) rest)))

(define (lower-concept rest)
  ;; CODE+ STRING? STRING?
  (define codes (for/list ([x (in-list rest)] #:when (code-tok? x)) (code-tok-text x)))
  (define strs (filter string? rest))
  (concept-rule codes (and (pair? strs) (car strs))
                (and (pair? strs) (pair? (cdr strs)) (cadr strs))))

;; ---- value lowering ------------------------------------------------
(define (lower-value v)
  (match v
    [(? string? s) s]
    [(? number? n) n]
    [(? code-tok? c) (fsh-code (code-tok-text c) #f)]
    [(list 'code c) (fsh-code (code-text c) #f)]
    [(list 'code c d) (fsh-code (code-text c) d)]
    ;; a unit with its display and no number (`'[lb_av]' "lb"`): the first of the two is the unit
    ;; (it was read as a number and a unit: the unit became the value, the display the code)
    [(list 'quantity (? (lambda (u) (not (number? u))) u) (? string? d)) (fsh-quantity #f (code-text u) d)]
    [(list 'quantity n u) (fsh-quantity n (code-text u) #f)]
    [(list 'quantity n u d) (fsh-quantity n (code-text u) d)]
    [(list 'quantity u) (fsh-quantity #f (code-text u) #f)]
    [(list 'reference r) (fsh-reference r #f)]
    [(list 'reference r d) (fsh-reference r d)]
    [(list 'canonical c) (fsh-canonical c)]
    [(list 'bool b) (string=? b "true")]
    [(list 'ratio a b) (fsh-ratio (lower-value a) (lower-value b))]
    [(list 'ratioPart x) (lower-value x)]
    [(list 'name n) n]
    [_ v]))

(define (code-text x) (if (code-tok? x) (code-tok-text x) x))
