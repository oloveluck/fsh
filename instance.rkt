#lang racket/base
;;; instance.rkt — Instance -> a plain resource: schema-driven nesting (resolve.rkt), soft indices, named
;;; slices in their positions, the required values an InstanceOf profile implies (assign-required),
;;; meta.profile. `coerce`, `external-sd` and `instance-base` serve the StructureDefinition side too.
(require (only-in fhir/core/r5/codes code:type-derivation-rule)
         racket/match
         racket/string
         racket/contract
         (only-in racket/list make-list last remove-duplicates drop-right take append-map)
         "parser/ast.rkt"
         "parser/path.rkt"
         (only-in "resolve.rkt" element-fhir-type field-info)
         (only-in fhir/model/registry type-schema-of constructor-of)
         (only-in fhir/result/result ok?)
         (only-in fhir/primitives/temporal calendar-problem)
         (only-in fhir/model/schema type-schema-parent)
         (only-in fhir/model/registry type-registered?)
         (only-in fhir/model/schema ftype-tag ftype-type-name ftype-prim-code)
         (only-in fhir/serialize/jsexpr-util drop-false)
         (only-in fhir/sd/sd-index resolve-sd-raw resolve-canonical-raw sd-index-available?)
         (only-in fhir/registry registered-resource registered-resources)
         "context.rkt")
(provide
 (contract-out
  ;; an Instance -> the resource JSON, given the aliases and the local profiles (name -> (parent . sd))
  [compile-instance (-> fsh-instance? hash? hash? hash?)]
  ;; the required elements an instance lacks or has too few of: (list id min count) each
  [missing-required (-> hash? hash? (listof list?))]
  ;; the elements an instance holds more of than its InstanceOf allows: (list id max count) each
  [excess-elements (-> hash? hash? (listof list?))]
  ;; where conflicting values are recorded while an instance compiles (a box, or #f)
  [current-value-conflicts (parameter/c (or/c box? #f))]
  ;; where an instance's values its types cannot hold are recorded (a box of messages), or #f:
  ;; raise (profiles and carets)
  [current-value-problems (parameter/c (or/c box? #f))]
  ;; the base resource type of an InstanceOf, through local profile chains
  [instance-base (->* (string? hash?) (exact-nonnegative-integer?) (or/c string? #f))]
  ;; a dependency package's profile by name, id or url (a constraint SD), when the SD index has it
  [external-sd (-> string? (or/c hash? #f))]
  ;; a name or canonical apart from its `|version` pin; the FHIR type a name or core canonical means
  [versioned (-> string? (values string? (or/c string? #f)))]
  [core-type-name (-> string? (or/c string? #f))]
  ;; a StructureDefinition a required module registered, by url, id or name
  [registered-sd (-> string? (or/c hash? #f))]
  ;; whether registered-sd answers: off while a module is compiled for its build, whose result may
  ;; depend only on the file, its configuration and the packages
  [consult-registry? (parameter/c boolean?)]
  ;; an assigned FSH value as the element's JSON, by the element's ftype
  [coerce (-> any/c any/c any/c)]
  ;; what `extension[Name]` may name besides a slice: an alias, a local profile, a url, a packaged Extension
  [extension-url-of (-> string? (or/c string? #f))]
  ;; the constraints an Instance of a profile inherits, by element id (local chain over snapshots)
  [profile-elements (->* (string?) (exact-nonnegative-integer?) hash?)]
  ;; the slices the profile's elements declare, as (element-path . slice-name), in snapshot order
  [profile-slices (->* (string?) (exact-nonnegative-integer?) (listof pair?))]))
;; ---- Instance -> a plain resource ----------------------------------------------------------
(define (compile-instance e aliases profiles)
  (define meta (fsh-instance-metadata e))
  ;; InstanceOf may be an Alias (`Alias: USCorePatient = http://…/us-core-patient`)
  (define type-str (resolve-alias (assoc-ref meta 'instanceOf) aliases))
  ;; resolve InstanceOf to a base resource type: a base type stays; a local profile -> its parent
  (define base (instance-base type-str profiles))
  (define t (string->symbol base))
  (define js (let* ([j (build-instance-json e t aliases)]
                    [_ (record-conflicts! j type-str)]
                    [j (if (type-registered? (string->symbol type-str))
                           j
                           (assign-required j (profile-elements type-str) (slice-positions e aliases) (embedded-slice-positions e aliases)))]
                    [j (fill-nested-extension-urls j (nested-slice-mentions e aliases)
                                                   (if (type-registered? (string->symbol type-str)) (hash) (profile-elements type-str)) base)])
               (definitional-url (titled j meta) (assoc-ref meta 'usage))))
  ;; stamp meta.profile when InstanceOf named a profile (not a base type), using the profile's id-URL
  (define prof (and (not (type-registered? (string->symbol type-str))) (hash-ref profiles type-str #f)))
  (cond
    [prof (inject-meta-profile js (string-append (canonical-base) "/StructureDefinition/" (cdr prof)))]
    ;; InstanceOf a dependency's profile: SUSHI stamps that profile's canonical
    [(external-sd type-str) => (lambda (sd) (inject-meta-profile js (hash-ref sd 'url)))]
    [else js]))
;; A Conflict is (list id written assigned): the instance writes `written` where its InstanceOf
;; assigns `assigned` (a fixed[x] or pattern[x] value) at element `id`.
(define current-value-conflicts (make-parameter #f))
(define current-value-problems (make-parameter #f))
;; record-conflicts! : jsexpr string -> void   the instance as its rules wrote it (before the
;; profile's own values are filled in), held to what its InstanceOf assigns (SUSHI's
;; ValueAlreadyAssignedError): each value at an element with a fixed[x] or pattern[x] must hold
;; that value — the same primitive, or an object containing it (lodash's isMatch). Only a profile
;; (a base type assigns nothing) and ids without a slice.
(define (record-conflicts! js type-str)
  (define b (current-value-conflicts))
  (when (and b (not (type-registered? (string->symbol type-str))))
    (define found (value-conflicts js (profile-elements type-str)))
    (set-box! b (append (unbox b) found))))
;; value-conflicts : jsexpr elements -> (listof Conflict)
(define (value-conflicts js elements)
  (define type (hash-ref js 'resourceType #f))
  (define (assigned e)
    (for/first ([(k v) (in-hash e)]
                #:when (regexp-match? #rx"^(fixed|pattern)[A-Z]" (symbol->string k)))
      v))
  (if (not (string? type))
      '()
      (sort
       (for*/list ([(id e) (in-hash elements)]
                   #:when (and (string? id) (string-prefix? id (string-append type "."))
                               (not (regexp-match? #rx":" id)))
                   [want (in-value (assigned e))]
                   #:when want
                   [steps (in-value (string-split (substring id (add1 (string-length type))) "."))]
                   [v (in-list (values-at js steps))]
                   #:unless (holds? v want))
         (list id v want))
       string<? #:key car)))
;; values-at : jsexpr (listof step) -> (listof jsexpr)   every value at an element path; a choice
;; step `value[x]` reads whichever `valueX` is there
(define (values-at obj steps)
  (define (items v) (cond [(list? v) v] [(eq? v 'absent) '()] [else (list v)]))
  (cond
    [(null? steps) (list obj)]
    [(not (hash? obj)) '()]
    [else
     (define step (car steps))
     (define here
       (match (regexp-match #px"^(.*)\\[x\\]$" step)
         [(list _ stem)
          (for*/list ([(k v) (in-hash obj)]
                      #:when (let ([ks (symbol->string k)])
                               (and (> (string-length ks) (string-length stem)) (string-prefix? ks stem)
                                    (char-upper-case? (string-ref ks (string-length stem)))))
                      [x (in-list (items v))])
            x)]
         [_ (items (hash-ref obj (string->symbol step) 'absent))]))
     (append-map (lambda (x) (values-at x (cdr steps))) here)]))
;; holds? : jsexpr jsexpr -> boolean   `v` holds `want`: lodash's isMatch — an object holds every
;; key of `want` with a value that holds it, a list holds each item of `want` in some item, numbers
;; by value, anything else equal
(define (holds? v want)
  (cond
    [(and (hash? want) (hash? v))
     (for/and ([(k w) (in-hash want)]) (and (hash-has-key? v k) (holds? (hash-ref v k) w)))]
    [(and (list? want) (list? v)) (for/and ([w (in-list want)]) (for/or ([x (in-list v)]) (holds? x w)))]
    [(and (number? want) (number? v)) (= want v)]
    [else (equal? v want)]))
;; missing-required : jsexpr elements -> (listof (list id min count))   SUSHI's check of an
;; instance (InstanceExporter.validateRequiredElements): an element its InstanceOf requires (min 1
;; or more) that an occurrence of its parent lacks, or holds fewer times than the min. Elements are
;; the InstanceOf's (profile-elements: the local chain over the base snapshot). Decided only for
;; what the elements state: ids without a slice (a slice's entries are not told apart here) and
;; parents the instance has; a choice `value[x]` is any `valueX`, a primitive also `_key`.
(define (missing-required js elements)
  (element-counts js elements
                  (lambda (e) (exact-positive-integer? (hash-ref e 'min 0)))
                  (lambda (e counts) (and (for/or ([c (in-list counts)]) (< c (hash-ref e 'min)))
                                          (list (hash-ref e 'min) (apply min counts))))))
;; excess-elements : jsexpr elements -> (listof (list id max count))   an element its InstanceOf
;; allows `max` of (a number) that an occurrence of its parent holds more of: SUSHI finds no element
;; at the path (`component[1]` where the profile says `component 1..1`)
(define (excess-elements js elements)
  (element-counts js elements
                  (lambda (e) (let ([m (hash-ref e 'max #f)]) (and (string? m) (string->number m))))
                  (lambda (e counts) (let ([m (string->number (hash-ref e 'max))])
                                       (and (for/or ([c (in-list counts)]) (> c m))
                                            (list m (apply max counts)))))))
;; element-counts : jsexpr elements (element -> any) (element counts -> (list a b)|#f) -> (listof (list id a b))
;; the elements (ids without a slice, no contentReference, not id/extension/modifierExtension)
;; `relevant?` keeps, under parents the instance has, whose counts there `judge` finds wanting
(define (element-counts js elements relevant? judge)
  (define type (hash-ref js 'resourceType #f))
  (if (not (string? type))
      '()
      (sort
       (for*/list ([(id e) (in-hash elements)]
                   #:when (and (string? id) (string-prefix? id (string-append type "."))
                               (not (regexp-match? #rx":" id))
                               (relevant? e)
                               (not (hash-ref e 'contentReference #f)))
                   [steps (in-value (string-split (substring id (add1 (string-length type))) "."))]
                   #:when (not (member (last steps) '("id" "extension" "modifierExtension")))
                   [parent (in-value (parents-at js (drop-right steps 1)))]
                   #:when (pair? parent)
                   [verdict (in-value (judge e (for/list ([p (in-list parent)]) (count-in p (last steps)))))]
                   #:when verdict)
         (cons id verdict))
       string<? #:key car)))
;; count-in : object step -> natural   how many values the object holds at a step; a choice
;; `value[x]` is any `valueX`, a primitive also its `_key`, a JSON false a value
(define (count-in parent step)
  (define (n v) (cond [(eq? v 'absent) 0] [(list? v) (length v)] [else 1]))
  (match (regexp-match #px"^(.*)\\[x\\]$" step)
    [(list _ stem)
     ;; each member once: `valueX`, or its `_valueX` alone (a value given by its extensions, as a
     ;; data-absent-reason is: IPS's procedure-missing-performed), the larger of the two
     (define (member? ks)
       (and (> (string-length ks) (string-length stem)) (string-prefix? ks stem)
            (char-upper-case? (string-ref ks (string-length stem)))))
     (define members
       (remove-duplicates
        (for*/list ([k (in-hash-keys parent)]
                    [ks (in-value (let ([s (symbol->string k)])
                                    (if (string-prefix? s "_") (substring s 1) s)))]
                    #:when (member? ks))
          ks)))
     (for/sum ([m (in-list members)])
       (max (n (hash-ref parent (string->symbol m) 'absent))
            (n (hash-ref parent (string->symbol (string-append "_" m)) 'absent))))]
    [_ (max (n (hash-ref parent (string->symbol step) 'absent))
            (n (hash-ref parent (string->symbol (string-append "_" step)) 'absent)))]))
;; parents-at : jsexpr steps -> (listof object)   every object at a path
(define (parents-at obj steps)
  (cond [(null? steps) (list obj)]
        [else
         (define v (if (hash? obj) (hash-ref obj (string->symbol (car steps)) #f) #f))
         (append-map (lambda (x) (if (hash? x) (parents-at x (cdr steps)) '()))
                     (cond [(list? v) v] [v (list v)] [else '()]))]))
;; titled : jsexpr metadata -> jsexpr   a `Usage: #definition` Instance's `Title:` / `Description:`
;; land on the resource's title / description elements when it has them and the rules set none
;; (SUSHI). An example's do not: they describe the example to the guide's reader (the
;; ImplementationGuide lists them), and a Location or Task example that got its `Description:` as
;; its own `description` said something about the place or the task that its author did not.
(define (titled js meta)
  (define type (hash-ref js 'resourceType))
  (if (equal? (assoc-ref meta 'usage) "#definition")
      (for/fold ([js js]) ([k '(title description)])
        (define v (assoc-ref meta k))
        (if (and v (not (hash-has-key? js k)) (has-element? type (symbol->string k))) (hash-set js k v) js))
      js))
;; definitional-url : jsexpr usage -> jsexpr   a `Usage: #definition` instance of a canonical resource
;; (CapabilityStatement, OperationDefinition, …) gets SUSHI's url <canonical>/<Type>/<id>
(define (definitional-url js usage)
  (define type (hash-ref js 'resourceType))
  (if (and (equal? usage "#definition") (not (hash-has-key? js 'url)) (hash-ref js 'id #f) (has-element? type "url"))
      (hash-set js 'url (string-append (canonical-base) "/" type "/" (hash-ref js 'id)))
      js))
(define (has-element? type field)
  (define sd (and (sd-index-available?) (resolve-sd-raw type)))
  (and (hash? sd)
       (for/or ([e (in-list (hash-ref (hash-ref sd 'snapshot (hash)) 'element '()))])
         (equal? (hash-ref e 'id #f) (string-append type "." field)))))
;; versioned : string -> (values name version|#f)   a canonical or a name apart from its `|version` pin
(define (versioned s)
  (match (regexp-match #px"^([^|]+)([|][^|]+)$" s)
    [(list _ n v) (values n v)]
    [_ (values s #f)]))
;; core-type-name : string -> string | #f   the FHIR type a name or a core canonical means:
;; `Observation`, `http://hl7.org/fhir/StructureDefinition/Observation`, either with a `|version`
(define (core-type-name s)
  (define-values (n _v) (versioned s))
  (define name (match (regexp-match #rx"^http://hl7.org/fhir/StructureDefinition/([A-Za-z0-9]+)$" n) [(list _ t) t] [_ n]))
  (and (not (regexp-match? #rx"[:/]" name)) (type-registered? (string->symbol name)) name))
;; follows the Parent chain (a profile of a profile of …) to the base resource type; bounded so a
;; cyclic Parent cannot loop. A core type may be given by its canonical, pinned or not (a profile
;; whose Parent was `http://hl7.org/fhir/StructureDefinition/Condition|4.0.1` had no base type, so
;; an Instance of it was "not found")
(define (instance-base type-str profiles [fuel 16])
  (cond [(core-type-name type-str) => values]
        ;; a logical model or custom resource of this document, named by its NAME (or url): the type
        ;; it was registered as is its url's last step, its id (`InstanceOf: IntakeForm` was "not
        ;; found" unless it wrote the id, `intake-form`)
        [(let ([url (hash-ref (current-logicals) type-str #f)])
           (and url (type-registered? (string->symbol (last-url-seg url))) (last-url-seg url)))
         => values]
        [(and (> fuel 0) (hash-ref profiles type-str #f))
         => (lambda (p) (instance-base (let ([par (resolve-alias (car p) (current-aliases))])
                                        (if (or (hash-ref profiles par #f) (external-sd par)) par (last-url-seg par)))
                                       profiles (sub1 fuel)))]
        ;; a profile from a dependency package (US Core, genomics-reporting …): its constrained type
        [(external-sd type-str) => (lambda (sd) (hash-ref sd 'type type-str))]
        [else type-str]))
;; external-sd : name|id|url -> StructureDefinition jsexpr | #f   a PROFILE (not a base type) from the
;; packages in current-sd-packages — the IG's dependencies, then core
(define (external-sd n)
  (and (not (type-registered? (string->symbol n)))
       (let ([sd (or (and (sd-index-available?) (resolve-sd-raw n)) (registered-sd n))])
         (and (hash? sd) (equal? (hash-ref sd 'derivation #f) (code:type-derivation-rule "constraint")) sd))))
;; registered-sd : name|id|url -> StructureDefinition jsexpr | #f   one a module already required
;; registered (fhir/registry: a `#lang fsh` module registers what it defines), by url, id or name — so
;; a file of examples runs after the module of its profiles is required (`InstanceOf: IntakePatient`
;; in bad/bad.fsh, the profile in profiles/intake.fsh)
(define consult-registry? (make-parameter #t))
(define (registered-sd n)
  (and (consult-registry?)
       (or (registered-resource "StructureDefinition" n)
           (for/first ([r (in-list (registered-resources "StructureDefinition"))] #:when (equal? (hash-ref r 'name #f) n)) r))))
;; slice-positions : instance aliases -> (hash (cons field index) -> slice-name)   where each
;; top-level named slice the instance mentions (`component[systolic]`) was placed
(define (slice-positions e aliases)
  (define-values (orig resolved) (instance-paths e aliases))
  (for*/hash ([(o r) (in-parallel orig resolved)]
              #:when (and (pair? o) (pair? r))
              [b (in-list (fsh-step-brackets (car o)))] #:when (eq? (fsh-bracket-kind b) 'slice)
              [rb (in-list (fsh-step-brackets (car r)))] #:when (eq? (fsh-bracket-kind rb) 'index))
    (values (cons (fsh-step-name (car o)) (fsh-bracket-value rb)) (fsh-bracket-value b))))
;; embedded-slice-positions : instance aliases -> (hash (list field index child) -> positions)   the
;; named slices an instance uses inside a resource it embeds two steps down
;; (`parameter[i].resource.class[group]`), as the embedded resource's own positions hash
(define (embedded-slice-positions e aliases)
  (define-values (orig resolved) (instance-paths e aliases))
  (for*/fold ([h (hash)]) ([(o r) (in-parallel orig resolved)]
                           #:when (and (>= (length o) 3) (>= (length r) 3))
                           [b (in-list (fsh-step-brackets (list-ref o 2)))] #:when (eq? (fsh-bracket-kind b) 'slice)
                           [rb (in-list (fsh-step-brackets (list-ref r 2)))] #:when (eq? (fsh-bracket-kind rb) 'index)
                           [i0 (in-value (for/or ([x (in-list (fsh-step-brackets (list-ref r 0)))]) (and (eq? (fsh-bracket-kind x) 'index) (fsh-bracket-value x))))])
    (define key (list (fsh-step-name (list-ref r 0)) (or i0 0) (fsh-step-name (list-ref r 1))))
    (hash-update h key (lambda (ps) (hash-set ps (cons (fsh-step-name (list-ref r 2)) (fsh-bracket-value rb)) (fsh-bracket-value b))) (hash))))
;; nested-slice-mentions : instance aliases -> (listof (cons steps slice-name))   every named slice
;; of an extension below the top level (`extension[USCoreRace].extension[ombCategory]`), as the
;; resolved steps (name . index|#f) down to it; shortest first, so parents come before children
(define (nested-slice-mentions e aliases)
  (define-values (orig resolved) (instance-paths e aliases))
  (define found
    (for*/list ([(o r) (in-parallel orig resolved)]
                [i (in-range 1 (min (length o) (length r)))]
                #:when (member (fsh-step-name (list-ref o i)) '("extension" "modifierExtension"))
                [b (in-list (fsh-step-brackets (list-ref o i)))] #:when (eq? (fsh-bracket-kind b) 'slice))
      (cons (for/list ([st (in-list (take r (add1 i)))])
              (cons (fsh-step-name st)
                    (for/or ([rb (in-list (fsh-step-brackets st))]) (and (eq? (fsh-bracket-kind rb) 'index) (fsh-bracket-value rb)))))
            (fsh-bracket-value b))))
  (sort (remove-duplicates found) < #:key (lambda (x) (length (car x)))))
;; instance-paths : instance aliases -> (values original-steps resolved-steps)   the assignment
;; paths (path-only rules too: they advance soft indices) and the same with every index a number
(define (instance-paths e aliases)
  (define assigns (for/list ([r (in-list (fsh-instance-rules e))] #:when (or (rule-assign? r) (rule-path? r))) r))
  (define of (let ([o (assoc-ref (fsh-instance-metadata e) 'instanceOf)]) (and o (resolve-alias o aliases))))
  (define written (for/list ([r (in-list assigns)]) (fsh-path-steps (parse-fsh-path (if (rule-path? r) (rule-path-path r) (rule-assign-path r))))))
  ;; the profile's slices in declaration order, and which of them are required (min 1): the required
  ;; ones take the first positions, in that order (SUSHI assigns them before any rule); the others
  ;; take positions as the rules mention them
  (define elements (if of (profile-elements of) (hash)))
  (define type (and of (instance-base of (current-profiles))))
  ;; `extension[USCoreRace]` names the Extension, `extension[race]` the slice typed with it: one
  ;; entry, whichever way each rule says it
  (define orig
    (for/list ([steps (in-list written)])
      (if (and type (pair? steps)) (cons (by-slice-name (car steps) type elements) (cdr steps)) steps)))
  ;; declared : ctx field -> the required slices of that array in declaration order. The context's
  ;; steps are followed through the profile's elements: a slice typed with an Extension of this
  ;; document continues in that Extension's elements (its own `contains`), rooted at Extension
  (define (declared ctx field)
    (let loop ([ctx ctx] [root type] [elements elements] [profile of])
      (cond
        [(not profile) '()]
        [(null? ctx)
         (filter (lambda (n) (let ([el (hash-ref elements (format "~a.~a:~a" root field n) #f)])
                               (and el (let ([m (hash-ref el 'min 0)]) (and (number? m) (>= m 1))))))
                 (hash-ref ((current-slice-orders) profile) field '()))]
        [else
         (define step (car ctx))
         (define path (string-append root "." (car step)))
         (cond
           [(not (cdr step)) (loop (cdr ctx) path elements profile)]
           [else
            (define el (hash-ref elements (string-append path ":" (cdr step)) #f))
            (define url (and el (let ([pr (extension-profile el)]) (and (pair? pr) (car pr)))))
            (define local (and url (hash-ref (current-profiles) url #f)))
            (if local
                (loop (cdr ctx) "Extension" (profile-elements (cdr local)) (cdr local))
                '())])])))
  (values orig (resolve-soft-indices orig #:declared declared)))
(define (build-instance-json e resource-type aliases)
  ;; an instance of a logical model (registered with Element as its parent: no resourceType on the
  ;; wire, no id element unless the model declares one) is not stamped with an id
  (define logical? (let ([sch (type-schema-of resource-type)]) (and sch (eq? (type-schema-parent sch) 'Element))))
  (define base (if logical?
                   (hasheq 'resourceType (symbol->string resource-type))
                   (hasheq 'resourceType (symbol->string resource-type) 'id (fsh-instance-name e))))
  (define assigns (for/list ([r (in-list (fsh-instance-rules e))] #:when (or (rule-assign? r) (rule-path? r))) r))
  (define-values (_orig paths) (instance-paths e aliases))
  ;; the instances this one contains (`* contained[+] = X`): a Reference(X) to one is local, `#id`
  (define contained
    (for*/list ([r (in-list assigns)] #:when (and (rule-assign? r) (regexp-match? #px"^contained(\\[|$)" (rule-assign-path r)))
                [v (in-value (rule-assign-value r))] #:when (string? v)
                [ref (in-value ((current-instance-ref) v))] #:when ref)
      (cons v (last-url-seg ref))))
  (parameterize ([current-contained contained])
    (for/fold ([js base]) ([r (in-list assigns)] [steps (in-list paths)] #:when (rule-assign? r))
      (assign js resource-type steps (resolve (rule-assign-value r) aliases)))))
;; resolve-soft-indices : (listof (listof fsh-step)) -> same, with every `[+]`/`[=]` and every
;; named slice made a numeric index.
;; FSH semantics (https://hl7.org/fhir/uv/shorthand/reference.html#soft-indexing): an index counter
;; per array PATH PREFIX (the resolved path up to that element); `[+]` advances it (first use -> 0),
;; `[=]` reuses it, an explicit `[n]` sets it. In an Instance a SLICE NAME (`section[problems]`)
;; denotes one element of the array: its first mention takes the next index, later mentions reuse it.
;; Rules are processed in order.
(define (resolve-soft-indices paths #:declared [declared (lambda (ctx field) '())])
  (define counters (make-hash))
  (define slices (make-hash))                       ; (key . slice-name) -> the slice's first index
  (define within (make-hash))                       ; (key . slice-name) -> the highest k of [slice][k]
  (define slots (make-hash))                        ; (key slice-name k) -> the position of [slice][k]
  (define owner (make-hash))                        ; (key . position) -> the slice holding it
  (define high (make-hash))                         ; key -> the highest index used so far
  ;; an array's REQUIRED named slices take positions in their declaration order (SUSHI assigns them
  ;; before any rule), so allocate them up front: the slices this instance uses, declared order
  ;; first, then any others as mentioned. An array is named by its context — the enclosing steps
  ;; as (name . slice|#f) — and its field, so a sub-extension's slices (`extension[qualification].
  ;; extension[status]`) follow the Extension's own declaration order; the resolved key (with the
  ;; indices) is only known in the main pass, which copies the allocation over on first use.
  (define (slice-of st) (for/or ([b (in-list (fsh-step-brackets st))]) (and (eq? (fsh-bracket-kind b) 'slice) (fsh-bracket-value b))))
  (define used (make-hash))                         ; (ctx . field) -> slice names, first mention order
  (for ([steps (in-list paths)])
    (let loop ([steps steps] [ctx '()])
      (unless (null? steps)
        (define st (car steps)) (define sl (slice-of st))
        (when sl
          (define nk (cons (reverse ctx) (fsh-step-name st)))
          (unless (member sl (hash-ref used nk '())) (hash-update! used nk (lambda (l) (append l (list sl))) '())))
        (loop (cdr steps) (cons (cons (fsh-step-name st) sl) ctx)))))
  (define prealloc (make-hash))                     ; (ctx . field) -> the slice names in position order
  (for ([(nk names) (in-hash used)])
    (define decl (declared (car nk) (cdr nk)))
    (when (pair? decl)
      (hash-set! prealloc nk (append (filter (lambda (n) (member n names)) decl)
                                     (filter (lambda (n) (not (member n decl))) names)))))
  (define allocated (make-hash))                    ; the resolved keys already allocated
  (define (allocate! key nk)
    (unless (hash-ref allocated key #f)
      (hash-set! allocated key #t)
      (define ordered (hash-ref prealloc nk '()))
      (for ([n (in-list ordered)] [i (in-naturals)])
        (hash-set! slices (cons key n) i) (hash-set! owner (cons key i) n) (hash-set! slots (list key n 0) i) (hash-set! high key i))))
  (for/list ([steps (in-list paths)])
    (let loop ([steps steps] [prefix ""] [ctx '()] [acc '()])
      (cond
        [(null? steps) (reverse acc)]
        [else
         (define st (car steps))
         (define key (string-append prefix "." (fsh-step-name st)))
         (when (slice-of st) (allocate! key (cons (reverse ctx) (fsh-step-name st))))
         (define brackets
           (let loop ([bs (fsh-step-brackets st)] [acc '()])
             (cond
               [(null? bs) (reverse acc)]
               [else
                (define b (car bs))
                (case (fsh-bracket-kind b)
                  [(soft+) (define n (if (hash-has-key? counters key) (add1 (hash-ref counters key)) 0))
                           (hash-set! counters key n) (loop (cdr bs) (cons (fsh-bracket 'index n) acc))]
                  [(soft=) (loop (cdr bs) (cons (fsh-bracket 'index (hash-ref counters key 0)) acc))]
                  [(index) (hash-set! counters key (fsh-bracket-value b)) (loop (cdr bs) (cons b acc))]
                  [(slice)
                   (define sk (cons key (fsh-bracket-value b)))
                   ;; a slice mentioned again reuses its first position; a new one takes the next
                   ;; UNUSED position (after re-mentioning an earlier slice the counter points back)
                   (define (next-unused) (add1 (max (hash-ref counters key -1) (hash-ref high key -1))))
                   (define base (or (hash-ref slices sk #f)
                                    (let ([n (next-unused)])
                                      (hash-set! slices sk n) (hash-set! owner (cons key n) (fsh-bracket-value b))
                                      (hash-set! slots (list key (fsh-bracket-value b) 0) n) n)))
                   ;; `[slice][k]` (or [+]/[=] after the slice): the k-th element of the slice, a
                   ;; contiguous block from its first position
                   (define-values (k rest)
                     (match (cdr bs)
                       [(cons (fsh-bracket 'index k) more) (values k more)]
                       [(cons (fsh-bracket 'soft+ _) more) (values (add1 (hash-ref within sk -1)) more)]
                       [(cons (fsh-bracket 'soft= _) more) (values (max 0 (hash-ref within sk 0)) more)]
                       [more (values 0 more)]))
                   (hash-set! within sk (max k (hash-ref within sk -1)))
                   ;; the k-th element's position: the one it had, else base+k while nothing holds it
                   ;; (daysOfWeek[5] after allDay took that position), else the next unused
                   (define n
                     (or (hash-ref slots (list key (fsh-bracket-value b) k) #f)
                         (let* ([want (+ base k)]
                                [n (if (hash-has-key? owner (cons key want)) (next-unused) want)])
                           (hash-set! slots (list key (fsh-bracket-value b) k) n)
                           (hash-set! owner (cons key n) (fsh-bracket-value b))
                           n)))
                   ;; a bare `[+]`/`[=]` on the same array does NOT continue from the slice: SUSHI keeps
                   ;; one counter per path WITH its slice name, so `class[+]` after `class[group]` is
                   ;; element 0 (mCODE's bundle: "the first unnamed slice entry must be numbered")
                   (loop rest (cons (fsh-bracket 'index n) acc))]
                  [else (loop (cdr bs) (cons b acc))])])))
         (for ([b (in-list brackets)] #:when (eq? (fsh-bracket-kind b) 'index))
           (hash-update! high key (lambda (h) (max h (fsh-bracket-value b))) -1))
         (define resolved (fsh-step (fsh-step-name st) brackets))
         (define next-prefix
           (string-append key (apply string-append
                                     (for/list ([b (in-list brackets)])
                                       (format "[~a]" (or (fsh-bracket-value b) (fsh-bracket-kind b)))))))
         (loop (cdr steps) next-prefix (cons (cons (fsh-step-name st) (slice-of st)) ctx) (cons resolved acc))]))))
(define (inject-meta-profile js url)
  (if (and url (hash? js))
      (hash-update js 'meta (lambda (m) (hash-set (if (hash? m) m (hasheq)) 'profile (list url))) (hasheq))
      js))
;; assign `value` at `steps` into jsexpr `js` of type `type-name`
(define (assign js type-name steps value)
  (match steps
    ['() value]
    [(list step)
     (define-values (kind ftype) (field-info type-name (step-sym step)))
     (set-field js (step-sym step) kind (step-index step) (coerce value ftype))]
    [(cons step more)
     (define-values (kind ftype) (field-info type-name (step-sym step)))
     (cond
       ;; `display.extension…` / `given[0].id`: extensions and ids of a PRIMITIVE live in its `_name`
       ;; sibling (https://hl7.org/fhir/json.html#primitive) — an object for a single primitive, an
       ;; array aligned with the value array (null placeholders) for a repeating one
       [(and (eq? (ftype-tag ftype) 'prim) (memq (step-sym (car more)) '(extension id)))
        (define sib (string->symbol (string-append "_" (fsh-step-name step))))
        (define (into child) (assign (if (hash? child) child (hasheq)) 'Extension more value))
        (case kind
          [(list)
           (define n (length (hash-ref js (step-sym step) '())))
           (define idx (let ([i (step-index step)]) (if (exact-nonnegative-integer? i) i (max 0 (sub1 n)))))
           (define cur (hash-ref js sib '()))
           (define padded (append cur (make-list (max 0 (- (add1 idx) (length cur))) 'null)))
           (hash-set js sib (for/list ([x (in-list padded)] [j (in-naturals)]) (if (= j idx) (into x) x)))]
          [else (hash-set js sib (into (hash-ref js sib #f)))])]
       [else
        (update-field js (step-sym step) kind (step-index step)
                      (lambda (child) (assign (or child (hasheq)) (ftype->type ftype child) more value)))])]))
(define (step-sym s) (string->symbol (fsh-step-name s)))
(define (step-index s)
  (for/or ([b (in-list (fsh-step-brackets s))])
    (case (fsh-bracket-kind b) [(index) (fsh-bracket-value b)] [(soft+ soft=) 'end] [else #f])))
;; set-field : jsexpr symbol kind index value -> jsexpr   the element set to the value. An object
;; assigned where an object already stands is laid over it, key by key (SUSHI's setPropertyOnInstance
;; is `Object.assign`): after `* coding.version = "2.7"`, `* coding = $v2#MD "Doctor"` keeps the version
(define (set-field js fname kind idx v)
  (case kind
    [(list) (hash-set js fname (list-set* (hash-ref js fname '()) idx v))]
    [else   (hash-set js fname (laid-over (hash-ref js fname #f) v))]))
;; laid-over : jsexpr|#f jsexpr -> jsexpr   `new` itself, or — two objects — `old` with new's keys
(define (laid-over old new)
  (if (and (hash? old) (hash? new))
      (for/fold ([h old]) ([(k v) (in-hash new)]) (hash-set h k v))
      new))
;; a repeating element named without an index is its FIRST element (`* focus = …` is focus[0], so a
;; second such assignment replaces the first, as SUSHI does); soft indices are numbers by now
(define (update-field js fname kind idx f)
  (case kind
    [(list)
     (define cur (hash-ref js fname '()))
     (define i (if (eq? idx 'end) (max 0 (sub1 (length cur))) (or idx 0)))
     (hash-set js fname (list-update* cur i f))]
    [else (hash-set js fname (f (hash-ref js fname #f)))]))
(define (list-set* lst idx v)
  (define i (cond [(eq? idx 'end) (length lst)] [(not idx) 0] [else idx]))
  (list-pad lst i v))
(define (list-update* lst i f)
  (let ([lst (extend lst (add1 i))]) (for/list ([x (in-list lst)] [j (in-naturals)]) (if (= j i) (f x) x))))
(define (list-pad lst i v)
  (let ([lst (extend lst (add1 i))]) (for/list ([x (in-list lst)] [j (in-naturals)]) (if (= j i) (laid-over x v) x))))
(define (extend lst n) (append lst (make-list (max 0 (- n (length lst))) #f)))
(define json-number-primitives '("integer" "decimal" "positiveInt" "unsignedInt" "boolean"))
;; ftype->type : ftype [child] -> type symbol | 'object   the type to build a child under; a
;; Resource-typed element (`parameter.resource`, `contained`, `entry.resource`) is typed by the
;; resourceType the rules gave it (`* parameter[x].resource.resourceType = "Patient"` first, SUSHI)
(define (ftype->type ftype [child #f])
  (case (ftype-tag ftype)
    [(type) (ftype-type-name ftype)]
    [(resource) (let ([rt (and (hash? child) (hash-ref child 'resourceType #f))])
                  (if (and (string? rt) (type-registered? (string->symbol rt))) (string->symbol rt) 'object))]
    [else 'object]))
;; coerce an FSH value to jsexpr given the target ftype
;; coerce : FSH-value ftype -> jsexpr   the value as the element holds it, refused (SUSHI:
;; "Cannot assign … Value does not match element type") when it cannot be one: a number, boolean
;; or text assigned to a complex type, or a primitive its type does not read (`0.45` into an
;; integer, a time with a zone, `"changed"` into a date)
(define (coerce v ftype)
  (define tag (ftype-tag ftype))
  ;; `12E4` is read as a decimal; into an integer type it is the integer 120000 (SUSHI)
  (define out (let ([o (coerce/unchecked v ftype)])
                (if (and (eq? tag 'prim) (member (ftype-prim-code ftype) '("integer" "positiveInt" "unsignedInt" "integer64"))
                         (real? o) (inexact? o) (integer? o))
                    (inexact->exact o)
                    o)))
  (define (refuse what type [why #f])
    (define message (format "Cannot assign ~a: it is no ~a~a" what type (if why (format " (~a)" why) "")))
    (define b (current-value-problems))
    (if b
        (set-box! b (append (unbox b) (list message)))   ; an instance: said at it, the value kept
        (raise (exn:fail message (current-continuation-marks)))))
  (cond
    ;; a resource named by an instance nothing defines (`^contained = myResource`)
    [(and (eq? tag 'resource) (or (string? v) (number? v)) (equal? out v))
     (refuse (format "`~a`" v) "resource" "no instance of that name is defined")
     out]
    [(and (eq? tag 'type) (or (boolean? out) (number? out) (string? out))
          (symbol? (ftype-type-name ftype)) (not (memq (ftype-type-name ftype) '(Resource DomainResource))))
     (refuse (format "the ~a ~a" (cond [(boolean? out) "boolean"] [(number? out) "number"] [else "text"]) (value-text out))
             (ftype-type-name ftype))
     out]
    [(and (eq? tag 'prim) (or (boolean? out) (number? out) (string? out)) (ftype-prim-code ftype))
     (define code (ftype-prim-code ftype))
     (define ctor (constructor-of (string->symbol code)))
     (define input (if (and (equal? code "decimal") (number? out)) (number->string out) out))
     (when (and ctor (not (equal? out ""))           ; SUSHI writes an empty text (mCODE's `^comment = ""`)
                (not (with-handlers ([exn:fail? (lambda (_) #f)]) (ok? (ctor input)))))
       (refuse (value-text out) code (and (string? out) (member code '("date" "dateTime" "instant")) (calendar-problem out))))
     out]
    [else out]))
;; value-text : jsexpr -> string   a plain value as a message quotes it
(define (value-text v) (if (string? v) (format "\"~a\"" v) (format "~a" (if (boolean? v) (if v "true" "false") v))))
(define (coerce/unchecked v ftype)
  (define tag (ftype-tag ftype))
  (match* (tag v)
    ;; `System#code` on a code-typed primitive keeps only the code (`* status = MedReqStatus#completed`)
    [('prim (struct fsh-code (c _))) (let-values ([(_sys code) (split-code c)]) code)]
    ;; a number assigned to a primitive whose JSON form is a string (date `2020`, string `42`)
    [('prim (? number? n)) #:when (not (member (ftype-prim-code ftype) json-number-primitives)) (number->string n)]
    [(_ (struct fsh-code (c d)))
     (define-values (sys0 code) (split-code c))
     ;; `http://…/v2-0360|2.7#MD`: the system part carries a version
     (define-values (sys version) (let ([m (and sys0 (regexp-match #px"^([^|]+)[|](.+)$" sys0))])
                                    (if m (values (cadr m) (caddr m)) (values sys0 #f))))
     ;; where the value keeps its system, the system is a URI: an alias or the name of a code
     ;; system resolved to one, or a url written out (SUSHI: "is not a valid URI"). `foo#bar` with
     ;; nothing named foo was written as the system "foo".
     (when (and sys (eq? tag 'type) (memq (ftype-type-name ftype) '(Coding CodeableConcept Quantity Age Duration Count Distance SimpleQuantity))
                (not (regexp-match? #rx":" sys)))
       (raise (exn:fail (format "`~a` in `~a` is no code system: it is not an alias, nor the name of a CodeSystem of this project or its packages, nor a url" sys c)
                        (current-continuation-marks))))
     (case (and (eq? tag 'type) (ftype-type-name ftype))
       [(Coding)          (drop-false (hasheq 'system sys 'version version 'code code 'display d))]
       [(CodeableConcept) (hasheq 'coding (list (drop-false (hasheq 'system sys 'version version 'code code 'display d))))]
       ;; a code assigned to a Quantity: its system and code, the display as the unit
       [(Quantity Age Duration Count Distance SimpleQuantity) (drop-false (hasheq 'system sys 'code code 'unit d))]
       [else (or code (strip# c))])]
    [(_ (struct fsh-quantity (val u d)))
     ;; `1 http://snomed.info/sct#428673006 "tablet"`: a coded unit; `40 'mg'`: a UCUM unit
     (define-values (usys ucode) (split-code u))
     (if usys
         (drop-false (hasheq 'value val 'unit d 'code ucode 'system usys))
         ;; the unit is the display alone (SUSHI): `40 'mg'` names its unit by its UCUM code, a
         ;; human-readable `unit` is written only when the FSH gives one (`40 'mg' "milligram"`)
         (drop-false (hasheq 'value val 'unit d 'code u 'system "http://unitsofmeasure.org")))]
    ;; `130 'mg' : 1 'dL'`: a Ratio of two Quantities; a part that is a bare number is its value
    [(_ (struct fsh-ratio (a b)))
     (define (part x) (if (number? x) (hasheq 'value x) (coerce/unchecked x (vector 'type 'Quantity))))
     (hasheq 'numerator (part a) 'denominator (part b))]
    [(_ (struct fsh-reference (t d))) (drop-false (hasheq 'reference t 'display d))]
    [(_ (struct fsh-canonical (t))) t]
    ;; a bare instance name assigned to a Resource-typed element (`* entry[0].resource = MyPatient`,
    ;; `* contained[0] = Med1`) embeds that instance (https://hl7.org/fhir/uv/shorthand/reference.html#assignments-with-resources)
    [('resource (? string? s)) (or ((current-instance-resolver) s) s)]
    ;; … and an instance whose name reads as a number (`Instance: 39252`, `* entry[=].resource = 39252`)
    [('resource (? number? n)) (or ((current-instance-resolver) (number->string n)) n)]
    [(_ (? boolean? b)) b] [(_ (? number? n)) n] [(_ (? string? s)) s] [(_ _) v]))
;; profile-elements : profile-name|id|url -> (hash element-id -> ElementDefinition jsexpr)
;; the constraints an Instance of that profile inherits: a dependency profile's (or the base type's)
;; snapshot, overlaid by each local profile's differential down the Parent chain (the child's keys win)
(define (profile-elements key [fuel 16])
  (define k (resolve-alias key (current-aliases)))
  (cond
    [(<= fuel 0) (hash)]
    ;; the chain ends at a base type: its snapshot supplies what the profiles do not restate (min)
    [(type-registered? (string->symbol k))
     (define sd (and (sd-index-available?) (resolve-sd-raw k)))
     (if (hash? sd)
         (for/hash ([e (in-list (hash-ref (hash-ref sd 'snapshot (hash)) 'element '()))] #:when (hash-ref e 'id #f))
           (values (hash-ref e 'id) e))
         (hash))]
    [((current-profile-sd) k)
     => (lambda (sd)
          (define parent (let ([p (hash-ref (current-profiles) k #f)]) (and p (car p))))
          (define inherited (if parent (profile-elements parent (sub1 fuel)) (hash)))
          (for/fold ([h inherited]) ([e (in-list (hash-ref (hash-ref sd 'differential (hash)) 'element '()))]
                                     #:when (hash-ref e 'id #f))
            (hash-update h (hash-ref e 'id) (lambda (old) (for/fold ([o old]) ([(kk v) (in-hash e)]) (hash-set o kk v))) e)))]
    [(external-sd k)
     => (lambda (sd)
          (define snapshot (hash-ref (hash-ref sd 'snapshot (hash)) 'element '()))
          (cond
            [(pair? snapshot) (for/hash ([e (in-list snapshot)] #:when (hash-ref e 'id #f)) (values (hash-ref e 'id) e))]
            ;; a profile with no snapshot (one a required `#lang fsh` module registered: a
            ;; differential) is read as a profile of this document is: its base's elements, its own over them
            [else
             (define base (hash-ref sd 'baseDefinition #f))
             (for/fold ([h (if (string? base) (profile-elements (or (core-type-name base) base) (sub1 fuel)) (hash))])
                       ([e (in-list (hash-ref (hash-ref sd 'differential (hash)) 'element '()))] #:when (hash-ref e 'id #f))
               (hash-update h (hash-ref e 'id) (lambda (old) (for/fold ([o old]) ([(kk v) (in-hash e)]) (hash-set o kk v))) e))]))]
    [else (hash)]))
;; profile-slices : profile-name|id|url -> (listof (cons element-path slice-name))   the slices that
;; profile's elements declare, in the order its snapshot holds them: a dependency profile's snapshot;
;; for a profile of this document its Parent's, then its own differential's (which is in snapshot
;; order). A base type declares none.
(define (profile-slices key [fuel 16])
  (define k (resolve-alias key (current-aliases)))
  (define (slices-in elements)
    (for/list ([e (in-list elements)] #:when (and (hash-ref e 'sliceName #f) (hash-ref e 'path #f)))
      (cons (hash-ref e 'path) (hash-ref e 'sliceName))))
  (cond
    [(or (<= fuel 0) (type-registered? (string->symbol k))) '()]
    [((current-profile-sd) k)
     => (lambda (sd)
          (define parent (let ([p (hash-ref (current-profiles) k #f)]) (and p (car p))))
          (append (if parent (profile-slices parent (sub1 fuel)) '())
                  (slices-in (hash-ref (hash-ref sd 'differential (hash)) 'element '()))))]
    [(external-sd k)
     => (lambda (sd)
          (define snapshot (hash-ref (hash-ref sd 'snapshot (hash)) 'element '()))
          (define base (hash-ref sd 'baseDefinition #f))
          (if (pair? snapshot)
              (slices-in snapshot)
              (append (if (string? base) (profile-slices (or (core-type-name base) base) (sub1 fuel)) '())
                      (slices-in (hash-ref (hash-ref sd 'differential (hash)) 'element '())))))]
    [else '()]))
;; assign-required : jsexpr (hash id -> element) -> jsexpr
;; SUSHI assigns what the InstanceOf profile REQUIRES and the instance leaves out: a required element
;; (min >= 1) gets its `required-entry` (its fixed[x]/pattern[x], completed by its required children,
;; recursively); a required slice gets its entry appended unless an entry already carries it; a named
;; slice the instance uses is completed the same way (and gets its own pattern even when optional).
(define (assign-required js elements [positions (hash)] [embedded-positions (hash)])
  (fill-embedded-profiles (assign-required* (fill-used-patterns (fill-slice-children js elements positions) elements) elements)
                          elements positions embedded-positions))
;; fill-used-patterns : jsexpr elements -> jsexpr   a single-valued element the instance WROTE holds
;; what its profile says of it, required or not (SUSHI assigns the implied values of every element
;; a rule's path passes through): the pattern pinned on it — Genomics Reporting's TMB pins the unit
;; of `valueQuantity` (system and code), an optional type slice, and its instances write
;; `valueQuantity.value` alone — and the values its REQUIRED children are given
;; (`* valueQuantity.code = #kg (exactly)` with `* valueQuantity.code 1..1`: an instance that
;; writes `valueQuantity.value` has the code; one that writes no value has neither), at every depth.
;; What the instance wrote stays (merge-pattern). Elements are `Type.name`, a choice narrowed to
;; one type, `Type.name[x]`, and the type slices of a choice, `Type.name[x]:nameType`.
(define (fill-used-patterns js elements)
  (implied-below js elements (hash-ref js 'resourceType)))
;; child-key : element rest -> symbol|#f   the JSON key under which an object holds the single
;; value of the element whose id ends `rest` (the part after its parent's id): a plain name; a
;; choice's type slice (`value[x]:valueQuantity`: the slice's name); a choice narrowed to one type
;; (`value[x]` only Quantity: valueQuantity). #f for anything deeper, and for a named slice of a
;; list (which entry it is, is not told by a key).
(define (child-key e rest)
  (define m (regexp-match #px"^([A-Za-z]+)(\\[x\\])?(?::([^.]+))?$" rest))
  (cond [(not m) #f]
        [(and (caddr m) (cadddr m)) (string->symbol (cadddr m))]
        [(caddr m) (single-type-key e (cadr m))]
        [(cadddr m) #f]
        [else (string->symbol (cadr m))]))
;; single-type-key : element name -> symbol|#f   `value` + the ONE type the choice element allows
(define (single-type-key e name)
  (define ts (hash-ref e 'type '()))
  (define code (and (list? ts) (pair? ts) (null? (cdr ts)) (hash? (car ts)) (hash-ref (car ts) 'code #f)))
  (and (string? code) (regexp-match? #px"^[A-Za-z][A-Za-z0-9]*$" code)
       (string->symbol (string-append name (string-upcase (substring code 0 1)) (substring code 1)))))
;; with-implied : jsexpr elements id -> jsexpr   an object the instance wrote at the element `id`,
;; holding what the profile pins there and gives its required children, and each single-valued
;; object inside it likewise
(define (with-implied written elements id)
  (define implied (required-entry elements id))
  (implied-below (if (hash? implied) (merge-pattern written implied) written) elements id))
;; implied-below : jsexpr elements id -> jsexpr   the objects `written` holds for the children of
;; `id`, each `with-implied`: a single value, and every entry of a list (an entry holds what the
;; element says of all its entries — `* category.text 1..1` with `* category.text = "vitals"`: an
;; instance that writes `category.coding` has the text; a named slice's entry has had what its
;; slice says already, fill-slice-children)
(define (implied-below written elements id)
  (define prefix (string-append id "."))
  (for/fold ([o written]) ([(cid e) (in-hash elements)])
    (define key (and (string-prefix? cid prefix) (child-key e (substring cid (string-length prefix)))))
    (define held (and key (hash-ref o key #f)))
    (cond [(hash? held) (hash-set o key (with-implied held elements cid))]
          [(and (list? held) (pair? held) (not (memq key '(extension modifierExtension contained))))
           (hash-set o key (for/list ([x (in-list held)]) (if (hash? x) (with-implied x elements cid) x)))]
          [else o])))
;; fill-embedded-profiles : jsexpr elements positions -> jsexpr   a Resource-typed element of a used
;; slice (`parameter[Consent].resource only HRexConsent`) holds an embedded resource: it gets the
;; required values of the profile the slice names, as SUSHI fills it (the profile's own, by its id;
;; a dependency's, by its url)
(define (fill-embedded-profiles js elements positions [embedded-positions (hash)])
  (define type (hash-ref js 'resourceType))
  (for*/fold ([js js]) ([(pos slice) (in-hash positions)]
                        ;; the slice's direct children: ids `<Type>.<field>:<slice>.<name>`
                        [prefix (in-value (string-append type "." (car pos) ":" slice "."))]
                        [(cid el) (in-hash elements)]
                        [name (in-value (child-name cid prefix))] #:when name
                        [url (in-value (let ([pr (extension-profile el)]) (and (pair? pr) (car pr))))] #:when url)
    (define field (string->symbol (car pos)))
    (define child (string->symbol name))
    (define lst (hash-ref js field #f))
    (define entry (and (list? lst) (< (cdr pos) (length lst)) (list-ref lst (cdr pos))))
    (define embedded (and (hash? entry) (hash-ref entry child #f)))
    (cond
      [(not (and (hash? embedded) (string? (hash-ref embedded 'resourceType #f)))) js]
      [else
       (define key (let ([p (hash-ref (current-profiles) url #f)]) (if p (cdr p) url)))
       (define pes (profile-elements key))
       (if (hash-empty? pes)
           js
           (let ([eps (hash-ref embedded-positions (list (car pos) (cdr pos) name) (hash))])
             (hash-set js field (for/list ([x (in-list lst)] [i (in-naturals)])
                                  (if (= i (cdr pos)) (hash-set x child (assign-required* (fill-slice-children embedded pes eps) pes)) x)))))])))
;; child-name : id prefix -> string|#f   the element name after `prefix` when the id is a direct
;; child (a plain name, no further step or slice)
(define (child-name id prefix)
  (and (string-prefix? id prefix)
       (let ([rest (substring id (string-length prefix))]) (and (regexp-match? #px"^[A-Za-z]+$" rest) rest))))
;; fill-slice-children : jsexpr elements positions -> jsexpr
;; a named slice the instance used gets the slice's pattern and its required children's values
(define (fill-slice-children js elements positions)
  (define type (hash-ref js 'resourceType))
  (for/fold ([js js]) ([(pos slice) (in-hash positions)])
    (define field (string->symbol (car pos)))
    (define lst (hash-ref js field #f))
    (cond
      [(not (and (list? lst) (< (cdr pos) (length lst)) (hash? (list-ref lst (cdr pos))))) js]
      [else
       (define slice-id (string-append type "." (car pos) ":" slice))
       (define extension-field? (and (member (car pos) '("extension" "modifierExtension")) #t))
       ;; `extension[USCoreRace]` may name the Extension itself (an alias, a profile, a url) rather
       ;; than the slice: then the slice is the one typed with that extension
       (define named-url (and extension-field? (not (hash-ref elements slice-id #f)) (extension-url-of slice)))
       (define slice-el (or (hash-ref elements slice-id #f)
                            (and named-url
                                 (let ([rx (pregexp (string-append "^" (regexp-quote (string-append type "." (car pos) ":")) "[^.]+$"))])
                                   (for/or ([(id el) (in-hash elements)])
                                     (and (regexp-match? rx id) (member named-url (extension-profile el)) el))))))
       ;; an extension slice's url is the canonical of the Extension it is typed with
       (define ext-url (and extension-field?
                            (or (and slice-el (let ([pr (extension-profile slice-el)]) (and (pair? pr) (car pr))))
                                named-url)))
       (define en (list-ref lst (cdr pos)))
       (define pinned (let ([v (and slice-el (pinned-value slice-el))]) (and (hash? v) v)))
       ;; the slice's own pattern, then its required children's (a pattern merges: what the instance
       ;; wrote stays, the pattern's codings ahead of it)
       ;; … and what the slice says of each single-valued object the entry holds
       ;; (`component[systolic].valueQuantity.value = 128`: the unit the slice fixes)
       (define entry
         (let ([merged (merge-pattern (merge-pattern (if (and ext-url (not (hash-has-key? en 'url))) (hash-set en 'url ext-url) en)
                                                     (or pinned (hasheq)))
                                      (if slice-el (required-children elements (hash-ref slice-el 'id slice-id)) (hasheq)))])
           (if slice-el (implied-below merged elements (hash-ref slice-el 'id slice-id)) merged)))
       (hash-set js field (for/list ([x (in-list lst)] [i (in-naturals)]) (if (= i (cdr pos)) entry x)))])))
;; by-slice-name : fsh-step type elements -> fsh-step
;; A step into `extension` (or `modifierExtension`) at the top of an instance, bracketed with what
;; is not a slice of the InstanceOf profile but names an Extension (its name, id, alias or url):
;; when the profile types a slice of that element with that Extension, the step is that slice's.
;; mCODE's cancer-patient-eve-anyperson writes `extension[race]…` and then
;; `extension[USCoreRace]…`: SUSHI assigns both to the one race extension (the later values
;; replace); read as two names they were two entries, and the patient had two races where the
;; profile allows one.
(define (by-slice-name st type elements)
  (define prefix (string-append type "." (fsh-step-name st) ":"))
  (define (slice-typed-with url)
    (for/first ([id (in-list (sort (hash-keys elements) string<?))]
                #:when (and (string-prefix? id prefix)
                            (not (regexp-match? #rx"[.:/]" (substring id (string-length prefix))))
                            (member url (extension-profile (hash-ref elements id)))))
      (substring id (string-length prefix))))
  (cond
    [(not (member (fsh-step-name st) '("extension" "modifierExtension"))) st]
    [else
     (fsh-step (fsh-step-name st)
               (for/list ([b (in-list (fsh-step-brackets st))])
                 (define name (and (eq? (fsh-bracket-kind b) 'slice) (string? (fsh-bracket-value b)) (fsh-bracket-value b)))
                 (define slice (and name (not (hash-ref elements (string-append prefix name) #f))
                                    (let ([url (extension-url-of name)]) (and url (slice-typed-with url)))))
                 (if slice (fsh-bracket 'slice slice) b)))]))
;; extension-profile : element -> (listof url)   the profiles its first type names
(define (extension-profile el)
  (define ts (hash-ref el 'type '()))
  (if (pair? ts) (let ([p (hash-ref (car ts) 'profile '())]) (if (list? p) p '())) '()))
;; extension-url-of : name -> url|#f   what `extension[Name]` may name besides a slice: an alias, a
;; profile of this document, a url, an Extension in the packages
(define (extension-url-of name)
  (define r (resolve-alias name (current-aliases)))
  (cond [(hash-ref (current-profiles) r #f) => (lambda (p) (string-append (canonical-base) "/StructureDefinition/" (cdr p)))]
        [(regexp-match? #rx"^https?:" r) r]
        [else (external-canonical "StructureDefinition" r)]))
;; fill-nested-extension-urls : jsexpr mentions -> jsexpr   a named slice of an extension inside an
;; extension (`extension[USCoreRace].extension[ombCategory]`) gets its url from the enclosing
;; extension's definition: the slice's `url` (fixed), else the slice name
(define (fill-nested-extension-urls js mentions [elements (hash)] [type #f])
  (for/fold ([js js]) ([m (in-list mentions)])
    (define steps (car m))
    (define parent (walk js (drop-right steps 1)))
    (define parent-url (and (hash? parent) (hash-ref parent 'url #f)))
    (define entry (walk js steps))
    ;; the slice as the InstanceOf profile declares it (`Condition.bodySite.extension:laterality`)
    (define declared (and type (hash-ref elements (string-append type "." (string-join (map car steps) ".") ":" (cdr m)) #f)))
    (define declared-url (and declared (let ([pr (extension-profile declared)]) (and (pair? pr) (car pr)))))
    (cond
      [(not (and (hash? entry) (not (hash-has-key? entry 'url)))) js]
      [declared-url (update-at js steps (lambda (e) (hash-set e 'url declared-url)))]
      [(string? parent-url)
       (update-at js steps (lambda (e) (hash-set e 'url (or (nested-extension-url parent-url (cdr m)) (cdr m)))))]
      ;; under an element that is no extension (`multipleOr.extension[$cs-expectation]`): the name is
      ;; an alias, a url or an Extension
      [(extension-url-of (cdr m)) => (lambda (u) (update-at js steps (lambda (e) (hash-set e 'url u))))]
      [else js])))
;; nested-extension-url : extension-url slice -> url|#f   from the Extension's definition (this
;; document's, else the packages'): the element Extension.extension:<slice>.url, fixed
(define (nested-extension-url ext-url slice)
  (define sd (or ((current-profile-sd) ext-url)
                 (and (sd-index-available?) (resolve-canonical-raw "StructureDefinition" ext-url))))
  (define els (and (hash? sd) (append (hash-ref (hash-ref sd 'differential (hasheq)) 'element '())
                                      (hash-ref (hash-ref sd 'snapshot (hasheq)) 'element '()))))
  (define url-id (string-append "Extension.extension:" slice ".url"))
  (define slice-id (string-append "Extension.extension:" slice))
  (and (list? els)
       (or (for/or ([e (in-list els)]) (and (equal? (hash-ref e 'id #f) url-id) (hash-ref e 'fixedUri #f)))
           ;; a sub-extension typed with another Extension: its url is that extension's canonical
           (for/or ([e (in-list els)]) (and (equal? (hash-ref e 'id #f) slice-id)
                                            (let ([pr (extension-profile e)]) (and (pair? pr) (car pr))))))))
;; walk : jsexpr steps -> jsexpr|#f   down (name . index|#f) steps
;; a primitive's extensions live in its `_name` sibling: the walkers look there when `name` holds
;; no object (`multipleOr.extension[…]` is `_multipleOr.extension`)
(define (json-key js name)
  (define k (string->symbol name))
  (define v (and (hash? js) (hash-ref js k #f)))
  (if (or (hash? v) (and (list? v) (ormap hash? v))) k (let ([u (string->symbol (string-append "_" name))]) (if (and (hash? js) (hash-has-key? js u)) u k))))
(define (walk js steps)
  (for/fold ([j js]) ([st (in-list steps)])
    (define v (and (hash? j) (hash-ref j (json-key j (car st)) #f)))
    (cond [(and (list? v) (cdr st) (< (cdr st) (length v))) (list-ref v (cdr st))]
          [(list? v) (and (pair? v) (not (cdr st)) (car v))]
          [else v])))
;; update-at : jsexpr steps f -> jsexpr   f applied to the value at the steps
(define (update-at js steps f)
  (match steps
    ['() (f js)]
    [(cons (cons name idx) more)
     (define key (json-key js name))
     (define v (hash-ref js key #f))
     (cond [(list? v) (hash-set js key (for/list ([x (in-list v)] [i (in-naturals)]) (if (= i (or idx 0)) (update-at x more f) x)))]
           [(hash? v) (hash-set js key (update-at v more f))]
           [else js])]))
;; pinned-value : element -> jsexpr|#f   its fixed[x]/pattern[x]
(define (pinned-value e)
  (for/or ([(k v) (in-hash e)]) (and (regexp-match? #rx"^(fixed|pattern)" (symbol->string k)) v)))
(define (required? e)
  (let ([mn (hash-ref e 'min 0)]) (and (number? mn) (>= mn 1))))
;; required-in? : elements id -> boolean   the element's min, else (inside a slice) the unsliced
;; element's, else its datatype's own definition (`note.text`: an Annotation's text is 1..1, which
;; a profile that assigns it does not repeat)
(define (required-in? elements id)
  (define e (hash-ref elements id (hash)))
  (define plain (regexp-replace* #rx":[^.]+" id ""))
  (define unsliced (hash-ref elements plain (hash)))
  (cond [(hash-has-key? e 'min) (required? e)]
        [(hash-has-key? unsliced 'min) (required? unsliced)]
        [else (eq? (path-kind plain) 'single)]))
;; required-entry : elements id -> jsexpr|#f   the value SUSHI builds for a required element: its pin,
;; completed by its required children; #f when nothing below it is pinned
(define (required-entry elements id)
  (define own (pinned-value (hash-ref elements id (hash))))
  (define kids (required-children elements id))
  (cond [(and own (not (hash? own))) own]
        [(and (not own) (hash-empty? kids)) #f]
        [else (merge-missing (or own (hasheq)) kids)]))
;; required-children : elements id -> (hash field -> jsexpr)   the direct children of `id` that are
;; required and have a required-entry; a child's required named slices are its entries (in place of
;; the unsliced element's), a list when the child repeats; a choice's required TYPE slice
;; (`value[x]:valueIdentifier`, min 1 with a pinned child) is the entry under that type's own key
(define (required-children elements id)
  (define prefix (string-append id "."))
  (define groups                                     ; field -> (listof (cons slice|#f value))
    (for*/fold ([g (hash)]) ([(cid el) (in-hash elements)]
                             [rest (in-value (and (string-prefix? cid prefix) (substring cid (string-length prefix))))]
                             [m (in-value (and rest (regexp-match #px"^([A-Za-z]+(?:\\[x\\])?)(?::([^.]+))?$" rest)))]
                             #:when (and m (required-in? elements cid) (not (member (cadr m) '("extension" "modifierExtension" "id"))))
                             ;; a choice is held under a key: its type slice's name, else
                             ;; (narrowed to one type) the name that type gives it
                             [slot (in-value (cond [(not (regexp-match? #rx"\\[x\\]$" (cadr m))) (caddr m)]
                                                   [(caddr m) (caddr m)]
                                                   [else (let ([k (single-type-key el (substring (cadr m) 0 (- (string-length (cadr m)) 3)))])
                                                           (and k (symbol->string k)))]))]
                             #:when (or slot (not (regexp-match? #rx"\\[x\\]$" (cadr m))))
                             [v (in-value (required-entry elements cid))] #:when v)
      (hash-update g (cadr m) (lambda (l) (cons (cons slot v) l)) '())))
  (for*/hasheq ([(name vs) (in-hash groups)]
                [kv (in-list
                     (cond
                       [(regexp-match? #rx"\\[x\\]$" name)         ; one entry per type slice, under its key
                        (for/list ([sv (in-list vs)]) (cons (string->symbol (car sv)) (cdr sv)))]
                       [else
                        (define sliced (map cdr (sort (filter car vs) string<? #:key car)))
                        (define vals (if (pair? sliced) sliced (list (cdr (assf not vs)))))
                        (list (cons (string->symbol name) (if (repeats? elements (string-append id "." name)) vals (car vals))))]))])
    (values (car kv) (cdr kv))))
;; merge-missing : jsexpr jsexpr -> jsexpr   `a` with the keys only `b` has (objects, recursively)
(define (merge-missing a b)
  (if (and (hash? a) (hash? b))
      (for/fold ([a a]) ([(k v) (in-hash b)])
        (hash-set a k (if (hash-has-key? a k) (merge-missing (hash-ref a k) v) v)))
      a))
;; merge-pattern : jsexpr jsexpr -> jsexpr   `a` holding the pattern `b`: the keys only `b` has
;; (recursively), and a list `b` has entries of that no entry of `a`'s list contains go FIRST — a
;; pattern means "contains", and SUSHI puts the slice's codings ahead of the ones the instance wrote
;; (HRex's member-match: `class[+].type = #subplan` on the `group` slice's element -> [group, subplan])
(define (merge-pattern a b)
  (cond [(and (hash? a) (hash? b))
         (for/fold ([a a]) ([(k v) (in-hash b)])
           (hash-set a k (if (hash-has-key? a k) (merge-pattern (hash-ref a k) v) v)))]
        [(and (list? a) (list? b))
         (append (filter (lambda (x) (not (ormap (lambda (y) (json-subset? x y)) a))) b) a)]
        [else a]))
;; repeats? : elements id -> boolean   is the element at `id` written as a list? That is a fact of
;; the BASE definition, not of the profile: FHIR JSON writes an element that may repeat as a list
;; whatever a profile narrows it to (`* category 1..1` with an assigned value was written as one
;; object, which is no FHIR JSON; SUSHI writes `[ … ]`). So: the type's own definition (the
;; registered types), else the element's `base.max`, else its max.
(define (repeats? elements id)
  (define plain (regexp-replace* #rx":[^.]+" id ""))
  (define el (hash-ref elements plain #f))
  (define (many? mx) (cond [(equal? mx "*") #t]
                           [(and (string? mx) (string->number mx)) => (lambda (n) (> n 1))]
                           [else #f]))
  (define by-type (path-kind plain))
  (cond [by-type (eq? by-type 'list)]
        [(and el (hash? (hash-ref el 'base #f)) (string? (hash-ref (hash-ref el 'base) 'max #f)))
         (many? (hash-ref (hash-ref el 'base) 'max))]
        [else (many? (and el (hash-ref el 'max #f)))]))
;; path-kind : "Type.a.b" -> 'list | 'single | 'optional | #f   via the registered types: a list, one
;; required value, one optional value; #f where they do not say
(define (path-kind path)
  (define steps (string-split path "."))
  (define parent (cond [(< (length steps) 2) #f]
                       [(= (length steps) 2) (car steps)]
                       [else (element-fhir-type (string->symbol (car steps)) (string-join (drop-right (cdr steps) 1) "."))]))
  (and parent
       ;; (a type or an element the registered types do not have answers an unknown field type)
       (let-values ([(k ft) (field-info (string->symbol parent) (string->symbol (regexp-replace #rx"\\[x\\]$" (last steps) "")))])
         (cond [(equal? ft (vector 'unknown)) #f]
               [(eq? k 'list) 'list]
               [(eq? k 'single) 'single]
               [else 'optional]))))
(define (assign-required* js elements)
  (define type (hash-ref js 'resourceType))
  (define rx (pregexp (string-append "^" (regexp-quote type) "[.]([A-Za-z]+)(?::([^.]+))?$")))
  (define (sliced-required? field)
    (define p (string-append type "." field ":"))
    (for/or ([(id e) (in-hash elements)]) (and (string-prefix? id p) (required? e) (required-entry elements id) #t)))
  (define choice-rx (pregexp (string-append "^" (regexp-quote type) "[.]([A-Za-z]+\\[x\\](?::[^.]+)?)$")))
  (for/fold ([js js]) ([(id e) (in-hash elements)])
    (define m (regexp-match rx id))
    ;; a required choice the instance does not write, narrowed to one type or by its type slice
    ;; (`* value[x] 1..1`, `only Quantity`, a required fixed unit): the value under that type's key
    (define choice (and (not m) (required? e) (regexp-match choice-rx id)))
    (define choice-key (and choice (child-key e (cadr choice))))
    (define value (cond [m (and (required? e) (not (member (cadr m) '("extension" "modifierExtension" "id" "meta")))
                                (required-entry elements id))]
                        [choice-key (required-entry elements id)]
                        [else #f]))
    (cond
      [(not value) js]
      [choice-key (if (hash-has-key? js choice-key) js (hash-set js choice-key value))]
      [(caddr m)                                                ; a required slice
       (define field (string->symbol (cadr m)))
       (define cur (let ([v (hash-ref js field '())]) (if (list? v) v (list v))))
       (if (ormap (lambda (x) (json-subset? value x)) cur) js (hash-set js field (append cur (list value))))]
      [(hash-has-key? js (string->symbol (cadr m))) js]
      [(sliced-required? (cadr m)) js]                         ; its slices supply the entries
      [else
       (hash-set js (string->symbol (cadr m)) (if (repeats? elements id) (list value) value))])))
(define (json-subset? a b)
  (cond [(and (hash? a) (hash? b)) (for/and ([(k v) (in-hash a)]) (and (hash-has-key? b k) (json-subset? v (hash-ref b k))))]
        [(and (list? a) (list? b)) (for/and ([x (in-list a)]) (ormap (lambda (y) (json-subset? x y)) b))]
        [else (equal? a b)]))

(module+ test
  (require rackunit (only-in fhir/r5/schemas))
  ;; count-in: a choice member given by its extensions alone is there (SUSHI: IPS's
  ;; procedure-missing-performed), once however it is written
  (check-equal? (count-in (hasheq '_performedDateTime (hasheq 'extension '())) "performed[x]") 1)
  (check-equal? (count-in (hasheq 'performedDateTime "2020" '_performedDateTime (hasheq 'id "a"))
                          "performed[x]") 1)
  (check-equal? (count-in (hasheq 'performedDateTime "2020" 'performedPeriod (hasheq)) "performed[x]") 2)
  (check-equal? (count-in (hasheq 'status "done") "performed[x]") 0)
  ;; coerce: what an assigned FSH value becomes in the element's JSON
  (check-equal? (coerce (fsh-code "http://loinc.org#8480-6" "Systolic") (vector 'type 'Coding))
                (hasheq 'system "http://loinc.org" 'code "8480-6" 'display "Systolic"))
  (check-equal? (coerce (fsh-code "#final" #f) (vector 'prim "code")) "final")
  (check-equal? (coerce (fsh-code "Sys#completed" #f) (vector 'prim "code")) "completed")
  (check-equal? (coerce 2020 (vector 'prim "date")) "2020")
  (check-equal? (coerce 42 (vector 'prim "integer")) 42)
  ;; a UCUM unit names the unit by its code; `unit` (human-readable) only from a display (SUSHI)
  (check-equal? (coerce (fsh-quantity 120 "mm[Hg]" #f) (vector 'type 'Quantity))
                (hasheq 'value 120 'code "mm[Hg]" 'system "http://unitsofmeasure.org"))
  (check-equal? (coerce (fsh-quantity 120 "mm[Hg]" "mmHg") (vector 'type 'Quantity))
                (hasheq 'value 120 'unit "mmHg" 'code "mm[Hg]" 'system "http://unitsofmeasure.org"))
  (check-equal? (coerce (fsh-reference "Patient/1" "Ann") (vector 'type 'Reference)) (hasheq 'reference "Patient/1" 'display "Ann"))
  ;; a code into a Quantity is its system and code, the display the unit; a coded quantity unit likewise
  (check-equal? (coerce (fsh-code "http://snomed.info/sct#428673006" "tablet") (vector 'type 'Quantity))
                (hasheq 'system "http://snomed.info/sct" 'code "428673006" 'unit "tablet"))
  (check-equal? (coerce (fsh-quantity 1 "http://snomed.info/sct#428673006" "tablet") (vector 'type 'Quantity))
                (hasheq 'value 1 'system "http://snomed.info/sct" 'code "428673006" 'unit "tablet"))
  (check-equal? (coerce (fsh-quantity 40 "mg" #f) (vector 'type 'Quantity))
                (hasheq 'value 40 'code "mg" 'system "http://unitsofmeasure.org"))
  ;; `system|version#code`: the version is the coding's
  (check-equal? (coerce (fsh-code "http://terminology.hl7.org/CodeSystem/v2-0360|2.7#MD" "Doctor of Medicine") (vector 'type 'Coding))
                (hasheq 'system "http://terminology.hl7.org/CodeSystem/v2-0360" 'version "2.7" 'code "MD" 'display "Doctor of Medicine"))
  ;; walking and updating a resource by (name . index) steps
  (define js (hasheq 'extension (list (hasheq 'url "http://x/race" 'extension (list (hasheq 'valueCoding (hasheq 'code "a")) (hasheq 'valueString "s"))))))
  (check-equal? (walk js '(("extension" . 0) ("extension" . 1))) (hasheq 'valueString "s"))
  (check-equal? (walk js '(("extension" . 0))) (car (hash-ref js 'extension)))
  (check-false (walk js '(("extension" . 3))))
  (check-equal? (hash-ref (walk (update-at js '(("extension" . 0) ("extension" . 1)) (lambda (e) (hash-set e 'url "text"))) '(("extension" . 0) ("extension" . 1))) 'url) "text")
  ;; a nested slice whose parent extension has a url gets the slice's name when no definition says otherwise
  (define filled (fill-nested-extension-urls js (list (cons '(("extension" . 0) ("extension" . 1)) "text"))))
  (check-equal? (hash-ref (walk filled '(("extension" . 0) ("extension" . 1))) 'url) "text")
  (check-equal? (coerce #t (vector 'prim "boolean")) #t)
  ;; merge-pattern: a pattern's codings the element lacks go first; present ones are not repeated
  (define group (hasheq 'code "group" 'system "http://x"))
  (check-equal? (merge-pattern (hasheq 'type (hasheq 'coding (list (hasheq 'code "subplan" 'system "http://x"))) 'value "P7")
                               (hasheq 'type (hasheq 'coding (list group))))
                (hasheq 'type (hasheq 'coding (list group (hasheq 'code "subplan" 'system "http://x"))) 'value "P7"))
  (check-equal? (merge-pattern (hasheq 'type (hasheq 'coding (list (hasheq 'code "group" 'system "http://x" 'display "G"))))
                               (hasheq 'type (hasheq 'coding (list group)) 'value "x"))
                (hasheq 'type (hasheq 'coding (list (hasheq 'code "group" 'system "http://x" 'display "G"))) 'value "x"))
  ;; instance-base: a base type stays, a local profile goes to its parent, chains end at the base
  (check-equal? (instance-base "Patient" (hash)) "Patient")
  (check-equal? (instance-base "MyPatient" (hash "MyPatient" (cons "Patient" "my-patient"))) "Patient")
  (check-equal? (instance-base "Deeper" (hash "Deeper" (cons "MyPatient" "deeper") "MyPatient" (cons "Patient" "my-patient"))) "Patient"))
