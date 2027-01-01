#lang racket/base

;;; check.rkt — `raco fsh check`: an FSH project end to end, saying WHERE IN THE FSH each problem is.
;;;
;;; The loop a spec author (or an agent) iterates against: compile the project (fsh/project: parse
;;; and rule-level diagnostics), validate every example it defines against the profiles it defines
;;; (conformance/validate, in the package context the compiler used: the project's own artifacts,
;;; its dependencies, core), and — when a CapabilityStatement is named — generate the server from the
;;; packed project and report the requirements it does not meet (fhir-server's store/ig-server gaps,
;;; loaded on demand: fsh depends on fhir-validation, not on the server).
;;;
;;; A validation issue speaks FHIR (`Observation.component.code minimum required = 1`); here it is
;;; traced to the FSH that produced it: positioned at the instance rule that wrote that element (else
;;; the instance's header), and naming the profile rule that constrains it when one does.
;;;
;;; check-fsh-project : dir [#:capability id] -> check-report
;;;   never exits; everything is a fhir/diagnostic (lang 'fsh, phase 'compile | 'validate | 'server)

(require (only-in fhir/core/r5/codes code:issue-severity)
         (only-in fhir/core/r4/codes code:conformance-expectation)
         racket/contract racket/list racket/string racket/file racket/path
         "context-hint.rkt"
         (only-in fhir/diagnostic diagnostic diagnostic-severity diagnostic-loc loc-source loc-line loc-column attached-loc)
         (only-in fhir/sd/sd-index current-sd-packages)
         (only-in fhir/conformance/validate validate-issues issue-severity issue-path issue-msg)
         (only-in fhir/serialize/read-json strip-jnum)
         (only-in "pack.rkt" pack-package!)
         (only-in "ig-config.rkt" parse-ig-config)
         (only-in "ig.rkt" ig-diagnostics)
         (only-in "project.rkt" find-config compile-project pack-project! project-artifacts project-diagnostics project-located
                  project-sd-packages project-config project-texts project-maps project-missing)
         (only-in "compile.rkt" rule-path-of instance-id required-element-diagnostic?)
         (only-in "parser/ast.rkt" fsh-instance? fsh-instance-name fsh-instance-metadata fsh-instance-rules
                  fsh-profile? fsh-profile-name fsh-profile-metadata fsh-profile-rules
                  rule-assign? rule-assign-path rule-path? rule-path-path
                  rule-card? rule-add-element? rule-binding? rule-only? rule-contains? rule-obeys?))

(provide
 (struct-out check-report)
 (contract-out
  [check-fsh-project (->* (path-string?) (#:capability (or/c string? #f) #:canonical (or/c string? #f)
                                          #:fhir-version (or/c string? #f) #:packages (listof path-string?)
                                          #:profiles (hash/c string? (listof string?))
                                          #:context (listof path-string?)
                                          #:files (or/c (listof path-string?) #f))
                          check-report?)]
  [trace-rule        (->* (list? string?) (#:exact? any/c #:slice (or/c string? #f)) (or/c any/c #f))]))

;; A check-report: every diagnostic (compile first, then validation, then server), the source texts
;; (for excerpts), the counts, and the compiled artifacts.
;; missing : (listof (cons package-id version))   the dependencies sushi-config.yaml names that no
;; package at hand provides (their profiles do not resolve)
(struct check-report (diagnostics texts examples invalid artifacts missing) #:transparent)

(define (check-fsh-project dir #:capability [capability #f] #:canonical [canonical #f] #:fhir-version [fhir-version #f]
                           #:packages [packages '()] #:profiles [required (hash)] #:context [context '()]
                           #:files [files #f])
  (define p (compile-project dir #:canonical canonical #:fhir-version fhir-version #:packages packages #:context context
                             #:files files))
  ;; an instance without an element its profile requires: the validator says so, traced to the rules
  (define compile-diags (filter (lambda (d) (not (required-element-diagnostic? d))) (project-diagnostics p)))
  (define-values (examples invalid validation-diags) (validate-examples p required))
  (define map-diags (check-maps p examples))
  (define server-diags (if capability (server-gaps p capability) '()))
  (define guide-file (let ([f (find-config dir)]) (and f (shown-path f))))
  (define guide-text (and guide-file (file->string guide-file)))
  (check-report (append (if guide-text (guide-mistakes guide-text guide-file) '())
                        (map (lambda (d) (with-context-hint d dir context)) (append compile-diags validation-diags map-diags server-diags)))
                (if guide-text (hash-set (project-texts p) (path->string guide-file) guide-text) (project-texts p))
                (length examples)
                invalid
                (project-artifacts p)
                (project-missing p)))

;; shown-path : path -> path   a file under the current directory by its path from there
(define (shown-path f)
  (define r (find-relative-path (simplify-path (path->complete-path (current-directory))) (simplify-path (path->complete-path f))))
  (if (and (relative-path? r) (not (regexp-match? #rx"^[.][.]" (path->string r)))) r f))

;; guide-mistakes : string path -> diagnostics   what sushi-config.yaml says wrongly, at its line. What it
;; leaves out is not a mistake here (an error at the file's first line: no `id`, say): a folder may
;; hold one only to give its canonical.
(define (guide-mistakes text file)
  (filter (lambda (d) (and (eq? (diagnostic-severity d) 'error)
                           (let ([l (diagnostic-loc d)]) (not (equal? (list (loc-line l) (loc-column l)) '(1 1))))))
          (ig-diagnostics text file)))

;; ---- the project's maps, against its structures ----------------------------------------------------
;; check-maps : project examples -> diagnostics   each map (fml/project, loaded on demand) checked in
;; the package context the compile used, the project's own artifacts first: element paths against the
;; structures, then the examples of its source structure transformed and validated against its target
(define (check-maps p examples)
  (define maps (project-maps p))
  (define check (and (pair? maps) (with-handlers ([exn:fail? (lambda (_) #f)]) (dynamic-require 'fml/project 'check-project-map))))
  (cond
    [(not check) '()]
    [else
     (define artifacts (project-artifacts p))
     (define profiles (filter (lambda (a) (equal? (hash-ref a 'resourceType #f) "StructureDefinition")) artifacts))
     (define tmp (make-temporary-directory "fsh-check-~a"))
     (define own (artifacts-package! tmp (project-config p) artifacts))
     (define ds
       (parameterize ([current-sd-packages (cons own (project-sd-packages p))])
         (append* (for/list ([m (in-list maps)])
                    (check (cdr m) (map strip-jnum examples) profiles #:source (car m))))))
     (delete-directory/files tmp #:must-exist? #f)
     ds]))

;; ---- validation, traced to the FSH ----------------------------------------------------------------

;; validate-examples : project -> (values examples invalid-count diagnostics)
;; the instances the package would carry as examples (Usage #example, the default), each validated
;; against its base type, the profiles it claims and the ones `required` names for its type (a
;; workspace's constraints: workspace.yaml `profiles`), the project's own artifacts first in context
(define (validate-examples p [required (hash)])
  (define located (project-located p))
  (define artifacts (project-artifacts p))
  (define instances                                  ; id -> (listof (entity . loc)), in project order
    (for/fold ([h (hash)]) ([l (in-list located)] #:when (fsh-instance? (car l)))
      (hash-update h (instance-id (car l)) (lambda (ls) (append ls (list l))) '())))
  (define profiles                                   ; canonical url and id -> (entity . loc)
    (for*/hash ([l (in-list located)] #:when (fsh-profile? (car l))
                [a (in-value (findf (lambda (a) (and (equal? (hash-ref a 'resourceType #f) "StructureDefinition")
                                                     (equal? (hash-ref a 'id #f) (profile-id (car l)))))
                                    artifacts))]
                #:when a
                [k (in-list (list (hash-ref a 'url "") (profile-id (car l))))])
      (values k l)))
  ;; the FSH instance an artifact came from: by id; an instance of a logical model carries no id,
  ;; so it is matched by the model it is an InstanceOf (its resourceType)
  (define (logical-instance-of a)
    (for/first ([l (in-list located)]
                #:when (and (fsh-instance? (car l))
                            (let ([io (assoc 'instanceOf (fsh-instance-metadata (car l)))])
                              (and io (equal? (cdr io) (hash-ref a 'resourceType #f))))))
      l))
  ;; two instances with one id (a duplicate, reported apart) are told apart by order: the k-th
  ;; artifact with an id is the k-th instance with it (both instances' errors went to the later file)
  (define pairs                                      ; (artifact . (entity . loc)), each artifact once
    (for/fold ([pairs '()] [seen (hash)] #:result (reverse pairs)) ([a (in-list artifacts)])
      (define id (hash-ref a 'id #f))
      (define ls (and id (hash-ref instances id #f)))
      (cond [ls (define k (hash-ref seen id 0))
                (values (cons (cons a (list-ref ls (min k (sub1 (length ls))))) pairs) (hash-set seen id (add1 k)))]
            [(logical-instance-of a) => (lambda (l) (values (cons (cons a l) pairs) seen))]
            [else (values pairs seen)])))
  (define (instance-for a) (cond [(assq a pairs) => cdr] [else #f]))
  (define examples
    (for/list ([pr (in-list pairs)]
               #:unless (equal? (usage-of (cadr pr)) "#definition"))
      (car pr)))
  (define tmp (make-temporary-directory "fsh-check-~a"))
  (define own (artifacts-package! tmp (project-config p) artifacts))
  (define per-example
    (parameterize ([current-sd-packages (cons own (project-sd-packages p))])
      (for/list ([a0 (in-list examples)])
        (define a (claiming a0 (hash-ref required (hash-ref a0 'resourceType "") '())))
        (for/list ([i (in-list (validate-issues (strip-jnum a)))]
                   #:when (member (issue-severity i) (list (code:issue-severity "error") (code:issue-severity "fatal")
                                                  (code:issue-severity "warning"))))
          (issue->diagnostic i a (instance-for a0) profiles)))))   ; a0: the artifact as compiled (a claims more)
  (delete-directory/files tmp #:must-exist? #f)
  (values examples
          (for/sum ([ds (in-list per-example)]) (if (ormap (lambda (d) (eq? (diagnostic-severity d) 'error)) ds) 1 0))
          (append* per-example)))

;; claiming : resource (listof canonical) -> resource   the resource also claiming those profiles
(define (claiming r urls)
  (cond
    [(null? urls) r]
    [else
     (define meta (let ([m (hash-ref r 'meta #f)]) (if (hash? m) m (hasheq))))
     (define claimed (let ([p (hash-ref meta 'profile '())]) (if (list? p) p '())))
     (hash-set r 'meta (hash-set meta 'profile (append claimed (filter (lambda (u) (not (member u claimed))) urls))))]))

;; issue->diagnostic : issue resource (entity . loc) profiles -> diagnostic
(define (issue->diagnostic i res inst profiles)
  (define path (issue-path i))
  ;; an issue about one slice's entry ("… in slice 'diastolic' …") is traced among that slice's rules
  (define slice (let ([m (regexp-match #px"slice '([^']+)'" (issue-msg i))]) (and m (cadr m))))
  ;; an invariant broken at the resource names what it found (`… (found value.ofType(Quantity) = 300 '/min')`):
  ;; the rule that wrote that element is where the problem is
  ;; (`… (found component[0].valueQuantity = 20 'kPa')`: the rule writing that very path first, as
  ;; written; "found no …" is about what is missing, which no rule wrote)
  (define found (let ([m (regexp-match #px"[(]found (?!no )([A-Za-z][A-Za-z0-9_.\\[\\]]*)" (issue-msg i))]) (and m (cadr m))))
  (define rules (fsh-instance-rules (car inst)))
  (define rule (or (and found (not (string-contains? path "."))
                        (or (findf (lambda (r) (let ([rp (rule-path-string r)]) (and rp (string-prefix? rp found)))) rules)
                            (trace-rule rules (string-append path "." (regexp-replace* #px"\\[[0-9]+\\]" found "")) #:slice slice)))
                   (and (not (regexp-match? #px"[(]found no " (issue-msg i))) (trace-rule rules path #:slice slice))))
  (define at (or (and rule (attached-loc rule)) (cdr inst)))
  (define prof-note
    (for*/or ([url (in-list (let ([m (hash-ref res 'meta #f)]) (if (hash? m) (hash-ref m 'profile '()) '())))]
                 [pl (in-value (hash-ref profiles url #f))] #:when pl)
      ;; only the rules that impose the kind of constraint broken: a cardinality for a minimum, a
      ;; binding for a value set, an assignment for a pattern, an `only` for a type — a bad date
      ;; or a core binding is not the profile's (it cited `* gender 1..1` for "femme")
      (define kinds (constraint-kinds (issue-msg i)))
      (define pr (and kinds (trace-rule (filter (lambda (r) (ormap (lambda (k?) (k? r)) kinds)) (fsh-profile-rules (car pl)))
                                        path #:exact? #t #:slice slice)))
      (define pl-loc (and pr (attached-loc pr)))
      (and pl-loc (format " (constrained by profile ~a at ~a)" (fsh-profile-name (car pl)) (loc-text pl-loc at)))))
  ;; a required element nothing wrote: no rule of the instance writes it, which is why it is at the header
  (define unwritten
    (let ([m (regexp-match #px"^[A-Z][A-Za-z]*[.]([a-z][A-Za-z]*)(?:\\[x\\])?$" path)])
      (if (and (not rule) m (regexp-match? #rx"minimum required" (issue-msg i)))
          (format " (no rule of ~a writes `~a`)" (fsh-instance-name (car inst)) (cadr m))
          "")))
  (diagnostic 'fsh 'validate (if (equal? (issue-severity i) (code:issue-severity "warning")) 'warning 'error)
              (format "instance ~a: ~a: ~a~a~a" (fsh-instance-name (car inst)) path (issue-msg i) unwritten (or prof-note ""))
              at))
;; constraint-kinds : issue-message -> (listof rule-predicate) | #f   the profile rules that could have
;; imposed what the message says was broken; #f when no profile rule does (a value's format)
(define (constraint-kinds msg)
  (cond [(regexp-match? #rx"minimum required|maximum allowed|max allowed|cardinality" msg) (list rule-card? rule-add-element?)]
        [(regexp-match? #rx"value set|binding" msg) (list rule-binding?)]
        [(regexp-match? #rx"pattern|fixed value|does not match" msg) (list rule-assign?)]
        [(regexp-match? #rx"not allowed in slice|is not allowed|type" msg) (list rule-only? rule-contains?)]
        [(regexp-match? #rx"slice" msg) (list rule-contains? rule-card?)]
        [(regexp-match? #rx"^[a-z][a-z0-9-]*: " msg) (list rule-obeys?)]       ; an invariant's key
        [else #f]))

;; loc-text : loc loc -> string   where a profile rule is, said from where the problem is: "line 12"
;; in the same file, else the file relative to the problem's directory ("profiles.fsh:12:3")
(define (loc-text l from)
  (define (dir-of s) (let-values ([(d _n _x) (split-path (path->complete-path s))]) d))
  (cond
    [(not l) "?"]
    [(and from (equal? (loc-source l) (loc-source from))) (format "line ~a" (loc-line l))]
    [else
     (define src (loc-source l))
     ;; named as the problem's own file is: from the current directory (`fsh/intake.fsh:8:3`), not
     ;; from the problem's directory (`../fsh/intake.fsh`, which read as a path from nowhere)
     (define shown (if src
                       (let ([r (path->string (find-relative-path (simplify-path (current-directory)) (simplify-path (path->complete-path src))))])
                         (if (regexp-match? #rx"^[.][.]/[.][.]/" r) (path->string (simplify-path (path->complete-path src))) r))
                       src))
     (format "~a:~a:~a" shown (loc-line l) (loc-column l))]))

;; trace-rule : rules issue-path [#:exact? b] -> rule|#f
;; the rule whose FSH path best matches a validator path. `Observation.component.code` drops its
;; type root to `component.code`; a rule path drops brackets (`component[tumorSize].valueQuantity` ->
;; `component.valueQuantity`). The rule sharing the longest leading run of steps wins (the first
;; such rule). A path rooted at a datatype (`Timing.repeat.periodUnit`, the validator inside a nested
;; type) matches anywhere in a rule path. #:exact? (for profiles) wants the rule to name the element
;; itself or its parent, not a sibling. #:slice names the slice the issue is about: the rules that
;; address it (`component[diastolic]…`) are preferred when any matches.
(define (trace-rule rules issue-path #:exact? [exact? #f] #:slice [slice #f])
  (define segs (string-split issue-path "."))
  (define rooted-at-datatype? (and (pair? segs) (regexp-match? #px"^[A-Z]" (car segs))
                                   (not (resource-like? (car segs)))))
  (define want (map normalise-step (if (pair? segs) (cdr segs) '())))
  (define scored
    (for*/list ([r (in-list rules)]
                [rp (in-value (rule-path-string r))] #:when rp
                [steps (in-value (map normalise-step (string-split (path-without-brackets rp) ".")))]
                [s (in-value (if rooted-at-datatype? (infix-score want steps) (prefix-score want steps)))]
                #:when (and (> s 0) (or (not exact?) (>= s (max 1 (sub1 (length want)))))))
      (cons s r)))
  (define in-slice (if slice
                       (filter (lambda (p) (string-contains? (rule-path-string (cdr p)) (string-append "[" slice "]"))) scored)
                       '()))
  (define candidates (if (pair? in-slice) in-slice scored))
  (and (pair? candidates)
       (let ([best (apply max (map car candidates))])
         (cdr (findf (lambda (p) (= (car p) best)) candidates)))))

;; a validator path is rooted at the resource type for the resource's own elements; at a datatype
;; (`Timing`, `Quantity`) when it recurses into one
(define datatype-roots
  '("Timing" "Quantity" "CodeableConcept" "Coding" "Identifier" "Reference" "Period" "Range" "Ratio"
    "HumanName" "Address" "ContactPoint" "Annotation" "Attachment" "Dosage" "Meta" "Narrative"
    "Extension" "SampledData" "Money" "Duration" "Age" "Count" "Distance" "Signature"))
;; resource-like? : string -> boolean   the first step of a validator path names a resource
(define (resource-like? t) (not (member t datatype-roots)))

(define (rule-path-string r)
  (cond [(rule-assign? r) (rule-assign-path r)]
        [(rule-path? r) (rule-path-path r)]
        [else (rule-path-of r)]))
(define (path-without-brackets p) (regexp-replace* #px"\\[[^\\]]*\\]" p ""))
;; `valueQuantity` and `value[x]` both name the choice element `value`
(define (normalise-step s)
  (cond [(regexp-match #px"^(value|effective|onset|abatement|deceased|multipleBirth|occurrence|performed|serviced|timing|asNeeded|medication|item|answer|product|rate|dose)[A-Z]" s)
         => cadr]
        [else (regexp-replace #px"\\[x\\]$" s "")]))
(define (prefix-score want steps)
  (let loop ([w want] [s steps] [n 0])
    (if (and (pair? w) (pair? s) (equal? (car w) (car s))) (loop (cdr w) (cdr s) (add1 n)) n)))
;; the issue's steps as a contiguous run inside the rule path
(define (infix-score want steps)
  (for/fold ([best 0]) ([i (in-range (length steps))])
    (max best (prefix-score want (drop steps i)))))

(define (profile-id e)
  (let ([m (assoc 'id (fsh-profile-metadata e))]) (if m (cdr m) (fsh-profile-name e))))
(define (usage-of e) (let ([u (assoc 'usage (fsh-instance-metadata e))]) (and u (cdr u))))

;; artifacts-package! : dir config|#f artifacts -> path   the project's artifacts as a package the SD
;; index reads (its own profiles and extensions resolve before any dependency's)
(define (artifacts-package! dir cfg artifacts)
  (define out (build-path dir "project.tgz"))
  ;; (no guide file: the config of an empty one — a positional `ig-config` here broke each time the
  ;; struct grew a field)
  (pack-package! out (or cfg (parse-ig-config "")) artifacts (hash))
  out)

;; ---- the server generated from the packed project -------------------------------------------------
;; server-gaps : project capability -> diagnostics   one warning per unmet requirement of that
;; CapabilityStatement (SHALL as error)
(define (server-gaps p capability)
  (with-handlers ([exn:fail:filesystem:missing-module?
                   (lambda (_) (list (diagnostic 'fsh 'server 'error
                                                 "--capability needs the server: raco pkg install fhir-server" #f)))])
    (if (project-config p)
        (server-gaps* p capability)
        ;; the server is generated from the project's package, which sushi-config.yaml describes
        (list (diagnostic 'fsh 'server 'error
                          "--capability needs the project's sushi-config.yaml: the server is generated from the project packed as a package (id, version, dependencies)" #f)))))
(define (server-gaps* p capability)
  (define make-ig-server (dynamic-require 'fhir/store/ig-server 'make-ig-server))
  (define gap->list (dynamic-require 'fhir/store/ig-server 'gap->list))
  (define ig-server-gaps (dynamic-require 'fhir/store/ig-server 'ig-server-gaps))
  (define open-fhir-store (dynamic-require 'fhir/store/fhir-sqlite 'open-fhir-store))
  (define close-fhir-store (dynamic-require 'fhir/store/fhir-sqlite 'close-fhir-store))
  (define dir (make-temporary-directory "fsh-check-~a"))
  (define tgz (build-path dir "package.tgz"))
  (pack-project! p tgz)
  (define store (open-fhir-store (build-path dir "store.db")))
  (define cs-loc
    (for/first ([l (in-list (project-located p))]
                #:when (and (fsh-instance? (car l)) (member capability (list (instance-id (car l)) (fsh-instance-name (car l))))))
      (cdr l)))
  (define diags
    (for/list ([g (in-list (ig-server-gaps (make-ig-server store tgz #:capability capability)))])
      (define parts (gap->list g))           ; type what name expectation reason
      (diagnostic 'fsh 'server (if (equal? (list-ref parts 3) (code:conformance-expectation "SHALL")) 'error 'warning)
                  (format "~a: ~a ~a ~a not met: ~a" capability (list-ref parts 3) (list-ref parts 0)
                          (list-ref parts 2) (list-ref parts 4))
                  cs-loc)))
  (close-fhir-store store)
  (delete-directory/files dir #:must-exist? #f)
  diags)

(module+ test
  (require rackunit fsh/parser/ast)
  ;; tracing a validator path to the rule that wrote it
  (define rules (list (rule-assign "status" 'v #f)
                      (rule-assign "component[tumorSize].valueQuantity" 'v #f)
                      (rule-assign "component[tumorSize].code" 'v #f)
                      (rule-assign "dosageInstruction.timing.repeat.periodUnit" 'v #f)))
  (check-equal? (rule-assign-path (trace-rule rules "Observation.component.valueQuantity")) "component[tumorSize].valueQuantity")
  (check-equal? (rule-assign-path (trace-rule rules "Observation.component.value[x]")) "component[tumorSize].valueQuantity")
  (check-equal? (rule-assign-path (trace-rule rules "Observation.component.code")) "component[tumorSize].code")
  (check-equal? (rule-assign-path (trace-rule rules "Timing.repeat.periodUnit")) "dosageInstruction.timing.repeat.periodUnit")
  (check-false (trace-rule rules "Observation.subject"))
  ;; an issue about one slice's entry goes to that slice's rule
  (define bp (list (rule-assign "component[systolic].valueQuantity" 'v #f) (rule-assign "component[diastolic].valueString" 'v #f)))
  (check-equal? (rule-assign-path (trace-rule bp "Observation.component.value[x]" #:slice "diastolic")) "component[diastolic].valueString")
  (check-equal? (rule-assign-path (trace-rule bp "Observation.component.value[x]")) "component[systolic].valueQuantity")
  ;; profiles: the element itself (or its parent), not a sibling
  (check-false (trace-rule (list (rule-assign "component.code" 'v #f)) "Observation.component.interpretation.text" #:exact? #t)))
