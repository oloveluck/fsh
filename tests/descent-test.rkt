#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt, brag's port of SUSHI's FSH.g4).
;;;
;;; The law: for every list of tokens, the parser brag builds from grammar.rkt gives the tree the
;;; hand-written parser gives, or refuses at the token it refuses at (the end of the tokens counted
;;; as one). It is held at three levels:
;;;   - one token list as brag's parser is given it — an entity's header, the header with each of
;;;     its rules, and a short entity whole — once for each sequence of token types;
;;;   - an entity (its tokens, as parse.rkt splits a document): the parser's answer, and the
;;;     published grammar's read rule by rule (brag's parser is superlinear in an entity's length);
;;;   - a document: `parse-fsh-doc/diagnostics` with the parser and with the published grammar in its
;;;     place give the same entities, each rule at the same place, and the same diagnostics.
;;; Texts: every .fsh file the repository vendors (IPS, mCODE, Genomics Reporting, Plan-Net, HRex,
;;; the SUSHI golden corpus), SUSHI's 515 importer texts (as written and left-aligned), every FSH
;;; block of guide.md and ig-guide.md; every value form in every place a value stands; entities
;;; grown from the grammar's productions, one in four broken (seeded); a group for each form the
;;; grammar reads two ways, or needs more than a token to decide; every entity of those with one
;;; token removed, doubled, swapped with the next or replaced; token soups; and EVERY sequence of
;;; one token of each kind, up to two tokens long after each entity's keyword and after the `*` of a
;;; rule of each kind of entity, and longer over the kinds of token a rule of that entity holds.
;;; (How brag's parser is asked where it refuses is checked too: two ways, one answer.)
;;; One form is read otherwise than brag's parser reads it, on purpose (`as-published`, below): the
;;; test names it and counts it.
;;; Last: a program that parses FSH has loaded neither grammar.rkt nor brag's parser.

(require rackunit racket/runtime-path racket/file racket/list racket/string racket/match json
         (only-in brag/support token token-struct? token-struct-type token-struct-val token-struct-skip?)
         (only-in fhir/diagnostic attached-loc)
         (only-in "../parser/lexer.rkt" tokenize)
         (only-in "../parser/ast.rkt" code-tok entity-rules)
         (only-in "../parser/descent.rkt" descend-entity refused refused? refused-at)
         (only-in "../parser/parse.rkt" parse-fsh-doc/diagnostics)
         (submod "../parser/parse.rkt" grammar))

(define-runtime-path here ".")
(define-runtime-path vendor "vendor")
(define-runtime-path grammar-file "../parser/grammar.rkt")

;; ---- tokens and entities -------------------------------------------------------------------------
;; reals : String -> (listof Token) | #f   the text's tokens without spaces and comments (#f: it
;; does not lex)
(define (reals s)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define next (tokenize (open-input-string s)))
    (let loop ()
      (define t (next))
      (cond [(or (void? t) (eof-object? t)) '()] [(token-struct-skip? t) (loop)] [else (cons t (loop))]))))
(define entity-start-types
  '(KW_ALIAS KW_PROFILE KW_EXTENSION KW_INSTANCE KW_INVARIANT KW_VALUESET KW_CODESYSTEM KW_RULESET KW_MAPPING KW_LOGICAL KW_RESOURCE))
(define (type-of t) (token-struct-type t))
;; entities : (listof Token) -> (listof (listof Token))   split as parse.rkt splits a document,
;; without the parameterized RuleSet definitions (captured raw, not parsed)
(define (entities ts)
  (define chunks
    (let loop ([ts ts] [cur '()] [acc '()])
      (cond [(null? ts) (reverse (if (null? cur) acc (cons (reverse cur) acc)))]
            [(and (memq (type-of (car ts)) entity-start-types) (pair? cur)) (loop (cdr ts) (list (car ts)) (cons (reverse cur) acc))]
            [else (loop (cdr ts) (cons (car ts) cur) acc)])))
  (filter (lambda (ch) (not (and (>= (length ch) 2) (eq? (type-of (car ch)) 'KW_RULESET)
                                 (eq? (type-of (cadr ch)) 'PARAM_RULESET_REFERENCE))))
          chunks))
;; header+rules : (listof Token) -> (listof (listof Token))   the header, then the header with each
;; rule; and the entity whole when it is short and has several rules (brag's parser reads it in one)
(define (header+rules ch)
  (define groups (let loop ([ts ch] [cur '()] [acc '()])
                   (cond [(null? ts) (reverse (cons (reverse cur) acc))]
                         [(eq? (type-of (car ts)) 'STAR) (loop (cdr ts) (list (car ts)) (cons (reverse cur) acc))]
                         [else (loop (cdr ts) (cons (car ts) cur) acc)])))
  (filter pair?
          (append (list (car groups))
                  (for/list ([g (in-list (cdr groups))]) (append (car groups) g))
                  (if (and (> (length groups) 2) (<= (length ch) 40)) (list ch) '()))))

;; ---- the two answers ------------------------------------------------------------------------------
;; An Answer is a Datum (the tree), or a Nat (the index of the token refused).
;; hand : (listof Token) -> Answer   the parser's
(define (hand ts) (let ([r (descend-entity ts)]) (if (refused? r) (refused-at r) r)))
;; a Refused as an Answer
(define (answer r) (if (refused? r) (refused-at r) r))

;; The one form where the parser's reading is not brag's. The grammar reads
;;     * codes from valueset A and B and system and where and x
;; two ways: the value sets A, B, `system`, `where` and x (every `and` one more name) — or the value
;; sets A and B, the system named `and`, filtered `where and x` (a filter named `and`, its operator
;; x). brag's parser tries the two side by side and answers the one that finishes first: the second
;; when the names before `and system` are odd in number, the first when they are even. That is no
;; rule of the language. The official grammar (FSH.g4, read by ANTLR, as SUSHI does) takes the
;; names for as long as they go on, so the reading is the first, always. No guide writes the form.
;; as-published : Datum -> Datum   brag's datum with that form, where brag read it the second way,
;; as the first
(define (as-published d)
  (let walk ([d d])
    (match d
      [(list 'vsFilterComponent codes
             (list 'vsComponentFrom from (list 'vsFromValueset vs names ...) "and" (list 'vsFromSystem "system" (list 'name "and")))
             "where"
             (list 'vsFilterList (list 'vsFilterDefinition (list 'name "and") (list 'vsFilterOperator (? name-text? x)))))
       (list 'vsFilterComponent codes
             (list 'vsComponentFrom from `(vsFromValueset ,vs ,@names "and" (name "system") "and" (name "where") "and" (name ,x))))]
      [(? pair?) (map walk d)]
      [_ d])))
;; name-text? : Any -> Boolean   the text of an operator that is a name too (`=` is not)
(define (name-text? x) (and (string? x) (not (string=? x "="))))
;; published : (listof Token) -> Answer   the published grammar's reading of one token list
(define (published ts) (let ([d (brag-reading ts)]) (if (pair? d) (as-published d) d)))
;; published-entity : EntityReader   the published grammar's reading of an entity, rule by rule
(define (published-entity ts) (let ([d (brag-entity ts)]) (if (pair? d) (as-published d) d)))
;; brag-otherwise : the token lists (one of each sequence of types) brag's parser read the second way
(define brag-otherwise (make-hash))
;; document : (String -> (values entities diagnostics)) String -> Any   the entities with where each
;; and each of its rules is written, and the diagnostics; a failure as its message
(define (document read s)
  (with-handlers ([exn:fail? (lambda (e) (list 'raised (exn-message e)))])
    (define-values (es ds) (read s #:source "t.fsh"))
    (list (for/list ([e (in-list es)])
            (list (car e) (cdr e) (map attached-loc (or (entity-rules (car e)) '()))))
          ds)))

;; A Tally is (tally docs entities read lists lists-read disagreements): the texts compared, their
;; entities, those both read, the token lists compared (one of each sequence of types), those both
;; read, and every disagreement.
(struct tally (docs entities read lists lists-read disagreements) #:transparent)
(define empty-tally (tally 0 0 0 0 0 '()))
(define seen-shapes (make-hash))                         ; the token lists compared so far, by their types

;; compare : (listof String) -> Tally   every text both ways, at the three levels
(define (compare texts)
  (for/fold ([t empty-tally]) ([s (in-list (remove-duplicates texts))])
    (define production (document parse-fsh-doc/diagnostics s))
    (define reference (document (lambda (s #:source source) (document-diagnostics published-entity s source)) s))
    (define t1 (struct-copy tally t [docs (add1 (tally-docs t))]
                            [disagreements (if (equal? production reference) (tally-disagreements t)
                                               (cons (list 'document s production reference) (tally-disagreements t)))]))
    (define ts (reals s))
    (for/fold ([t t1]) ([ch (in-list (if ts (entities ts) '()))])
      (compare-entity ch t s))))

;; compare-entity : (listof Token) Tally Any -> Tally   one entity's tokens: the entity, and each of
;; its token lists not compared before
(define (compare-entity ch t label)
  (define production (hand ch))
  (define reference (answer (published-entity ch)))
  (define-values (lists lists-read list-disagreements)
    (for/fold ([n 0] [r 0] [bad '()]) ([ts (in-list (header+rules ch))])
      (define shape (map type-of ts))
      (cond
        [(hash-ref seen-shapes shape #f) (values n r bad)]
        [else
         (hash-set! seen-shapes shape #t)
         (define fast (hand ts))
         (define slow (published ts))
         (unless (equal? slow (brag-reading ts)) (hash-set! brag-otherwise shape #t))
         (values (add1 n) (if (pair? slow) (add1 r) r)
                 (if (equal? fast slow) bad (cons (list 'token-list label shape fast slow) bad)))])))
  (struct-copy tally t
               [entities (add1 (tally-entities t))]
               [read (+ (tally-read t) (if (pair? reference) 1 0))]
               [lists (+ (tally-lists t) lists)]
               [lists-read (+ (tally-lists-read t) lists-read)]
               [disagreements (append list-disagreements
                                      (if (equal? production reference) (tally-disagreements t)
                                          (cons (list 'entity label (map type-of ch) production reference) (tally-disagreements t))))]))

(define (report label t)
  (printf "  ~a: ~a texts, ~a entities (~a read, ~a refused), ~a token lists (~a read, ~a refused), ~a disagreements\n"
          label (tally-docs t) (tally-entities t) (tally-read t) (- (tally-entities t) (tally-read t))
          (tally-lists t) (tally-lists-read t) (- (tally-lists t) (tally-lists-read t)) (length (tally-disagreements t)))
  (for ([d (in-list (take (tally-disagreements t) (min 3 (length (tally-disagreements t)))))])
    (printf "    ~s\n" d)))
;; every entity compared so far, for the mutants (one of each sequence of types)
(define met-entities (make-hash))
(define (remember! texts)
  (for* ([s (in-list texts)] [ts (in-value (reals s))] #:when ts [ch (in-list (entities ts))])
    (hash-ref! met-entities (map type-of ch) ch)))
;; compared : String (listof String) -> Tally   the texts compared and reported (and their entities
;; remembered, unless told not to)
(define (compared label texts #:remember? [remember? #t])
  (define t (compare texts))
  (report label t)
  (when remember? (remember! texts))
  (check-equal? (tally-disagreements t) '() label)
  t)

;; ---- the corpora --------------------------------------------------------------------------------
(define (fsh-files dir)
  (sort (for/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]fsh$" (path->string f))) (path->string f)) string<?))
(define (blocks file)
  (map cadr (regexp-match* #px"```fsh\n(.*?)```" (file->string file) #:match-select values)))
;; left-align : String -> String   as tests/sushi-importer-test.rkt reads SUSHI's indented inputs
(define (left-align text)
  (define lines (string-split text "\n" #:trim? #f))
  (define indents (for/list ([l (in-list lines)] #:unless (string=? (string-trim l) ""))
                    (string-length (car (regexp-match #px"^[ \t]*" l)))))
  (define n (if (null? indents) 0 (apply min indents)))
  (string-join (for/list ([l (in-list lines)]) (if (>= (string-length l) n) (substring l n) (string-trim l))) "\n"))

(test-case "the corpora: every vendored guide, the golden corpus, the importer texts, the guides' blocks"
  (printf "the parser against the published grammar\n")
  (define igs (for/list ([d (in-list '("ips-2.0.1" "mcode-4.0.0" "genomics-reporting-2.0.0" "plannet-1.2.0" "hrex-1.1.0" "golden"))])
                (compared d (map file->string (fsh-files (build-path vendor d))))))
  ;; every entity of the guides is FSH
  (for ([t (in-list igs)]) (check-equal? (tally-read t) (tally-entities t)))
  (check-true (>= (apply + (map tally-entities igs)) 1380))
  (define cases (call-with-input-file (build-path vendor "sushi-importer" "cases.json") read-json))
  (define importer (compared "SUSHI importer texts"
                             (append* (for/list ([c (in-list cases)]) (let ([s (hash-ref c 'input)]) (list s (left-align s)))))))
  (check-true (> (tally-read importer) 600))
  (check-true (< (tally-read importer) (tally-entities importer)) "the importer texts hold errors")
  (define guides (compared "guide.md and ig-guide.md"
                           (append (blocks (build-path here 'up "guide.md")) (blocks (build-path here 'up "ig-guide.md")))))
  (check-equal? (tally-read guides) (tally-entities guides)))

;; ---- every value in every place -----------------------------------------------------------------
;; The grammar reads some values two ways (a NUMBER is also a name, `true` a bool or a name, a code
;; also a quantity): each value form, in each rule a value ends, in each entity that has the rule.
(define value-forms
  '("\"text\"" "\"\"\"multi\nline\"\"\"" "3" "-1.5" "2020-01-01" "2020-01-01T10:00:00Z" "10:00" "10:00:30.5Z"
    "Reference(Patient/x)" "Reference(Patient/x) \"display\"" "Canonical(Foo)" "Canonical(Foo|1.0)"
    "#code" "#code \"Display\"" "$sct#123" "http://loinc.org#1234-5 \"LOINC\"" "#\"quoted code\""
    "5 'mg'" "'mg'" "'mg' \"milligram\"" "5 'mg' \"milligram\"" "3 #kg" "3 #kg \"kilogram\"" "#kg \"d\""
    "1 : 2" "1 'mg' : 2 'mg'" "1 : 'mg'" "#a : 3" "'mg' : 3 #kg \"k\"" "1 : 2 : 3"
    "true" "false" "SomeName" "and" "contains" "MS" "D" "system" "valueset"
    "" "\"a\" \"b\"" "3 \"x\"" "Reference(x) Reference(y)" "#a #b" "1 'mg' 'g'"))
(define value-places   ; (entity header, rule text before the value, takes `(exactly)`?)
  '(("Instance: i\nInstanceOf: Patient" "* active = " #t)
    ("Invariant: inv-1\nSeverity: #error" "* expression = " #t)
    ("Profile: P\nParent: Patient" "* active = " #t)
    ("Profile: P\nParent: Patient" "* ^status = " #f)
    ("Profile: P\nParent: Patient" "* name ^short = " #f)
    ("Extension: E" "* value[x] = " #t)
    ("Logical: L" "* ^abstract = " #f)
    ("Resource: R" "* x = " #t)
    ("ValueSet: V" "* ^status = " #f)
    ("ValueSet: V\nId: v\nTitle: \"V\"" "* ^experimental = " #f)
    ("ValueSet: V" "* #a ^designation.value = " #f)
    ("CodeSystem: C" "* ^caseSensitive = " #f)
    ("CodeSystem: C" "* #a #b ^property[0].valueCode = " #f)
    ("RuleSet: R" "* x = " #t)
    ("RuleSet: R" "* ^status = " #f)
    ("RuleSet: R" "* x ^short = " #f)
    ("RuleSet: R" "* #c ^display = " #f)))

(test-case "every value form in every place a value stands"
  (define t
    (compared "values"
              (for*/list ([place (in-list value-places)] [v (in-list value-forms)] [exactly (in-list (if (caddr place) '("" " (exactly)") '("")))])
                (string-append (car place) "\n" (cadr place) v exactly "\n"))))
  (check-true (> (tally-read t) 800) "most are values"))

;; ---- generated entities -------------------------------------------------------------------------
;; gen-entity : PRNG -> String   an entity grown from the grammar's productions — every kind of
;; entity, metadata and rule, keywords as names and paths, indented rules — and sometimes a rule its
;; entity does not allow
(define (gen-entity r)
  (define (pick . xs) (list-ref xs (random (length xs) r)))
  (define (maybe p s) (if (< (random r) p) s ""))
  (define (some n f) (for/list ([k (add1 (random n r))]) (f)))
  (define keywords '("and" "or" "from" "contains" "named" "only" "obeys" "true" "false" "include" "exclude"
                     "codes" "where" "valueset" "system" "contentReference" "MS" "SU" "TU" "N" "D"))
  (define (kw) (list-ref keywords (random (length keywords) r)))
  (define (name) (if (zero? (random 6 r)) (kw) (pick "Name" "my-thing" "$alias" "3" "2020-01-01" "10:00" "Patient")))
  (define (path) (if (zero? (random 6 r)) (kw) (pick "name" "value[x]" "extension[foo].valueString" "component[0].code" "identifier[+].system" ".")))
  (define (value) (list-ref value-forms (random (- (length value-forms) 6) r)))
  (define (card) (pick "0..1" "1..*" "..3" "1.." "0..0"))
  (define (flags) (string-join (for/list ([k (random 3 r)]) (pick "MS" "SU" "?!" "TU" "N" "D")) " "))
  (define (code) (pick "#a" "$sct#123" "#\"quoted code\"" "http://x.org#b"))
  (define (codes n) (string-join (for/list ([k n]) (code)) " "))
  (define (str) (pick "\"short\"" "\"a \\\"quoted\\\" word\"" "\"\"\"multi\nline\"\"\""))
  (define (caret) (pick "^short" "^extension[FMM].valueInteger" "^binding.description"))
  (define (ref) (pick "RS" "P(a, b)" "P([[x, y]])" "P(a)" "Q(\\) escaped, b)"))
  (define (target-type) (pick "Patient" "Reference(Patient or Group)" "Canonical(X)" "CodeableReference(Y)" (name)))
  (define (element-type) (pick "string" "Reference(Patient)" "Canonical(X)" "CodeableReference(Y)" "3" "boolean"))
  (define (joined sep f) (string-join (some 3 f) sep))
  (define (item) (string-append (name) (maybe 0.4 (string-append " named " (name))) " " (card) " " (flags)))
  (define (from)
    (pick (string-append "from system " (name) (maybe 0.4 (string-append " and valueset " (joined " and " name))))
          (string-append "from valueset " (joined " and " name) (maybe 0.3 (string-append " and system " (name))))))
  (define (filter-def)
    (string-append (name) " " (pick "=" "is-a" "descendent-of" "regex" "exists") " "
                   (pick (code) "true" "false" "/a.*b/" "\"str\"" (string-append (code) " \"disp\"") "")))
  (define rule-kinds
    (hash 'card (lambda () (string-append (path) " " (card) " " (flags)))
          'flag (lambda () (string-append (joined " and " path) " " (pick "MS" "SU" "?!") " " (flags)))
          'valueSet (lambda () (string-append (path) " from " (name) (maybe 0.6 (pick " (required)" " (extensible)" " (preferred)" " (example)"))))
          'fixedValue (lambda () (string-append (path) " = " (value) (maybe 0.2 " (exactly)")))
          'contains (lambda () (string-append (path) " contains " (joined " and " item)))
          'only (lambda () (string-append (path) " only " (joined " or " target-type)))
          'obeys (lambda () (string-append (maybe 0.6 (string-append (path) " ")) "obeys " (joined " and " name)))
          'caretValue (lambda () (string-append (maybe 0.5 (string-append (path) " ")) (caret) " = " (value)))
          'insert (lambda () (string-append (maybe 0.4 (string-append (path) " ")) "insert " (ref)))
          'path (lambda () (path))
          'addElement (lambda () (string-append (path) " " (card) " " (flags) " " (joined " or " element-type)
                                                (maybe 0.7 (string-append " " (str) (maybe 0.5 (string-append " " (str)))))))
          'addCRElement (lambda () (string-append (path) " " (card) " " (flags) " contentReference " (pick "http://x.org/SD#A.b" "#A.b")
                                                  (maybe 0.5 (string-append " \"short\"" (maybe 0.5 " \"def\"")))))
          'concept (lambda () (string-append (codes (add1 (random 2 r))) (maybe 0.6 (string-append " " (str) (maybe 0.5 (string-append " " (str)))))))
          'codeCaretValue (lambda () (string-append (codes (random 3 r)) " " (caret) " = " (value)))
          'codeInsert (lambda () (string-append (codes (random 3 r)) " insert " (ref)))
          'vsComponent (lambda () (string-append (pick "" "include " "exclude ")
                                                 (pick (string-append (code) (maybe 0.3 " \"disp\"") (maybe 0.5 (string-append " " (from))))
                                                       (string-append "codes " (from) (maybe 0.5 (string-append " where " (joined " and " filter-def)))))))
          'mapping (lambda () (string-append (maybe 0.6 (string-append (path) " ")) "-> \"target\"" (maybe 0.5 " \"comment\"") (maybe 0.4 " #code")))))
  (define sd '(card flag valueSet fixedValue contains only obeys caretValue insert path))
  (define-values (header allowed)
    (case (random 11 r)
      [(0) (values (string-append "Alias: " (pick "$a" "LNC") " = " (pick "http://loinc.org" "#c")) '())]
      [(1) (values (string-append "Profile: " (name) "\nParent: " (name) (maybe 0.5 (string-append "\nId: " (name))) (maybe 0.4 "\nTitle: \"T\"")
                                  (maybe 0.4 (string-append "\nDescription: " (str))))
                   sd)]
      [(2) (values (string-append "Extension: " (name) (maybe 0.5 "\nContext: Observation, \"Patient.name\"") (maybe 0.3 "\nId: e"))
                   sd)]
      [(3) (values (string-append "Logical: " (name) (maybe 0.5 "\nCharacteristics: #can-bind, #has-range") (maybe 0.3 "\nParent: Base"))
                   (append sd '(addElement addCRElement)))]
      [(4) (values (string-append "Resource: " (name) (maybe 0.5 "\nParent: DomainResource")) (append sd '(addElement addCRElement)))]
      [(5) (values (string-append "Instance: " (name) (maybe 0.8 (string-append "\nInstanceOf: " (name))) (maybe 0.3 "\nUsage: #example")
                                  (maybe 0.3 "\nTitle: \"T\""))
                   '(fixedValue insert path))]
      [(6) (values (string-append "Invariant: inv-1" (maybe 0.6 "\nDescription: \"d\"") (maybe 0.6 "\nExpression: \"a.exists()\"")
                                  (maybe 0.3 "\nXPath: \"f:x\"") (maybe 0.6 "\nSeverity: #error"))
                   '(fixedValue insert path))]
      [(7) (values (string-append "ValueSet: " (name) (maybe 0.4 "\nId: v") (maybe 0.4 "\nTitle: \"T\""))
                   '(vsComponent caretValue codeCaretValue insert codeInsert))]
      [(8) (values (string-append "CodeSystem: " (name) (maybe 0.4 "\nId: c")) '(concept codeCaretValue codeInsert))]
      [(9) (values (string-append "RuleSet: " (pick "RS" "Common")) (append sd '(addElement addCRElement concept codeCaretValue codeInsert vsComponent mapping)))]
      [else (values (string-append "Mapping: " (name) (maybe 0.5 "\nSource: P") (maybe 0.5 "\nTarget: \"http://x\"") (maybe 0.3 "\nId: m"))
                    '(mapping insert path))]))
  (define all-kinds (hash-keys rule-kinds))
  (define rules
    (for/list ([k (random (if (null? allowed) 2 6) r)])
      (define kind (if (or (null? allowed) (zero? (random 10 r))) (list-ref (sort all-kinds symbol<?) (random (length all-kinds) r))
                       (list-ref allowed (random (length allowed) r))))
      (string-append (if (zero? (random 8 r)) "  * " "* ") ((hash-ref rule-kinds kind)))))
  (string-append header "\n" (string-join rules "\n") "\n"))

;; broken : PRNG String -> String   one word dropped, doubled, or replaced by another kind of token
(define (broken r s)
  (define words (string-split s " "))
  (define k (random (length words) r))
  (define (pick . xs) (list-ref xs (random (length xs) r)))
  (string-join (append (take words k)
                       (case (random 3 r)
                         [(0) '()]
                         [(1) (list (list-ref words k) (list-ref words k))]
                         [else (list (pick "=" "from" "*" "->" "(required)" "#x" "^short" "and" "1..1" "\"s\"" ":"))])
                       (drop words (add1 k)))
               " "))
;; seeded : Nat -> PRNG
(define (seeded seed)
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed seed))
  r)

(test-case "generated entities, one in four broken"
  (define r (seeded 20261114))
  (define t (compared "generated"
                      (for/list ([k 2000])
                        (define e (gen-entity r))
                        (if (zero? (random 4 r)) (broken r e) e))))
  ;; both kinds were met, in numbers: FSH, and text that is not
  (check-true (> (tally-read t) 1000) "the generator writes mostly FSH")
  (check-true (> (- (tally-entities t) (tally-read t)) 300) "the generator writes errors too"))

;; ---- the forms that take more than a token to read -------------------------------------------------
;; Each was once left to brag's parser. A group for each: many instances, the same answer, and for
;; those that are FSH the reading stated in descent.rkt's header.
;; rule-kinds-of : String -> (listof (listof Symbol)) | #f   the rule names down to the kind of each
;; rule of the text's one entity as the parser reads it (#f: it refuses the text)
(define (rule-kinds-of s)
  (define ts (reals s))
  (define tree (and ts (pair? ts) (descend-entity ts)))
  (and (pair? tree)
       (for/list ([item (in-list (cdr (cadr tree)))]
                  #:when (and (pair? item) (memq (car item) '(sdRule lrRule vsRule csRule ruleSetRule instanceRule invariantRule mappingEntityRule))))
         (let loop ([d item])
           (if (memq (car d) '(sdRule lrRule vsRule csRule ruleSetRule instanceRule invariantRule mappingEntityRule))
               (cons (car d) (loop (cadr d)))
               (list (car d)))))))
;; words : (listof String) Nat -> (listof String)   every sequence of up to n of the words, spaced
(define (words alphabet n)
  (let loop ([n n])
    (if (zero? n) '("")
        (cons "" (for*/list ([w (in-list alphabet)] [rest (in-list (loop (sub1 n)))]) (string-append " " w rest))))))
(define value-set-headers '("ValueSet: V" "ValueSet: V\nId: v" "ValueSet: V\nTitle: \"T\"\nId: v\nDescription: \"d\"" "ValueSet: 3\nDescription: \"\"\"d\"\"\""))
(define parameters '("(a)" "(a, b)" "([[a]])" "([[a, b]], c)" "(a, [[b]], c, d)" "(\\), x)" "(a, b, c, d, e, f)" "( a , b )"))
;; reads : String (listof String) (listof Symbol) -> Tally   the texts compared; every one of them
;; that is FSH is one rule of this kind (the rule names from the outermost)
(define (reads label texts kind)
  (define t (compared label texts #:remember? #f))
  (for ([s (in-list texts)])
    (define kinds (rule-kinds-of s))
    (when kinds (check-equal? kinds (list kind) s)))
  t)

(test-case "a rule two kinds read: the kind the grammar lists first, but a RuleSet's `* insert R(x)`"
  ;; * ^caret = value   in a ValueSet: a caretValueRule (or a codeCaretValueRule with no code)
  (define vs-caret
    (reads "ValueSet `* ^x = v`"
           (for*/list ([h (in-list value-set-headers)] [c (in-list '("^status" "^extension[0].url"))] [v (in-list value-forms)])
             (string-append h "\n* " c " = " v "\n"))
           '(vsRule caretValueRule)))
  (check-true (> (tally-read vs-caret) 200))
  ;; * insert R   in a ValueSet: an insertRule (or a codeInsertRule with no code), with parameters too
  (define vs-insert
    (reads "ValueSet `* insert R`"
           (for*/list ([h (in-list value-set-headers)] [ref (in-list (append '("" "R" "R S") (map (lambda (p) (string-append "R" p)) parameters)))])
             (string-append h "\n* insert " ref "\n"))
           '(vsRule insertRule)))
  (check-true (>= (tally-read vs-insert) 36))
  ;; in a RuleSet: the caret rule and the plain insert are the sdRule's …
  (define rs-caret
    (reads "RuleSet `* ^x = v`"
           (for*/list ([c (in-list '("^status" "^extension[0].url"))] [v (in-list value-forms)]) (string-append "RuleSet: R\n* " c " = " v "\n"))
           '(ruleSetRule sdRule caretValueRule)))
  (check-true (> (tally-read rs-caret) 60))
  (reads "RuleSet `* insert R`" '("RuleSet: R\n* insert S\n" "RuleSet: Other\n* insert R\n") '(ruleSetRule sdRule insertRule))
  ;; … and the insert of a parameterized RuleSet, with no path, is a codeInsertRule: the one rule
  ;; that is not the kind the grammar lists first
  (define rs-param-insert
    (reads "RuleSet `* insert R(x)`"
           (for/list ([p (in-list parameters)]) (string-append "RuleSet: R\n* insert S" p "\n"))
           '(ruleSetRule codeInsertRule)))
  (check-equal? (tally-read rs-param-insert) (length parameters))
  (reads "RuleSet `* path insert R(x)`"
         (for/list ([p (in-list parameters)]) (string-append "RuleSet: R\n* name insert S" p "\n"))
         '(ruleSetRule sdRule insertRule))
  ;; * #code "display"   in a RuleSet: a concept (or a vsComponent)
  (define rs-concept
    (reads "RuleSet `* #a \"d\"`"
           (for*/list ([c (in-list '("#a" "$sct#123" "#\"a b\""))] [d (in-list '("" " \"d\""))]) (string-append "RuleSet: R\n* " c d "\n"))
           '(ruleSetRule concept)))
  (check-equal? (tally-read rs-concept) 6)
  ;; and the rules beside them, which one kind reads
  (compared "RuleSet codes" #:remember? #f
            (for*/list ([c (in-list '("#a" "#a #b" "include #a" "#a \"d\" \"e\"" "#a \"\"\"m\"\"\"" "#a from system S" "#a \"d\" from valueset V"
                                      "#a ^x = 1" "#a insert S" "#a insert S(x)" "#a #b insert S(x, y)" "-> \"t\"" "x -> \"t\" \"c\" #d"))])
              (string-append "RuleSet: R\n* " c "\n")))
  ;; several of them in one entity, read by brag's parser in one parse as well: the same rules
  (void
   (compared "two-way rules together" #:remember? #f
             (for*/list ([h (in-list '("RuleSet: R" "ValueSet: V"))]
                         [a (in-list '("^x = 1" "insert S" "insert S(a)" "#a \"d\""))]
                         [b (in-list '("^y = #c" "insert T" "insert T(a, b)" "#b" "x insert S(a)" "include codes from system S"))])
               (string-append h "\n* " a "\n* " b "\n* " a "\n")))))

(test-case "`obeys` as a path, `and system` as a name: each reading tried"
  (define before (hash-count brag-otherwise))
  ;; * obeys …   every sequence of up to five of these words after it, where a rule may obey
  (define obeys
    (compared "`* obeys …`" #:remember? #f
              (for*/list ([h (in-list '("Profile: P\nParent: Q" "Extension: E" "Logical: L" "Resource: R" "RuleSet: R"))]
                          [w (in-list (words '("obeys" "and" "a") 5))])
                (string-append h "\n* obeys" w "\n"))))
  (check-true (> (tally-lists-read obeys) 100))
  (check-true (> (- (tally-lists obeys) (tally-lists-read obeys)) 1000))
  (check-equal? (rule-kinds-of "Profile: P\nParent: Q\n* obeys obeys and and and\n") '((sdRule obeysRule)))
  ;; … from valueset A …   every sequence of up to six of these words after it
  (define and-system
    (compared "`from valueset A …`" #:remember? #f
              (append
               (for/list ([w (in-list (words '("and" "system" "where" "B") 6))]) (string-append "ValueSet: V\n* codes from valueset A" w "\n"))
               (for/list ([w (in-list (words '("and" "system" "B") 5))]) (string-append "RuleSet: R\n* #a from valueset A" w "\n"))
               (for/list ([w (in-list (words '("and" "system" "where" "=" "#c") 4))]) (string-append "ValueSet: V\n* include codes from valueset A and system" w "\n")))))
  (check-true (> (tally-lists-read and-system) 100))
  (check-true (> (- (tally-lists and-system) (tally-lists-read and-system)) 4000))
  ;; the form the grammar reads two ways and brag's parser by the number of names: one to ten names
  ;; before `and system and where and x`, in each kind of entity that holds it — the parser reads the
  ;; names every time, brag's parser the system when the names are odd in number
  (define names '("A" "system" "and" "where" "B" "3" "MS" "x" "y" "z"))
  (define two-way
    (for*/list ([h (in-list (append value-set-headers '("RuleSet: R")))] [ie (in-list '("" "include " "exclude "))] [n (in-range 1 11)])
      (list n (string-append h "\n* " ie "codes from valueset " (string-join (take names n) " and ") " and system and where and x\n"))))
  (compared "`… and system and where and x`" (map cadr two-way) #:remember? #f)
  (for ([text (in-list two-way)])
    (match-define (list n s) text)
    (define ts (reals s))
    (check-false (regexp-match? #rx"vsFromSystem" (format "~s" (hand ts))) s)                 ; the names, every time
    (check-equal? (not (equal? (brag-reading ts) (hand ts))) (odd? n) s))
  (printf "    of those ~a texts brag's parser reads ~a the other way (the names before `and system` odd in number)\n"
          (length two-way) (- (hash-count brag-otherwise) before))
  (check-equal? (- (hash-count brag-otherwise) before) (/ (length two-way) 2)))

;; ---- one token removed, doubled, swapped, replaced ----------------------------------------------------
;; one token of each kind the lexer makes
(define kinds
  `((KW_ALIAS "Alias:") (KW_PROFILE "Profile:") (KW_EXTENSION "Extension:") (KW_INSTANCE "Instance:") (KW_INVARIANT "Invariant:")
    (KW_VALUESET "ValueSet:") (KW_CODESYSTEM "CodeSystem:") (KW_RULESET "RuleSet:") (KW_MAPPING "Mapping:") (KW_LOGICAL "Logical:")
    (KW_RESOURCE "Resource:")
    (KW_PARENT "Parent:") (KW_ID "Id:") (KW_TITLE "Title:") (KW_DESCRIPTION "Description:") (KW_EXPRESSION "Expression:")
    (KW_XPATH "XPath:") (KW_SEVERITY "Severity:") (KW_INSTANCEOF "InstanceOf:") (KW_USAGE "Usage:") (KW_SOURCE "Source:")
    (KW_TARGET "Target:") (KW_CONTEXT "Context:") (KW_CHARACTERISTICS "Characteristics:")
    (KW_EXAMPLE "(example)") (KW_PREFERRED "(preferred)") (KW_EXTENSIBLE "(extensible)") (KW_REQUIRED "(required)") (KW_EXACTLY "(exactly)")
    (KW_MOD "?!") (KW_MS "MS") (KW_SU "SU") (KW_TU "TU") (KW_NORMATIVE "N") (KW_DRAFT "D")
    (KW_FROM "from") (KW_CONTAINS "contains") (KW_NAMED "named") (KW_AND "and") (KW_ONLY "only") (KW_OR "or") (KW_OBEYS "obeys")
    (KW_TRUE "true") (KW_FALSE "false") (KW_INCLUDE "include") (KW_EXCLUDE "exclude") (KW_CODES "codes") (KW_WHERE "where")
    (KW_VSREFERENCE "valueset") (KW_SYSTEM "system") (KW_CONTENTREFERENCE "contentReference") (KW_INSERT "insert")
    (REFERENCE "Reference(x)") (CODEABLE_REFERENCE "CodeableReference(x)") (CANONICAL "Canonical(x)")
    (STRING "s") (MULTILINE_STRING "m") (CODE ,(code-tok "#c")) (DATETIME "2020-01-01") (TIME "10:00") (NUMBER 3) (CARD "0..1")
    (UNIT "mg") (CARET_SEQUENCE "^x") (REGEX "/r/") (SEQUENCE "a")
    (ARROW "->") (EQUAL "=") (COLON ":") (COMMA ",") (STAR "\n* ")
    (RULESET_REFERENCE "R") (PARAM_RULESET_REFERENCE "P") (BRACKETED_PARAM "[[a]],") (PLAIN_PARAM "a,")
    (LAST_BRACKETED_PARAM "[[b]])") (LAST_PLAIN_PARAM "b)")
    (QUOTED_CONTEXT "\"x\",") (UNQUOTED_CONTEXT "x,") (LAST_QUOTED_CONTEXT "\"x\"") (LAST_UNQUOTED_CONTEXT "x")
    (CODE_ITEM "#a,") (LAST_CODE_ITEM "#b")))
(define all-kinds (map car kinds))
;; a-token : Symbol -> Token   one token of the kind
(define (a-token type) (token type (cadr (assq type kinds))))

(test-case "the lexer makes no kind of token the test does not know"
  (define made (for*/fold ([types '()]) ([ch (in-hash-values met-entities)] [t (in-list ch)])
                 (if (memq (type-of t) types) types (cons (type-of t) types))))
  (check-equal? (remove* all-kinds made) '())
  (check-true (> (length made) 70)))

;; mutants : PRNG (listof Token) -> (listof (listof Token))   the entity with one token removed, one
;; doubled, one swapped with the next, one replaced by a token of another kind (not its first: an
;; entity begins with its keyword, and a text is split there)
(define (mutants r ch)
  (define n (length ch))
  (define (at) (add1 (random (sub1 n) r)))
  (if (< n 2) '()
      (list (let ([k (at)]) (append (take ch k) (drop ch (add1 k))))
            (let ([k (at)]) (append (take ch (add1 k)) (drop ch k)))
            (let ([k (at)]) (if (< (add1 k) n)
                                (append (take ch k) (list (list-ref ch (add1 k)) (list-ref ch k)) (drop ch (+ k 2)))
                                (append (take ch k) (list (list-ref ch k) (list-ref ch k)))))
            (let ([k (at)]) (append (take ch k)
                                    (list (a-token (list-ref all-kinds (random (length all-kinds) r))))
                                    (drop ch (add1 k)))))))

(test-case "every entity met so far with one token removed, doubled, swapped or replaced"
  (define r (seeded 20261207))
  (define originals (sort (hash-values met-entities) (lambda (a b) (string<? (format "~s" (map type-of a)) (format "~s" (map type-of b))))))
  (define t (for*/fold ([t empty-tally]) ([ch (in-list originals)] [m (in-list (mutants r ch))])
              (compare-entity m t 'mutant)))
  (report (format "mutants of ~a entities" (length originals)) t)
  (check-equal? (tally-disagreements t) '())
  (check-true (> (tally-entities t) 14000))
  (check-true (> (tally-read t) 1000) "some mutants are FSH")
  (check-true (> (- (tally-entities t) (tally-read t)) 8000) "most are not"))

;; ---- token soups --------------------------------------------------------------------------------
;; soup : PRNG -> (listof Token)   an entity keyword, then tokens of any kind
(define (soup r)
  (cons (a-token (list-ref entity-start-types (random (length entity-start-types) r)))
        (for/list ([k (random 12 r)])
          (define type (list-ref all-kinds (random (length all-kinds) r)))
          (a-token (if (and (memq type entity-start-types) (positive? (random 4 r))) 'STAR type)))))

(test-case "token soups"
  (define r (seeded 1114))
  (define t (for/fold ([t empty-tally]) ([k 4000]) (compare-entity (soup r) t 'soup)))
  (report "token soups" t)
  (check-equal? (tally-disagreements t) '())
  (check-true (> (- (tally-entities t) (tally-read t)) 3000) "soups are mostly not FSH"))

;; ---- every short sequence of tokens ---------------------------------------------------------------
;; A sequence is extended only while a text could begin with it (its last token is not refused): past
;; the first token refused, both parsers refuse that token whatever follows — brag's by how it
;; works (it names the farthest token any reading took; asked here of one such sequence in forty,
;; with one more token), the hand-written one by this test, which asks it of every such sequence
;; with each kind of token after it.
;; An Extent is (extent compared read): the sequences compared, those that are FSH.
(struct extent (compared read) #:transparent)
(define refused-early 0)                                 ; the sequences met whose last token is refused
;; sequences : (listof Symbol) Nat (listof Symbol) -> Extent   every sequence of up to `depth` tokens
;; of these kinds after the prefix, compared (and, past a token refused, the parser asked again with
;; each of these kinds after it); a disagreement fails a check
(define (sequences prefix depth types)
  (let loop ([toks (map a-token prefix)] [left depth])
    (if (zero? left)
        (extent 0 0)
        (for/fold ([e (extent 0 0)]) ([type (in-list types)])
          (define ts (append toks (list (a-token type))))
          (define fast (hand ts))
          (define slow (published ts))
          (unless (equal? fast slow)
            (check-equal? fast slow (format "~s: the parser's answer, and the published grammar's" (map type-of ts))))
          (define n (length ts))
          (define more
            (cond [(or (pair? fast) (eqv? fast n)) (loop ts (sub1 left))]     ; a text could begin so
                  [else
                   (for ([after (in-list types)])
                     (define longer (hand (append ts (list (a-token after)))))
                     (unless (equal? longer fast)
                       (check-equal? longer fast (format "~s then ~a: refused where it was" (map type-of ts) after))))
                   (set! refused-early (add1 refused-early))
                   (when (zero? (modulo refused-early 40))
                     (define after (list-ref types (modulo (quotient refused-early 40) (length types))))
                     (check-equal? (published (append ts (list (a-token after)))) fast
                                   (format "~s then ~a: refused where it was, by the published grammar" (map type-of ts) after)))
                   (extent 0 0)]))
          (extent (+ (extent-compared e) 1 (extent-compared more))
                  (+ (extent-read e) (if (pair? fast) 1 0) (extent-read more)))))))
;; the header that begins a rule of each kind of entity, to its first `*`
(define rule-prefixes
  '((KW_PROFILE SEQUENCE KW_PARENT SEQUENCE STAR) (KW_EXTENSION SEQUENCE STAR) (KW_LOGICAL SEQUENCE STAR) (KW_RESOURCE SEQUENCE STAR)
    (KW_INSTANCE SEQUENCE STAR) (KW_INVARIANT SEQUENCE STAR) (KW_VALUESET SEQUENCE STAR) (KW_CODESYSTEM SEQUENCE STAR)
    (KW_RULESET RULESET_REFERENCE STAR) (KW_MAPPING SEQUENCE STAR) (KW_ALIAS SEQUENCE EQUAL SEQUENCE STAR)))
(define (total extents) (extent (apply + (map extent-compared extents)) (apply + (map extent-read extents))))

(test-case "every sequence of up to two tokens of each kind: after an entity's keyword, after a rule's `*`"
  (define e (total (append (list (sequences '() 1 all-kinds))
                           (for/list ([kw (in-list entity-start-types)]) (sequences (list kw) 2 all-kinds))
                           (for/list ([p (in-list rule-prefixes)]) (sequences p 2 all-kinds)))))
  (printf "  every sequence of up to two tokens of ~a kinds, in ~a places: ~a compared (~a are FSH), the same answer\n"
          (length all-kinds) (+ 1 (length entity-start-types) (length rule-prefixes)) (extent-compared e) (extent-read e))
  (check-true (> (extent-compared e) 43000))
  (check-true (> (extent-read e) 1000)))

;; the kinds of token a rule of each kind of entity holds (and a few it does not)
(define sd-kinds '(SEQUENCE NUMBER KW_MS KW_MOD KW_FROM KW_CONTAINS KW_NAMED KW_AND KW_ONLY KW_OR KW_OBEYS KW_TRUE CARD EQUAL
                   CARET_SEQUENCE KW_INSERT RULESET_REFERENCE PARAM_RULESET_REFERENCE PLAIN_PARAM LAST_PLAIN_PARAM STRING CODE UNIT COLON
                   REFERENCE CANONICAL KW_EXACTLY KW_REQUIRED STAR))
(define lr-kinds (append sd-kinds '(KW_CONTENTREFERENCE CODEABLE_REFERENCE MULTILINE_STRING)))
(define instance-kinds '(SEQUENCE NUMBER KW_TRUE KW_AND EQUAL KW_INSERT RULESET_REFERENCE PARAM_RULESET_REFERENCE PLAIN_PARAM LAST_PLAIN_PARAM
                         STRING MULTILINE_STRING CODE UNIT COLON REFERENCE CANONICAL KW_EXACTLY DATETIME STAR CARD))
(define value-set-kinds '(SEQUENCE KW_INCLUDE KW_CODES KW_FROM KW_SYSTEM KW_VSREFERENCE KW_AND KW_WHERE KW_TRUE CODE STRING REGEX EQUAL
                          CARET_SEQUENCE KW_INSERT RULESET_REFERENCE PARAM_RULESET_REFERENCE LAST_PLAIN_PARAM NUMBER UNIT COLON STAR))
(define code-system-kinds '(CODE STRING MULTILINE_STRING CARET_SEQUENCE EQUAL KW_INSERT RULESET_REFERENCE PARAM_RULESET_REFERENCE PLAIN_PARAM
                            LAST_PLAIN_PARAM SEQUENCE NUMBER UNIT COLON KW_TRUE STAR))
(define mapping-kinds '(SEQUENCE KW_AND ARROW STRING MULTILINE_STRING CODE KW_INSERT RULESET_REFERENCE PARAM_RULESET_REFERENCE LAST_PLAIN_PARAM STAR EQUAL))
(define rule-set-kinds (remove-duplicates (append lr-kinds value-set-kinds code-system-kinds mapping-kinds)))

(test-case "longer sequences of the kinds of token a rule holds"
  (for ([place (in-list (list (list "an Extension's rule" '(KW_EXTENSION SEQUENCE STAR) 3 sd-kinds 4000)
                              (list "a Logical model's rule" '(KW_LOGICAL SEQUENCE STAR) 3 lr-kinds 5000)
                              (list "an Instance's rule" '(KW_INSTANCE SEQUENCE STAR) 5 instance-kinds 8000)
                              (list "a ValueSet's rule" '(KW_VALUESET SEQUENCE STAR) 5 value-set-kinds 9000)
                              (list "a CodeSystem's rule" '(KW_CODESYSTEM SEQUENCE STAR) 5 code-system-kinds 1600)
                              (list "a Mapping's rule" '(KW_MAPPING SEQUENCE STAR) 5 mapping-kinds 900)
                              (list "a RuleSet's rule" '(KW_RULESET RULESET_REFERENCE STAR) 3 rule-set-kinds 10000)))])
    (match-define (list label prefix depth types floor) place)
    (define e (sequences prefix depth types))
    (printf "  ~a, every sequence of up to ~a tokens of ~a kinds: ~a compared (~a are FSH), the same answer\n"
            label depth (length types) (extent-compared e) (extent-read e))
    (check-true (> (extent-compared e) floor) label)))

;; ---- how brag's parser is asked ---------------------------------------------------------------------
;; brag's parser names its last token both when that token cannot stand and when more is needed
;; after it. The test tells them apart with one more parse (`brag-refused-at`: an entity's keyword
;; put after the tokens, which nothing but an entity's start takes). The slow, plain way — one token
;; of each kind tried after the last — gives the same answer.
(test-case "the two ways of asking brag's parser where it refuses give one answer"
  (define r (seeded 7))
  (define starts
    '((KW_PROFILE SEQUENCE KW_PARENT SEQUENCE STAR SEQUENCE CARD KW_MS)
      (KW_VALUESET SEQUENCE STAR KW_CODES KW_FROM KW_VSREFERENCE SEQUENCE KW_AND KW_SYSTEM SEQUENCE)
      (KW_RULESET RULESET_REFERENCE STAR KW_INSERT PARAM_RULESET_REFERENCE PLAIN_PARAM LAST_PLAIN_PARAM)
      (KW_INSTANCE SEQUENCE STAR SEQUENCE EQUAL NUMBER UNIT COLON NUMBER)
      (KW_EXTENSION SEQUENCE KW_CONTEXT UNQUOTED_CONTEXT LAST_QUOTED_CONTEXT STAR SEQUENCE KW_CONTAINS SEQUENCE KW_NAMED SEQUENCE CARD)
      (KW_ALIAS SEQUENCE EQUAL SEQUENCE) (KW_MAPPING SEQUENCE KW_SOURCE SEQUENCE STAR SEQUENCE ARROW STRING STRING CODE)
      (KW_LOGICAL SEQUENCE STAR SEQUENCE CARD KW_MS SEQUENCE KW_OR REFERENCE STRING MULTILINE_STRING)
      (KW_CODESYSTEM SEQUENCE STAR CODE CODE STRING STRING) (KW_PROFILE SEQUENCE KW_PARENT SEQUENCE STAR KW_OBEYS KW_OBEYS KW_AND SEQUENCE)))
  (define no-comma (remq 'COMMA all-kinds))
  (define (any) (list-ref no-comma (random (length no-comma) r)))
  ;; a list : an entity cut short, and sometimes one more token of any kind after it
  (define (a-list)
    (define s (list-ref starts (random (length starts) r)))
    (define cut (take s (add1 (random (length s) r))))
    (map a-token (if (zero? (random 3 r)) cut (append cut (list (any))))))
  (define-values (read ends)
    (for/fold ([read 0] [ends 0]) ([k 400])
      (define ts (a-list))
      (define at (brag-refused-at ts))
      (check-equal? at (brag-refused-at/each-kind ts (map a-token no-comma)) (format "~s" (map type-of ts)))
      (values (if at read (add1 read)) (if (eqv? at (length ts)) (add1 ends) ends))))
  (printf "  brag's parser asked both ways on 400 token lists (~a entities, ~a that end where more is needed): one answer\n" read ends)
  (check-true (> read 30))
  (check-true (> ends 50)))

;; ---- the one form, counted --------------------------------------------------------------------------
(test-case "brag's parser read nothing else the other way"
  (printf "  token lists brag's parser read otherwise than the parser, all of the one form: ~a\n" (hash-count brag-otherwise))
  (for ([shape (in-hash-keys brag-otherwise)])
    (check-equal? (take-right shape 6) '(KW_AND KW_SYSTEM KW_AND KW_WHERE KW_AND SEQUENCE) (format "~s" shape))
    (check-not-false (memq 'KW_VSREFERENCE shape))))

;; ---- what a program that parses FSH has loaded -------------------------------------------------------
(test-case "parsing FSH loads neither the published grammar nor brag's parser"
  (define-values (grammar-loaded? engine-loaded? entities problems)
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (define parse (dynamic-require 'fsh/parser/parse 'parse-fsh-doc/diagnostics))
      (define-values (es ds)
        (parse "Profile: P\nParent: Patient\n* name 1..1 MS\n\nValueSet: V\n* ^status = #draft\n* insert R(a)\n\nProfile: Q\nParent: Patient\n* name ^short =\n"))
      (values (module-declared? grammar-file #f)
              (module-declared? 'br-parser-tools/cfg-parser #f)
              (length es) (length ds))))
  (check-equal? (list entities problems) '(2 1) "a good and a bad entity were parsed")
  (check-false grammar-loaded? "parser/grammar.rkt")
  (check-false engine-loaded? "br-parser-tools/cfg-parser")
  ;; (in this test's own namespace both are: the published grammar is what it compares with)
  (check-true (module-declared? grammar-file #f)))
