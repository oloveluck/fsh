#lang racket/base

;;; parse.rkt — the FSH document parser.
;;;
;;; text -> tokens (lexer.rkt) -> entity chunks, split at the top-level declaration keywords ->
;;; each entity's tree (descent.rkt, THE PARSER, written by hand) -> its AST (ast.rkt's
;;; `lower-entity`), its indented rules given their path context and every rule the place it is
;;; written at. What is not FSH is refused by the parser at a token, and the diagnostic is made of
;;; that token here (`refusal`). Parameterized-RuleSet *definitions* are captured raw (their body is
;;; any text, substituted and parsed at each insert). The same parser backs the embedded API and
;;; the `#lang fsh` reader.
;;;
;;; The brag grammar (grammar.rkt, a port of SUSHI's FSH.g4) publishes what the parser reads. It is
;;; loaded by the tests alone, which hold the two to one answer (tests/descent-test.rkt); the
;;; `grammar` submodule below is the published grammar's side of that.

(require (only-in "token.rkt" token-struct? token-struct-type token-struct-val token-struct-skip?
                  token-struct-offset token-struct-line token-struct-column token-struct-span)
         (only-in fhir/diagnostic raise-diagnostic exn->diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic
                  refusal-diagnostic loc diagnostic diagnostic? attach-loc! diagnostic-loc diagnostic-message diagnostic-lang diagnostic-phase diagnostic-severity loc-line)
         "../lint.rkt"
         racket/contract
         racket/match
         (only-in racket/list last)
         (only-in racket/string string-split string-replace)
         "lexer.rkt"
         "descent.rkt"
         "ast.rkt")

(provide
 (contract-out
  ;; FSH source -> list of entity ASTs ; a failure raises exn:fail:diagnostic (fhir/diagnostic)
  ;; positioned in `source` (a file name for messages)
  [parse-fsh-doc    (->* (string?) (#:source (or/c string? path? #f)) list?)]
  ;; the same, each entity paired with the location of its first token (for compile diagnostics)
  [parse-fsh-doc/located (->* (string?) (#:source (or/c string? path? #f)) (listof pair?))]
  ;; every entity that parses, with its location, and every diagnostic: each entity's parse error
  ;; (the others still parse) and the import-level checks of fsh/lint over the document
  [parse-fsh-doc/diagnostics (->* (string?) (#:source (or/c string? path? #f)) (values (listof pair?) list?))]
  [parse-fsh-entity (-> string? any/c)]))  ; one entity's source -> its AST

(define entity-start-types
  '(KW_ALIAS KW_PROFILE KW_EXTENSION KW_INSTANCE KW_INVARIANT KW_VALUESET
    KW_CODESYSTEM KW_RULESET KW_MAPPING KW_LOGICAL KW_RESOURCE))

(define (collect-tokens str) (tokenize str))

(define (real-tok? t) (not (token-struct-skip? t)))
(define (ttype t) (token-struct-type t))
(define (tval t) (token-struct-val t))

;; group tokens into per-entity chunks at non-skip entity-start keywords
(define (chunk-entities toks)
  (let loop ([toks toks] [cur '()] [chunks '()])
    (cond
      [(null? toks)
       (reverse (if (null? cur) chunks (cons (reverse cur) chunks)))]
      [(and (real-tok? (car toks)) (memq (ttype (car toks)) entity-start-types) (pair? cur))
       (loop (cdr toks) (list (car toks)) (cons (reverse cur) chunks))]
      [else (loop (cdr toks) (cons (car toks) cur) chunks)])))

;; An EntityReader is ((listof Token) -> Datum | Refused): one entity's tokens (spaces and comments
;; left out) as its tree, or the token refused. The parser is descent.rkt's `descend-entity`; the
;; functions below take the reader so that the tests can give them the published grammar's
;; (the `grammar` submodule) and compare what the two make of a document.

(define (parse-fsh-doc str #:source [source #f]) (map car (parse-fsh-doc/located str #:source source)))
(define (parse-fsh-doc/located str #:source [source #f])
  (with-handlers ([exn:fail:diagnostic? (lambda (e) (raise-diagnostic (hinted (exn:fail:diagnostic-diagnostic e) str)))])
    (for/list ([ch (in-list (real-chunks str source))])
      (parse-located-chunk ch source descend-entity))))
(define (parse-fsh-doc/diagnostics str #:source [source #f])
  (document-diagnostics descend-entity str source))
;; document-diagnostics : EntityReader string source -> (values (listof (cons entity loc)) (listof diagnostic))
(define (document-diagnostics reader str source)
  (define-values (es ds) (document-diagnostics* reader str source))
  (values es (for/list ([d (in-list ds)]) (hinted d str))))

;; hinted : diagnostic text -> diagnostic   a parse error whose line shows a common slip gets the fix:
;; a number followed by a bare unit (`* valueQuantity = 7.1 %`) — FSH quotes a UCUM unit (`7.1 '%'`)
(define (hinted d str)
  (define l (diagnostic-loc d))
  (define line (and l (loc-line l)
                    (let ([ls (regexp-split #rx"\n" str)]) (and (<= (loc-line l) (length ls)) (list-ref ls (sub1 (loc-line l)))))))
  (define msg (diagnostic-message d))
  (cond
    [(and line (regexp-match? #rx"^unexpected" msg)
          (regexp-match #px"=\\s*(-?[0-9][0-9.]*)\\s+([^'\"\\s#]+)\\s*$" line))
     => (lambda (m)
          (diagnostic (diagnostic-lang d) (diagnostic-phase d) (diagnostic-severity d)
                      (format "~a — a quantity's UCUM unit is quoted: `~a '~a'`" msg (cadr m) (caddr m))
                      l))]
    [else d]))

(define (document-diagnostics* reader str source)
  (define chunks (with-handlers ([exn:fail:diagnostic? exn:fail:diagnostic-diagnostic]) (real-chunks str source)))
  (cond
    [(diagnostic? chunks) (values '() (list chunks))]    ; the lexer refused the text
    [else
     (define parsed      ; (listof (list entity loc tokens)) | a diagnostic per chunk
       (for/list ([ch (in-list chunks)])
         (with-handlers ([exn:fail:diagnostic? exn:fail:diagnostic-diagnostic])
           (define p (parse-located-chunk ch source reader))
           (list (car p) (cdr p) (filter real-tok? ch)))))
     (define items (filter list? parsed))
     (values (for/list ([it (in-list items)]) (cons (car it) (cadr it)))
             (append (filter diagnostic? parsed) (lint-document items)))]))
;; real-chunks : string source -> (listof tokens)   the entity chunks that hold a real token
(define (real-chunks str source)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:diagnostic? e))))
                   (lambda (e) (raise-diagnostic (exn->diagnostic e 'fsh #:source source)))])
    (filter (lambda (ch) (ormap real-tok? ch)) (chunk-entities (collect-tokens str)))))
;; parse-located-chunk : tokens source EntityReader -> (cons entity loc)   raises exn:fail:diagnostic
(define (parse-located-chunk ch source reader)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:diagnostic? e))))
                   (lambda (e) (raise-diagnostic (exn->diagnostic e 'fsh #:source source)))])
    (define first-real (for/first ([t (in-list ch)] #:when (real-tok? t)) t))
    (cons (parse-chunk ch source reader) (token-loc first-real source))))
;; token-loc : token source -> loc
(define (token-loc t source)
  (loc (and source (if (path? source) (path->string source) source))
       (token-struct-line t)
       (let ([c (token-struct-column t)]) (and c (add1 c)))
       (token-struct-offset t) (token-struct-span t)))

;; ---- what is not FSH ------------------------------------------------------------------------------
;; refusal : (listof Token) Refused source -> diagnostic   the parser's refusal in words, at its token:
;;   "unexpected caret sequence `^short`"   at the token that cannot stand where it does;
;;   "the entity ends after `=`"            at the entity's last token, when it ends where more is needed;
;;   "the rule ends after `=`"              at a rule's last token, when the rule ends where more is
;;                                          needed and another follows (the token refused is that
;;                                          rule's `*`: a header that ends too soon before a rule is
;;                                          "unexpected star", as is a rule after an Alias).
(define (refusal toks r source)
  (define at (refused-at r))
  (define-values (t unit)
    (cond [(= at (length toks)) (values (last toks) "entity")]
          [(rule-ends-before? toks at) (values (list-ref toks (sub1 at)) "rule")]
          [else (values (list-ref toks at) #f)]))
  (refusal-diagnostic 'fsh (ttype t) (shown t) (token-loc t source) #:end? (and unit #t) #:unit (or unit "entity")))
;; rule-ends-before? : (listof Token) Nat -> Boolean   is the token at `at` the STAR after a rule?
(define (rule-ends-before? toks at)
  (and (eq? (ttype (list-ref toks at)) 'STAR)
       (for/or ([t (in-list toks)] [k (in-range at)]) (eq? (ttype t) 'STAR))))
;; shown : Token -> string   a token's text for a message, on one line: a code as it is written, a
;; line break (every `*` begins with one) as `\n`
(define (shown t)
  (define v (tval t))
  (regexp-replaces (cond [(code-tok? v) (code-tok-text v)] [(string? v) v] [else (format "~a" v)])
                   '((#rx"\n" "\\\\n") (#rx"\r" "\\\\r") (#rx"\t" "\\\\t"))))

;; parse-chunk : tokens source EntityReader -> entity   one entity's token chunk; raises the
;; diagnostic of a refusal
(define (parse-chunk toks source reader)
  (define reals (filter real-tok? toks))
  (cond
    [(param-ruleset? reals)
     (define at (param-ruleset-refused-at reals))
     (when at (raise-diagnostic (refusal reals (refused at) source)))
     (capture-param-ruleset reals)]
    [else
     (define tree (reader reals))
     (when (refused? tree) (raise-diagnostic (refusal reals tree source)))
     ;; each rule's `*` with the token after it: the indentation, and where the rule is written
     (define starts (for/list ([t (in-list reals)] [nxt (in-list (append (cdr reals) (list #f)))]
                               #:when (eq? (ttype t) 'STAR))
                      (cons t nxt)))
     (define locs (for/list ([st (in-list starts)])
                    (define t (or (cdr st) (car st)))
                    (and (token-struct-line t) (token-loc t source))))
     (define e (apply-indentation (lower-entity tree)
                                  (for/list ([st (in-list starts)] [l (in-list locs)]) (cons (star-indent (car st)) l))))
     ;; each rule remembers where it is written (the token after its `*`), for compile diagnostics
     (define rules (entity-rules e))
     (when (and rules (= (length rules) (length locs)))
       (for ([r (in-list rules)] [l (in-list locs)] #:when l)
         (attach-loc! r l)))
     e]))
;; ---- indented rules (FSH 2.0 "path context") ------------------------------------------------
;; A rule indented under another continues its path: under `* extension[a][0]`, an indented
;; `* extension[b].valueString = "x"` means `extension[a][0].extension[b].valueString`. Each level is
;; two spaces; the context is the nearest preceding rule one level up. A context's `[+]` reads as
;; `[=]` for its children (they continue the element it just added). Concept and code-caret rules take
;; the parent's codes (`* #a` / `  * #b` = `* #a #b`, a child concept).
;; star-indent : STAR token -> columns before the `*` on its line
(define (star-indent t)
  (define line (last (string-split (string-append (tval t) "|") "\n")))
  (string-length (car (regexp-match #px"^[ \t]*" line))))

;; apply-indentation : entity (listof (cons indent loc)) -> entity   one indent per rule, in order
(define (apply-indentation e indents)
  (define (fix rules)
    (if (or (andmap (lambda (i) (zero? (car i))) indents) (not (= (length rules) (length indents))))
        rules
        (contextualize rules indents)))
  (with-entity-rules e fix))

;; contextualize : rules (listof (cons indent loc)) -> rules   stack entries are (list level path codes)
;; The indentation rules SUSHI's importer enforces (FSHImporter.getPathWithContext), each a parse
;; error positioned at the rule: two spaces per level; the first rule left-aligned; at most one level
;; deeper than the rule above; a rule without a path (a value set component) is never indented, and
;; nothing is indented under one — except a code rule under a single-concept component, which takes
;; its code (and then names two concepts, which fsh/lint reports); `.` only at the top level.
(define (contextualize rules indents)
  (define (fail l msg) (raise-diagnostic (diagnostic 'fsh 'parse 'error msg l)))
  (let loop ([rs rules] [is indents] [stack '()] [acc '()] [prev-level 0])
    (cond
      [(null? rs) (reverse acc)]
      [else
       (define r0 (car rs))
       (define spaces (car (car is)))
       (define l (cdr (car is)))
       (when (odd? spaces)
         (fail l (format "Unable to determine path context for the rule: it is indented ~a space~a; rules are indented in increments of two spaces"
                         spaces (if (= spaces 1) "" "s"))))
       (define level (quotient spaces 2))
       (when (and (null? acc) (> level 0)) (fail l "The first rule of a definition must be left-aligned"))
       (when (> level (add1 prev-level)) (fail l "The rule is indented too deeply: a rule is indented at most one level (two spaces) below the rule above it"))
       (when (and (> level 0) (vs-component? r0)) (fail l "A rule that does not use a path cannot be indented"))
       (when (and (> level 0) (equal? (rule-target-path r0) ".")) (fail l "The special '.' path is only allowed in top-level rules"))
       (define live (filter (lambda (s) (< (car s) level)) stack))
       (define ctx (for/first ([s (in-list live)] #:when (= (car s) (sub1 level))) s))
       (when (and ctx (not (cadr ctx)) (not (caddr ctx)))
         (fail l "Rule cannot be indented below rule which has no path"))
       (define r (if ctx (in-context r0 (cadr ctx) (caddr ctx)) r0))
       (loop (cdr rs) (cdr is) (cons (list level (context-path r) (rule-codes r)) live) (cons r acc) level)])))

(define (join-path ctx0 p)
  (define ctx (and ctx0 (regexp-replace #rx"[.]$" ctx0 "")))   ; `* product.` is a context too
  (cond [(not ctx) p]
        [(or (not p) (string=? p "") (string=? p ".")) ctx]
        [(string=? ctx "") p]
        [else (string-append ctx "." p)]))
;; a rule's path as context for the rules under it ([+] -> [=]); of `* a and b MS`, the last path
;; (SUSHI's importer test "should apply the last path in a list when multiple paths")
(define (context-path r)
  (define p (match r
              [(rule-flag _ (? pair? more) _) (last more)]
              [_ (rule-target-path r)]))
  (and p (string-replace p "[+]" "[=]")))
(define (rule-codes r)
  (match r
    [(concept-rule cs _ _) cs] [(rule-code-caret cs _ _) cs] [(rule-code-insert cs _) cs]
    [(vs-component _ body) (let ([cs (component-codes body)]) (and (= (length cs) 1) cs))]
    [_ #f]))
;; component-codes : vs-component body -> (listof string)   the concept codes a component names
(define (component-codes body)
  (let walk ([x body])
    (match x
      [(list 'code c _ ...) (list (code-text c))]
      [(? pair?) (append (walk (car x)) (walk (cdr x)))]
      [_ '()])))
(define (code-text c) (if (code-tok? c) (code-tok-text c) c))
(define (in-context r ctx codes)
  (define (jc cs) (if codes (append codes cs) cs))
  (match r
    [(concept-rule cs d df) (concept-rule (jc cs) d df)]
    [(rule-code-caret cs cp v) (rule-code-caret (jc cs) cp v)]
    [(rule-code-insert cs ref) (rule-code-insert (jc cs) ref)]
    [_ (map-rule-path (lambda (p) (join-path ctx p)) r)]))

(define (param-ruleset? reals)
  (and (pair? reals) (eq? (ttype (car reals)) 'KW_RULESET)
       (pair? (cdr reals)) (eq? (ttype (cadr reals)) 'PARAM_RULESET_REFERENCE)))

;; param-ruleset-refused-at : tokens -> Nat | #f   a parameterized RuleSet's definition is not parsed
;; (its body is any tokens, read where it is inserted), but it has the form FSH.g4 gives it:
;;   paramRuleSet : KW_RULESET paramRuleSetRef paramRuleSetContent
;;   paramRuleSetRef : PARAM_RULESET_REFERENCE parameter* lastParameter
;;   paramRuleSetContent : STAR ~(an entity's keyword)*
;; — its parameters, and then a rule's `*`. The index of the token that cannot stand (the number of
;; tokens when the definition ends too soon), #f when it has the form.
(define (param-ruleset-refused-at reals)
  (define n (length reals))
  (let loop ([k 2])
    (define kind (and (< k n) (ttype (list-ref reals k))))
    (cond [(memq kind '(BRACKETED_PARAM PLAIN_PARAM)) (loop (add1 k))]
          [(memq kind '(LAST_BRACKETED_PARAM LAST_PLAIN_PARAM))
           (if (and (< (add1 k) n) (eq? (ttype (list-ref reals (add1 k))) 'STAR)) #f (add1 k))]
          [else k])))

;; KW_RULESET PARAM_RULESET_REFERENCE param* lastParam  then raw body tokens
(define (capture-param-ruleset reals)
  (define name (tval (cadr reals)))
  (define-values (params rest) (splitf-params (cddr reals)))
  (fsh-param-ruleset name params
                     (for/list ([t (in-list rest)]) (cons (ttype t) (tval t)))))

(define (splitf-params toks)
  (let loop ([toks toks] [ps '()])
    (cond
      [(null? toks) (values (reverse ps) '())]
      [(memq (ttype (car toks)) '(BRACKETED_PARAM PLAIN_PARAM))
       (loop (cdr toks) (cons (clean-param (tval (car toks))) ps))]
      [(memq (ttype (car toks)) '(LAST_BRACKETED_PARAM LAST_PLAIN_PARAM))
       (values (reverse (cons (clean-param (tval (car toks))) ps)) (cdr toks))]
      [else (values (reverse ps) toks)])))

(define (clean-param s)
  (regexp-replace* #px"^[\\s\\[]+|[\\]\\s,)]+$" s ""))

;; parse a single entity from source (helper for tests)
(define (parse-fsh-entity str)
  (define ds (parse-fsh-doc str))
  (if (pair? ds) (car ds) (error 'parse-fsh-entity "no entity in: ~s" str)))

;; The parse alone, for tests/antlr-test.rkt (which holds the tokenizer and the parser to the ones
;; ANTLR generates from SUSHI's grammar): what they make of a document before anything else looks at
;; it — no indentation pass, no lint, a parameterized RuleSet's definition left as its tokens.
(module+ syntax
  (provide document-syntax (struct-out syntax))
  ;; A Syntax is (syntax lex-error entities): the offset (from 0) of the first text the tokenizer
  ;; refuses, #f when it takes the whole text; and an EntitySyntax to each entity chunk of the tokens
  ;; (of those before that text), in order.
  ;; An EntitySyntax is (cons (listof Token) Datum | Refused | 'param-ruleset): the chunk's tokens
  ;; (spaces and comments left out) and what the parser makes of them ('param-ruleset: the definition
  ;; of a parameterized RuleSet, which has its form and is otherwise kept as its tokens).
  (struct syntax (lex-error entities) #:transparent)
  ;; document-syntax : String [#:published-only? Boolean] -> Syntax   with `published-only?`, FSH.g4
  ;; alone: not the two forms the parser reads beyond it for fsh/lint to report (descent.rkt)
  (define (document-syntax str #:published-only? [strict? #f])
    (parameterize ([published-only? strict?]) (document-syntax* str)))
  (define (document-syntax* str)
    (define-values (toks problem) (tokenize/partial str))
    (syntax (and problem (sub1 (error-offset problem)))
            (for/list ([ch (in-list (chunk-entities toks))] #:when (ormap real-tok? ch))
              (define reals (filter real-tok? ch))
              (cons reals (cond [(not (param-ruleset? reals)) (descend-entity reals)]
                                [(param-ruleset-refused-at reals) => refused]
                                [else 'param-ruleset])))))
  ;; error-offset : diagnostic -> Nat   the position (from 1) a tokenizer's diagnostic is at
  (define (error-offset d)
    (match (diagnostic-loc d) [(loc _ _ _ position _) position])))

;; The published grammar's side, for tests/descent-test.rkt (which holds the parser to it): what
;; the parser brag builds from grammar.rkt says of the same tokens. The ONLY place grammar.rkt is
;; required.
(module+ grammar
  (require (prefix-in g: "grammar.rkt")
           (only-in brag/support token)
           (only-in racket/list take append*)
           (only-in fhir/diagnostic error-position))
  (provide brag-refused-at brag-refused-at/each-kind brag-reading brag-entity
           ;; a document read with any reader of an entity in the parser's place
           document-diagnostics)
  ;; positioned : (listof Token) -> (listof brag token)   the tokens as brag's parser takes them, with
  ;; the offsets 1 … n (it names the token it stops at by its position)
  (define (positioned toks)
    (for/list ([t (in-list toks)] [k (in-naturals 1)]) (at-offset (ttype t) (tval t) k)))
  (define (at-offset type val k) (token type val #:position k #:line 1 #:column k #:span 1))
  ;; error-at : (listof Token) -> an offset | #f   where brag's parser stops on the tokens; #f when
  ;; it reads them. It names a token; when the tokens run out, the last one.
  (define (error-at toks)
    (with-handlers ([exn:fail? (lambda (e) (or (error-position e) (raise e)))])
      (g:parse-to-datum toks)
      #f))
  ;; brag-refused-at : (listof Token) -> index | #f   the index of the token the published grammar
  ;; cannot take, the number of tokens when they end where more is needed, #f when it reads them.
  ;; brag's parser names the LAST token both for "this token cannot stand here" and for "more is
  ;; needed after it". They are told apart exactly by a token put after the last that no place but an
  ;; entity's first takes (an entity's keyword): the parser stops at it when every token before it
  ;; could stand, and at the token that could not otherwise. A comma is in no rule of the grammar
  ;; (brag's parser refuses a token of a kind it does not know before it reads any): it is given as
  ;; such a keyword too, which nothing takes either.
  (define (brag-refused-at toks)
    (define n (length toks))
    (cond
      [(eq? (ttype (car toks)) 'COMMA) 0]
      [else
       (define known (for/list ([t (in-list toks)] [k (in-naturals 1)])
                       (if (eq? (ttype t) 'COMMA) (at-offset 'KW_ALIAS "," k) (at-offset (ttype t) (tval t) k))))
       (define at (error-at (append known (list (at-offset 'KW_ALIAS "Alias:" (add1 n))))))
       (cond [(<= at n) (sub1 at)]
             [(error-at known) n]
             [else #f])]))
  ;; brag-refused-at/each-kind : (listof Token) (listof Token) -> index | #f   the same, asked the
  ;; slow way (as vcl's test asks its grammar): more is needed when SOME token — `kinds` holds one of
  ;; each kind — put after the last moves the parser's stop past it, or makes an entity. For lists
  ;; without a comma. The test holds the two ways to one answer on a sample.
  (define (brag-refused-at/each-kind toks kinds)
    (define n (length toks))
    (define known (positioned toks))
    (define at (error-at known))
    (cond [(not at) #f]
          [(< at n) (sub1 at)]
          [(for/or ([kind (in-list kinds)])
             (define after (error-at (append known (list (at-offset (ttype kind) (tval kind) (add1 n))))))
             (or (not after) (> after n)))
           n]
          [else (sub1 n)]))
  ;; A BragReading is a Template | a Nat: brag's datum of one token list with each token's value
  ;; replaced by the token's index (every leaf that is not a symbol is a slot), or the index it
  ;; refuses. A context-free parse is decided by the token TYPES alone — the values only ride along
  ;; to the leaves — so brag's parser (~0.4 ms a list) is asked once for each sequence of types.
  (define readings (make-hash))                          ; (listof token-type) -> BragReading
  ;; brag-reading : (listof Token) -> Datum | Nat   the published grammar's reading of one token
  ;; list (an entity's header, a header and one rule, a whole short entity): its datum, or the
  ;; index of the token it refuses
  (define (brag-reading toks)
    (define reading
      (hash-ref! readings (map token-struct-type toks)
                 (lambda ()
                   (or (brag-refused-at toks)
                       (g:parse-to-datum (for/list ([t (in-list toks)] [k (in-naturals)]) (at-offset (ttype t) k (add1 k))))))))
    (if (pair? reading)
        (let fill ([d reading])
          (cond [(pair? d) (cons (fill (car d)) (fill (cdr d)))]
                [(exact-nonnegative-integer? d) (tval (list-ref toks d))]
                [else d]))
        reading))
  ;; brag-entity : EntityReader   the entity as the published grammar reads it. brag's parser is
  ;; superlinear in an entity's length (IPS's Composition profile: 105 s as one parse), so the entity
  ;; is read RULE BY RULE: its header alone, then the header with each `*` rule, keeping the rule
  ;; node each parse adds. A header that is not an entity alone (a RuleSet's wants a rule) is read
  ;; with the first rule. What a list refuses is refused in the entity where that token stands.
  (define (brag-entity reals)
    (match-define (cons header groups) (star-groups reals))
    (define h (length header))
    ;; in-entity : Nat Nat -> Refused   index `at` of the header and the rule that begins at `start`
    (define (in-entity at start) (refused (if (< at h) at (+ start (- at h)))))
    (define alone (if (null? header) 0 (brag-reading header)))
    (cond
      [(null? groups) (if (pair? alone) alone (refused alone))]
      [else
       (define with-first (brag-reading (append header (car groups))))
       (cond
         [(and (not (pair? alone)) (not (pair? with-first))) (in-entity with-first h)]
         [else
          (define items                                  ; the entity's rule name, name and metadata
            (if (pair? alone)
                (cadr alone)
                (let ([one (cadr with-first)]) (take one (sub1 (length one))))))
          (let loop ([groups groups] [start h] [rules '()])
            (cond
              [(null? groups) (list 'entity (append items (append* (reverse rules))))]
              [else
               (define reading (brag-reading (append header (car groups))))
               (if (pair? reading)
                   (loop (cdr groups) (+ start (length (car groups))) (cons (list-tail (cadr reading) (length items)) rules))
                   (in-entity reading start))]))])]))
  ;; star-groups : tokens -> (cons header-tokens (listof rule-token-group)), split at STAR tokens
  (define (star-groups reals)
    (let loop ([ts reals] [cur '()] [groups '()])
      (cond
        [(null? ts) (reverse (cons (reverse cur) groups))]
        [(eq? (ttype (car ts)) 'STAR) (loop (cdr ts) (list (car ts)) (cons (reverse cur) groups))]
        [else (loop (cdr ts) (cons (car ts) cur) groups)]))))

(module+ test
  (require rackunit (only-in fhir/diagnostic diagnostic->string exn:fail:diagnostic-diagnostic))
  ;; diagnostics: positioned, in words, "ends after" when the entity runs out
  (define (diag src) (with-handlers ([exn:fail:diagnostic? (lambda (e) (diagnostic->string (exn:fail:diagnostic-diagnostic e)))])
                       (parse-fsh-doc src #:source "t.fsh") #f))
  (check-equal? (diag "Profile: P\nParent: Patient\n* gender = #male ^short used\n")
                "t.fsh:3:18: fsh parse error: unexpected caret sequence `^short`")
  (check-equal? (diag "Profile: P\nParent: Patient\n* name ^short =\n") "t.fsh:3:15: fsh parse error: the entity ends after `=`")
  (check-equal? (diag "Profile: P\nParent: Patient\n* name ^short = = 3\n") "t.fsh:3:17: fsh parse error: unexpected equal `=`")
  (check-equal? (cdr (car (parse-fsh-doc/located "Alias: A = http://x\n\nProfile: P\nParent: Patient\n" #:source "t.fsh")))
                (loc "t.fsh" 1 1 1 6))
  ;; indentation: SUSHI's rules, each a parse error at the rule
  (check-equal? (diag "Profile: P\nParent: Patient\n  * name 1..1\n")
                "t.fsh:3:5: fsh parse error: The first rule of a definition must be left-aligned")
  (check-equal? (diag "Profile: P\nParent: Patient\n* ^url = \"http://x\"\n  * name 1..1\n")
                "t.fsh:4:5: fsh parse error: Rule cannot be indented below rule which has no path")
  (check-equal? (diag "Instance: I\nInstanceOf: Patient\n* name.family = \"f\"\n    * id = \"b\"\n")
                "t.fsh:4:7: fsh parse error: The rule is indented too deeply: a rule is indented at most one level (two spaces) below the rule above it")
  (check-equal? (diag "ValueSet: V\n* include codes from system ZOO\n  * include codes from system X\n")
                "t.fsh:3:5: fsh parse error: A rule that does not use a path cannot be indented")
  (check-equal? (diag "Profile: P\nParent: Patient\n* name 1..1\n  * given 1..1\n") #f)
  ;; an Invariant's indented rules continue the path above them, as any entity's do (they were read
  ;; as written at the top level: `id` for `requirements.id`)
  (check-equal? (fsh-invariant-rules (parse-fsh-entity "Invariant: i\nSeverity: #error\n* requirements\n  * id = \"req-id\"\n"))
                (list (rule-path "requirements") (rule-assign "requirements.id" "req-id" #f)))
  ;; the same rule shapes with other values are the same trees with those values, and each mistake
  ;; is said at its own place
  (check-equal? (parse-fsh-entity "Profile: A\nParent: Patient\n* name 1..1 MS\n* gender 0..1\n")
                (fsh-profile "A" '((parent . "Patient")) (list (rule-card "name" "1..1" '(MS)) (rule-card "gender" "0..1" '()))))
  (check-equal? (parse-fsh-entity "Profile: B\nParent: Observation\n* code 1..1 MS\n* value[x] 0..1\n")
                (fsh-profile "B" '((parent . "Observation")) (list (rule-card "code" "1..1" '(MS)) (rule-card "value[x]" "0..1" '()))))
  (check-equal? (diag "Profile: A\nParent: Patient\n* name 1..1 MS\n* gender = = 3\n") "t.fsh:4:12: fsh parse error: unexpected equal `=`")
  (check-equal? (diag "Profile: B\nParent: Patient\n* code 1..1 MS\n* status = = 3\n") "t.fsh:4:12: fsh parse error: unexpected equal `=`")
  ;; more is needed: after the entity's last token; after a rule's, when another rule follows; a
  ;; header that ends too soon before a rule (and a rule where none can stand) refuses the rule's `*`
  (check-equal? (diag "Profile: P\nParent: Patient\n* name from\n") "t.fsh:3:8: fsh parse error: the entity ends after `from`")
  (check-equal? (diag "Profile: P\nParent: Patient\n* name ^short =\n* gender 1..1\n") "t.fsh:3:15: fsh parse error: the rule ends after `=`")
  (check-equal? (diag "Profile: P\n") "t.fsh:1:10: fsh parse error: the entity ends after `P`")
  (check-equal? (diag "Profile: P\n* name 1..1\n") "t.fsh:1:11: fsh parse error: unexpected star `\\n* `")
  (check-equal? (diag "Alias: A = B\n* name 1..1\n") "t.fsh:1:13: fsh parse error: unexpected star `\\n* `")
  (check-equal? (diag "RuleSet: R\n") "t.fsh:1:9: fsh parse error: the entity ends after `R`")
  ;; the first token that cannot stand is the one refused (a comma after it is not), and a token is
  ;; shown as it is written
  (check-equal? (diag "Profile: P\nParent: Patient\n* x = = 3 , 4\n") "t.fsh:3:7: fsh parse error: unexpected equal `=`")
  (check-equal? (diag "Profile: P\nParent: Patient\n* name 1..1 $sct#\"a b\"\n") "t.fsh:3:13: fsh parse error: unexpected code `$sct#\"a b\"`")
  (check-equal? (diag "Profile: P\nParent: Patient\n* valueQuantity = 7.1 %\n")
                "t.fsh:3:23: fsh parse error: unexpected sequence `%` — a quantity's UCUM unit is quoted: `7.1 '%'`")
  (check-equal? (diag "nothing\n") "t.fsh:1:1: fsh parse error: unexpected sequence `nothing`")
  ;; every entity that parses, every entity's parse error, and the lint's findings
  (let-values ([(es ds) (parse-fsh-doc/diagnostics
                         "Profile: P\nParent: Patient\n\nProfile: P\nParent: Observation\n\nProfile: Q\nParent: Patient\n* name ^short =\n"
                         #:source "t.fsh")])
    (check-equal? (length es) 2)
    (check-equal? (map diagnostic->string ds)
                  '("t.fsh:9:15: fsh parse error: the entity ends after `=`"
                    "t.fsh:4:1: fsh lint error: Profile named P already exists"))))
