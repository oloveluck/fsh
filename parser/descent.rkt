#lang racket/base

;;; descent.rkt — THE PARSER of FSH: one entity's tokens -> its tree, by recursive descent, written
;;; by hand.
;;;
;;; The grammar it reads is published as SUSHI publishes it (FSH.g4, vendored beside this file) and
;;; as a brag grammar ported from that (grammar.rkt). Neither is what runs: this module is. brag's
;;; parser is general (it reads any context-free grammar), costs ~70 µs a token and is superlinear
;;; in an entity's length; FSH is decided by a token or two of lookahead nearly everywhere, so it is
;;; read here directly, a function to a rule, in time linear in the tokens.
;;;
;;; The published grammar is held to this parser (tests/descent-test.rkt): for every text of the
;;; vendored guides, of SUSHI's importer tests, of the generated and the broken entities and of
;;; every short sequence of tokens, the parser brag builds from grammar.rkt gives the tree this one
;;; gives, or refuses at the token this one refuses at.
;;;
;;; The shape of the reading. An entity is a header (its keyword, its name, its metadata) and then
;;; its rules, each beginning with a `*` (a STAR token, which no other part of a rule contains). So
;;; the header is read up to the first STAR and each rule between two STARs. A rule is one of the
;;; kinds its entity allows (`rule-contexts`: the grammar's alternatives, in the grammar's order):
;;; each kind is tried on the rule's tokens, and the first that reads ALL of them is the rule. Inside
;;; a kind the reading is deterministic — each choice is made by the next token or two — but for two
;;; places where the grammar needs more (`obeys-rule/no-path` and `obeys-rule/path`,
;;; `vs-component-rule`), which try each reading.
;;;
;;; Where the grammar reads a text two ways, the reading is the one ANTLR's parser gives for
;;; FSH.g4 — the first alternative that reads the text, a loop that goes on while it can — and
;;; tests/antlr-test.rkt holds each to ANTLR itself:
;;;   - a value: the earlier alternative of `value` — a NUMBER, DATETIME or TIME is itself and not
;;;     a name, `true` a bool, a CODE (with its display) a code and not a quantity (`value!`);
;;;   - a rule two kinds read: the kind the grammar lists first — in a ValueSet `* ^x = v` is a
;;;     caretValueRule and `* insert R` an insertRule (not the code forms with no code); in a
;;;     RuleSet they are the sdRule's, `* insert R(x)` too (until 2026-12-07 that one was read as
;;;     a codeInsertRule, as brag's parser answers: the test names the form and counts it), and
;;;     `* #a "d"` a concept (not a vsComponent);
;;;   - `from valueset A and system and where and x`: the names `system`, `where` and x, as the
;;;     official grammar's `(KW_AND name)*` takes them. Read the other way it is the system `and`,
;;;     filtered `where and x`. brag's parser answers one or the other by whether the names before
;;;     `and system` are odd or even in number, which is no rule of the language: the test counts
;;;     the texts on which it answers otherwise.
;;;
;;; Three things are read that FSH.g4 does not have (`published-only?` below): an added element
;;; without its short and a Mapping's Target without its quotes, for fsh/lint to report, and a
;;; `"""` string as an Invariant's Expression or a mapping comment, as SUSHI v3.21 reads it.
;;;
;;; What is not FSH is refused at a token: the first that no FSH text could hold where it stands,
;;; the end of the tokens counted as one. A reading that stops refuses the token it stops at; the
;;; kinds of a rule are tried in turn, and the token refused is the farthest any of them reached.
;;;
;;; A Token is a token-struct (token.rkt): a symbol type (KW_PROFILE, SEQUENCE, STAR, …) and a value
;;; (a string, a number for NUMBER, a code-tok for CODE).
;;; A Datum is brag's `parse-to-datum` for the grammar's start rule `entity`: rule names as heads,
;;; a token kept by the grammar as its value, a token cut with `/` (KW_PROFILE, STAR, EQUAL, ARROW,
;;; COLON, KW_INSERT …) left out, `@mostAlphaKeywords` spliced into `name` and `path`:
;;;   (entity (profile (name "P") (sdMetadata (parent (name "Patient")))
;;;                    (sdRule (cardRule (path "name") "1..1" (flag "MS")))))
;;; A Refused is (refused at): the index, among the entity's tokens, of the token that cannot stand
;;; where it does; the number of tokens when the entity ends where more is needed. A rule that ends
;;; where more is needed refuses the STAR of the next rule.
;;; A Reading (of a header, of a rule) is a Datum, or a Nat: the index of the token it refuses.
;;; A Cursor is (cursor tokens i end fail): the entity's tokens, the index of the next one (advanced
;;; by mutation, local to one reading), the index the part being read ends before, and the escape
;;; that takes the index refused.

(require racket/contract
         (only-in "token.rkt" token-struct? token-struct-type token-struct-val))

(provide (struct-out refused)
         published-only?
         (contract-out
          ;; descend-entity : (listof Token) -> Datum | Refused
          [descend-entity (-> (listof token-struct?) (or/c pair? refused?))]))

(struct refused (at) #:transparent)

;; Three things are read that FSH.g4 (as the FSH specification posts it: SUSHI v3.8.0's) does not
;; have. Two because SUSHI's parser recovers from them and its importer then says what is missing,
;; as fsh/lint does here: an added element without its short (`* x 0..1 string`) and a Mapping's
;; `Target:` without its quotes. And one SUSHI's later grammar reads (v3.21.0 on): a `"""` string as
;; an Invariant's `Expression:` or a mapping rule's comment. `published-only?` reads FSH.g4 alone:
;; tests/antlr-test.rkt sets it to hold this parser to the one ANTLR generates from that file.
(define published-only? (make-parameter #f))

;; ---- the tokens ---------------------------------------------------------------------------------
;; the keywords that are also names and paths (grammar.rkt's @mostAlphaKeywords)
(define most-alpha-keywords
  '(KW_MS KW_SU KW_TU KW_NORMATIVE KW_DRAFT KW_FROM KW_CONTAINS KW_NAMED KW_AND KW_ONLY KW_OR
    KW_OBEYS KW_TRUE KW_FALSE KW_INCLUDE KW_EXCLUDE KW_CODES KW_WHERE KW_VSREFERENCE KW_SYSTEM
    KW_CONTENTREFERENCE))
;; name, path : SEQUENCE | NUMBER | DATETIME | TIME | mostAlphaKeywords
(define name-types (append '(SEQUENCE NUMBER DATETIME TIME) most-alpha-keywords))
(define flag-types '(KW_MOD KW_MS KW_SU KW_TU KW_NORMATIVE KW_DRAFT))
(define strength-types '(KW_EXAMPLE KW_PREFERRED KW_EXTENSIBLE KW_REQUIRED))

;; ---- the cursor ---------------------------------------------------------------------------------
(struct cursor (tokens [i #:mutable] end fail))

;; peek : Cursor [Nat] -> Symbol|#f   the type of the token `ahead` places on, #f past the part's end
(define (peek c [ahead 0])
  (define k (+ (cursor-i c) ahead))
  (and (< k (cursor-end c)) (token-struct-type (vector-ref (cursor-tokens c) k))))
;; at-end? : Cursor -> Boolean
(define (at-end? c) (= (cursor-i c) (cursor-end c)))
;; next! : Cursor -> Value   the next token's value, read
(define (next! c)
  (begin0 (token-struct-val (vector-ref (cursor-tokens c) (cursor-i c)))
          (set-cursor-i! c (add1 (cursor-i c)))))
;; refuse! : Cursor [Nat] -> none   the next token (or the one `ahead` places on, the part's end at
;; the farthest) cannot stand where it does
(define (refuse! c [ahead 0])
  ((cursor-fail c) (min (cursor-end c) (+ (cursor-i c) ahead))))
;; take! : Cursor (listof Symbol) -> Value   the next token, which must be of one of these types
(define (take! c types)
  (if (memq (peek c) types) (next! c) (refuse! c)))
;; finish! : Cursor Datum -> Datum   the datum, when every token of the part was read
(define (finish! c d) (if (at-end? c) d (refuse! c)))
;; many! : Cursor (listof Symbol) (Value -> Datum) -> (listof Datum)   the tokens of these types
;; that come next, each made a datum
(define (many! c types f)
  (let loop ()
    (if (memq (peek c) types) (let ([d (f (next! c))]) (cons d (loop))) '())))

;; read-part : (vectorof Token) Nat Nat (Cursor -> Datum) -> Reading   a reading of the tokens from
;; index `start` to before `end`: its datum, or the index of the token it refuses
(define (read-part tokens start end reader)
  (let/ec fail (reader (cursor tokens start end fail))))
;; first-reading : (vectorof Token) Nat Nat (listof (Cursor -> Datum)) -> Reading   the first of
;; these readings that takes the tokens; when none does, the farthest token one of them refused
(define (first-reading tokens start end readers)
  (let loop ([readers readers] [far start])
    (cond [(null? readers) far]
          [else (define r (read-part tokens start end (car readers)))
                (if (pair? r) r (loop (cdr readers) (max far r)))])))

;; ---- names, paths, values -----------------------------------------------------------------------
;; name : Cursor -> Datum   (name v)
(define (name! c) (list 'name (take! c name-types)))
;; path : Cursor -> Datum   (path v)
(define (path! c) (list 'path (take! c name-types)))
;; flags : Cursor -> (listof Datum)   flag*  ((flag v) …)
(define (flags! c) (many! c flag-types (lambda (v) (list 'flag v))))

;; value! : Cursor -> Datum   value : STRING | MULTILINE_STRING | NUMBER | DATETIME | TIME
;;   | reference | canonical | code | quantity | ratio | bool | name
;; told by its first token, and after a number, a unit or a code by the token that follows it. The
;; grammar reads some of these two ways: a NUMBER, DATETIME or TIME is also a name, KW_TRUE and
;; KW_FALSE are names too, and a CODE (with its display) is also a quantity without a number. The
;; earlier alternative is the reading — (value 3), (value (bool "true")), (value (code …)).
(define (value! c)
  (list 'value
        (case (peek c)
          [(STRING MULTILINE_STRING DATETIME TIME) (next! c)]
          [(NUMBER)
           (case (peek c 1)
             [(UNIT CODE) (quantity-or-ratio! c)]
             [(COLON) (ratio! c (list 'ratioPart (next! c)))]
             [else (next! c)])]
          [(UNIT) (quantity-or-ratio! c)]
          ;; code : CODE STRING?   — the left part of a ratio when a colon follows
          [(CODE)
           (define code (next! c))
           (define display (if (eq? (peek c) 'STRING) (list (next! c)) '()))
           (if (eq? (peek c) 'COLON)
               (ratio! c (list 'ratioPart (list* 'quantity code display)))
               (list* 'code code display))]
          ;; reference : REFERENCE STRING?
          [(REFERENCE)
           (define r (next! c))
           (if (eq? (peek c) 'STRING) (list 'reference r (next! c)) (list 'reference r))]
          [(CANONICAL) (list 'canonical (next! c))]
          [(KW_TRUE KW_FALSE) (list 'bool (next! c))]
          [else (name! c)])))
;; quantity : Cursor -> Datum   quantity : NUMBER? (UNIT | CODE) STRING?
(define (quantity! c)
  (define number (if (eq? (peek c) 'NUMBER) (list (next! c)) '()))
  (define unit (take! c '(UNIT CODE)))
  (define display (if (eq? (peek c) 'STRING) (list (next! c)) '()))
  (cons 'quantity (append number (list unit) display)))
;; quantity-or-ratio : Cursor -> Datum   a quantity, or the ratio it begins when a colon follows
(define (quantity-or-ratio! c)
  (define q (quantity! c))
  (if (eq? (peek c) 'COLON) (ratio! c (list 'ratioPart q)) q))
;; ratio : Cursor Datum -> Datum   ratio : ratioPart COLON ratioPart, its left part read, at the colon
(define (ratio! c left)
  (next! c)
  (list 'ratio left (ratio-part! c)))
;; ratio-part : Cursor -> Datum   ratioPart : NUMBER | quantity
(define (ratio-part! c)
  (list 'ratioPart
        (case (peek c)
          [(NUMBER) (if (memq (peek c 1) '(UNIT CODE)) (quantity! c) (next! c))]
          [(UNIT CODE) (quantity! c)]
          [else (refuse! c)])))

;; target-type : Cursor -> Datum   targetType : name | referenceType | canonical | codeableReferenceType
(define (target-type! c)
  (list 'targetType
        (case (peek c)
          [(REFERENCE) (list 'referenceType (next! c))]
          [(CANONICAL) (list 'canonical (next! c))]
          [(CODEABLE_REFERENCE) (list 'codeableReferenceType (next! c))]
          [else (name! c)])))
;; element-type : Cursor -> Datum   elementType : SEQUENCE | NUMBER | referenceType | canonical
;;                                                 | codeableReferenceType
(define (element-type! c)
  (list 'elementType
        (case (peek c)
          [(SEQUENCE NUMBER) (next! c)]
          [(REFERENCE) (list 'referenceType (next! c))]
          [(CANONICAL) (list 'canonical (next! c))]
          [(CODEABLE_REFERENCE) (list 'codeableReferenceType (next! c))]
          [else (refuse! c)])))
;; ruleset-ref : Cursor -> Datum   RULESET_REFERENCE | paramRuleSetRef
;;   paramRuleSetRef : PARAM_RULESET_REFERENCE parameter* lastParameter
(define (ruleset-ref! c)
  (case (peek c)
    [(RULESET_REFERENCE) (next! c)]
    [(PARAM_RULESET_REFERENCE)
     (define ref (next! c))
     (define params (many! c '(BRACKETED_PARAM PLAIN_PARAM) (lambda (v) (list 'parameter v))))
     (define last (take! c '(LAST_BRACKETED_PARAM LAST_PLAIN_PARAM)))
     (append (list 'paramRuleSetRef ref) params (list (list 'lastParameter last)))]
    [else (refuse! c)]))
;; code : Cursor -> Datum   code : CODE STRING?
(define (code! c)
  (define ct (take! c '(CODE)))
  (if (eq? (peek c) 'STRING) (list 'code ct (next! c)) (list 'code ct)))
;; optional-path : Cursor Symbol -> (listof Datum)   `path?` before a token of type `after`: none
;; when that token comes first, else one path (the token types that begin these rules are no path)
(define (optional-path! c after)
  (if (eq? (peek c) after) '() (list (path! c))))
;; short-and-definition : Cursor -> (listof Value)   (STRING (STRING | MULTILINE_STRING)?)?
(define (short-and-definition! c)
  (if (eq? (peek c) 'STRING)
      (let ([short (next! c)])
        (if (memq (peek c) '(STRING MULTILINE_STRING)) (list short (next! c)) (list short)))
      '()))
;; separated! : Cursor Symbol (Cursor -> Datum) Boolean -> (listof Datum)   x (SEP x)*, the
;; separators' values kept between the items when `keep?`
(define (separated! c sep item! keep?)
  (let loop ([acc (list (item! c))])
    (if (eq? (peek c) sep)
        (let* ([s (next! c)] [x (item! c)]) (loop (if keep? (list* x s acc) (cons x acc))))
        (reverse acc))))

;; ---- the rules ----------------------------------------------------------------------------------
;; Each reads one rule's tokens after its STAR, all of them, or refuses a token. Rule : its grammar
;; line.

;; cardRule : STAR path CARD flag*
(define (card-rule c)
  (define p (path! c))
  (define card (take! c '(CARD)))
  (finish! c (list* 'cardRule p card (flags! c))))
;; flagRule : STAR path (KW_AND path)* flag+
(define (flag-rule c)
  (define paths (separated! c 'KW_AND path! #t))
  (define fs (flags! c))
  (when (null? fs) (refuse! c))
  (finish! c (cons 'flagRule (append paths fs))))
;; valueSetRule : STAR path KW_FROM name strength?
(define (value-set-rule c)
  (define p (path! c))
  (define from (take! c '(KW_FROM)))
  (define n (name! c))
  (define s (if (memq (peek c) strength-types) (list (list 'strength (next! c))) '()))
  (finish! c (list* 'valueSetRule p from n s)))
;; fixedValueRule : STAR path EQUAL value KW_EXACTLY?
(define (fixed-value-rule c)
  (define p (path! c))
  (take! c '(EQUAL))
  (define v (value! c))
  (finish! c (if (eq? (peek c) 'KW_EXACTLY) (list 'fixedValueRule p v (next! c)) (list 'fixedValueRule p v))))
;; containsRule : STAR path KW_CONTAINS item (KW_AND item)*
(define (contains-rule c)
  (define p (path! c))
  (define kw (take! c '(KW_CONTAINS)))
  (finish! c (list* 'containsRule p kw (separated! c 'KW_AND item! #t))))
;; item : name (KW_NAMED name)? CARD flag*
(define (item! c)
  (define n (name! c))
  (define named (if (eq? (peek c) 'KW_NAMED) (let* ([k (next! c)] [m (name! c)]) (list k m)) '()))
  (define card (take! c '(CARD)))
  (append (list 'item n) named (list card) (flags! c)))
;; onlyRule : STAR path KW_ONLY targetType (KW_OR targetType)*
(define (only-rule c)
  (define p (path! c))
  (define kw (take! c '(KW_ONLY)))
  (finish! c (list* 'onlyRule p kw (separated! c 'KW_OR target-type! #t))))
;; obeysRule : STAR path? KW_OBEYS name (KW_AND name)*
;; `obeys` is a path too, so a rule that begins with it is read both ways: without a path
;; (`* obeys a and b`) and with the path `obeys` (`* obeys obeys a`); no rule is both.
(define (obeys-rule/no-path c) (obeys! c '()))
(define (obeys-rule/path c) (obeys! c (list (path! c))))
;; obeys! : Cursor (listof Datum) -> Datum   KW_OBEYS name (KW_AND name)*, after the path read
(define (obeys! c p)
  (define kw (take! c '(KW_OBEYS)))
  (finish! c (append (list 'obeysRule) p (list kw) (separated! c 'KW_AND name! #t))))
;; caretValueRule : STAR path? caretPath EQUAL value
(define (caret-value-rule c)
  (define p (optional-path! c 'CARET_SEQUENCE))
  (define cp (list 'caretPath (take! c '(CARET_SEQUENCE))))
  (take! c '(EQUAL))
  (define v (value! c))
  (finish! c (append (list 'caretValueRule) p (list cp v))))
;; codeCaretValueRule : STAR CODE* caretPath EQUAL value
(define (code-caret-value-rule c)
  (define codes (many! c '(CODE) values))
  (define cp (list 'caretPath (take! c '(CARET_SEQUENCE))))
  (take! c '(EQUAL))
  (define v (value! c))
  (finish! c (append (list 'codeCaretValueRule) codes (list cp v))))
;; mappingRule : STAR path? ARROW STRING (STRING | MULTILINE_STRING)? CODE?
(define (mapping-rule c)
  (define p (optional-path! c 'ARROW))
  (take! c '(ARROW))
  (define target (take! c '(STRING)))
  (define comment (if (memq (peek c) (if (published-only?) '(STRING) '(STRING MULTILINE_STRING))) (list (next! c)) '()))
  (define code (if (eq? (peek c) 'CODE) (list (next! c)) '()))
  (finish! c (append (list 'mappingRule) p (list target) comment code)))
;; insertRule : STAR path? KW_INSERT (RULESET_REFERENCE | paramRuleSetRef)
(define (insert-rule c)
  (define p (optional-path! c 'KW_INSERT))
  (take! c '(KW_INSERT))
  (finish! c (append (list 'insertRule) p (list (ruleset-ref! c)))))
;; codeInsertRule : STAR CODE* KW_INSERT (RULESET_REFERENCE | paramRuleSetRef)
(define (code-insert-rule c)
  (define codes (many! c '(CODE) values))
  (take! c '(KW_INSERT))
  (finish! c (append (list 'codeInsertRule) codes (list (ruleset-ref! c)))))
;; addCRElementRule : STAR path CARD flag* KW_CONTENTREFERENCE (SEQUENCE | CODE)
;;                    (STRING (STRING | MULTILINE_STRING)?)?
(define (add-cr-element-rule c)
  (define p (path! c))
  (define card (take! c '(CARD)))
  (define fs (flags! c))
  (define kw (take! c '(KW_CONTENTREFERENCE)))
  (define ref (take! c '(SEQUENCE CODE)))
  (define short (short-and-definition! c))
  (when (and (null? short) (published-only?)) (refuse! c))
  (finish! c (append (list 'addCRElementRule p card) fs (list kw ref) short)))
;; addElementRule : STAR path CARD flag* targetType (/KW_OR targetType)* STRING (STRING | MULTILINE_STRING)?
;;                | STAR path CARD flag* elementType (/KW_OR elementType)*
;; (the `or` is cut: kept, it was the first string of the datum and was read as the short)
;; With its short the rule is FSH.g4's: a type may be a keyword, and a flag keyword before the
;; types may be the first type (`* x 0..1 N TU "s"`: the flag N, the type TU; `* x 0..1 MS or TU
;; "s"`: no flag, the types MS and TU). `(add-element-rule/short k)` reads k flags and then the
;; types; the rule's reader tries every k the tokens allow, the most flags first (no rule is read
;; two ways: the types end at the short and alternate with `or`).
(define ((add-element-rule/short k) c)
  (define p (path! c))
  (define card (take! c '(CARD)))
  (define fs (for/list ([_ (in-range k)]) (list 'flag (take! c flag-types))))
  (define types (separated! c 'KW_OR target-type! #f))
  (define short (take! c '(STRING)))
  (define definition (if (memq (peek c) '(STRING MULTILINE_STRING)) (list (next! c)) '()))
  (finish! c (append (list 'addElementRule p card) fs types (list short) definition)))
;; without its short (not FSH.g4's rule: fsh/lint reports the short missing): types that are no keyword
(define (add-element-rule/no-short c)
  (when (published-only?) (refuse! c))
  (define p (path! c))
  (define card (take! c '(CARD)))
  (define fs (flags! c))
  (finish! c (append (list 'addElementRule p card) fs (separated! c 'KW_OR element-type! #f))))
;; add-element-rule : RuleReader   the rule with its short, for each number of flags; then without
(define (add-element-rule tokens star end)
  (define flags (let loop ([k (+ star 3)] [n 0])
                  (if (and (< k end) (memq (token-struct-type (vector-ref tokens k)) flag-types)) (loop (add1 k) (add1 n)) n)))
  (first-reading tokens (add1 star) end
                 (append (for/list ([k (in-range flags -1 -1)]) (add-element-rule/short k))
                         (list add-element-rule/no-short))))
;; pathRule : STAR path
(define (path-rule c) (finish! c (list 'pathRule (path! c))))
;; concept : STAR CODE+ STRING? (STRING | MULTILINE_STRING)?
;; (one STRING is the first optional or the second: the datum is the same)
(define (concept c)
  (define codes (many! c '(CODE) values))
  (when (null? codes) (refuse! c))
  (define strings
    (case (peek c)
      [(STRING) (let ([s (next! c)]) (if (memq (peek c) '(STRING MULTILINE_STRING)) (list s (next! c)) (list s)))]
      [(MULTILINE_STRING) (list (next! c))]
      [else '()]))
  (finish! c (append (list 'concept) codes strings)))

;; vsComponent : STAR (KW_INCLUDE | KW_EXCLUDE)? (vsConceptComponent | vsFilterComponent)
;; After `from valueset A and B …` the grammar allows `and system S`, and `system` is a name too:
;; `and system` there is one more name, or the system that ends the list. `choice` says which the
;; reading takes: #f — every `and system` is a name; k — the k-th `and system` of the names (from
;; 0) begins the system. `vs-component-rule` tries each, the names first: one form is read both
;; ways (the file's header), and the names are its reading.
(define ((vs-component choice) c)
  (define ie (if (memq (peek c) '(KW_INCLUDE KW_EXCLUDE)) (list (next! c)) '()))
  (define body
    (case (peek c)
      ;; vsConceptComponent : code vsComponentFrom?
      [(CODE) (let ([cd (code! c)])
                (if (at-end? c) (list 'vsConceptComponent cd) (list 'vsConceptComponent cd (vs-component-from! c choice))))]
      ;; vsFilterComponent : KW_CODES vsComponentFrom (KW_WHERE vsFilterList)?
      [(KW_CODES) (let* ([kw (next! c)] [from (vs-component-from! c choice)])
                    (if (eq? (peek c) 'KW_WHERE)
                        (let ([w (next! c)]) (list 'vsFilterComponent kw from w (vs-filter-list! c)))
                        (list 'vsFilterComponent kw from)))]
      [else (refuse! c)]))
  (finish! c (append (list 'vsComponent) ie (list body))))
;; vsComponentFrom : KW_FROM (vsFromSystem (KW_AND vsFromValueset)? | vsFromValueset (KW_AND vsFromSystem)?)
(define (vs-component-from! c choice)
  (define from (take! c '(KW_FROM)))
  (case (peek c)
    [(KW_SYSTEM)
     (define s (vs-from-system! c))
     (if (eq? (peek c) 'KW_AND)
         (let ([a (next! c)]) (list 'vsComponentFrom from s a (vs-from-valueset! c #f)))
         (list 'vsComponentFrom from s))]
    [(KW_VSREFERENCE)
     (define v (vs-from-valueset! c choice))
     (if (eq? (peek c) 'KW_AND)
         (let ([a (next! c)]) (list 'vsComponentFrom from v a (vs-from-system! c)))
         (list 'vsComponentFrom from v))]
    [else (refuse! c)]))
;; vsFromSystem : KW_SYSTEM name
(define (vs-from-system! c) (let ([kw (take! c '(KW_SYSTEM))]) (list 'vsFromSystem kw (name! c))))
;; vsFromValueset : KW_VSREFERENCE name (KW_AND name)*   — the names up to the `and system` that
;; `choice` makes the system (left unread), every `and` name when it makes none
(define (vs-from-valueset! c choice)
  (define kw (take! c '(KW_VSREFERENCE)))
  (define names
    (let loop ([acc (list (name! c))] [systems 0])
      (define system? (and (eq? (peek c) 'KW_AND) (eq? (peek c 1) 'KW_SYSTEM)))
      (cond [(and system? (eqv? systems choice)) (reverse acc)]
            [(eq? (peek c) 'KW_AND) (let* ([a (next! c)] [n (name! c)]) (loop (list* n a acc) (if system? (add1 systems) systems)))]
            [else (reverse acc)])))
  (list* 'vsFromValueset kw names))
;; vsFilterList : vsFilterDefinition (KW_AND vsFilterDefinition)*
(define (vs-filter-list! c) (cons 'vsFilterList (separated! c 'KW_AND vs-filter-definition! #t)))
;; vsFilterDefinition : name vsFilterOperator vsFilterValue?
;;   vsFilterOperator : EQUAL | SEQUENCE      vsFilterValue : code | bool | REGEX | STRING
(define (vs-filter-definition! c)
  (define n (name! c))
  (define op (list 'vsFilterOperator (take! c '(EQUAL SEQUENCE))))
  (define v (case (peek c)
              [(CODE) (list (list 'vsFilterValue (code! c)))]
              [(KW_TRUE KW_FALSE) (list (list 'vsFilterValue (list 'bool (next! c))))]
              [(REGEX STRING) (list (list 'vsFilterValue (next! c)))]
              [else '()]))
  (list* 'vsFilterDefinition n op v))

;; ---- a rule, among the kinds its entity allows ----------------------------------------------------
;; A RuleReader is ((vectorof Token) Nat Nat -> Reading): the rule whose STAR is at the first index
;; and that ends before the second, read as one kind.
;; reading : (Cursor -> Datum) … -> RuleReader   the first of these readings (after the STAR)
(define ((reading . readers) tokens star end) (first-reading tokens (add1 star) end readers))
;; vs-component-rule : RuleReader   every `and system` a name; else, in turn, each the system
(define (vs-component-rule tokens star end)
  (define systems (for/sum ([k (in-range (add1 star) (sub1 end))])
                    (if (and (eq? (token-struct-type (vector-ref tokens k)) 'KW_AND)
                             (eq? (token-struct-type (vector-ref tokens (add1 k))) 'KW_SYSTEM))
                        1 0)))
  (first-reading tokens (add1 star) end
                 (cons (vs-component #f) (for/list ([k (in-range systems)]) (vs-component k)))))

;; the rule readers by kind
(define rule-readers
  (hasheq 'cardRule (reading card-rule) 'flagRule (reading flag-rule) 'valueSetRule (reading value-set-rule)
          'fixedValueRule (reading fixed-value-rule) 'containsRule (reading contains-rule)
          'onlyRule (reading only-rule) 'obeysRule (reading obeys-rule/no-path obeys-rule/path)
          'caretValueRule (reading caret-value-rule) 'insertRule (reading insert-rule)
          'pathRule (reading path-rule) 'addElementRule add-element-rule
          'addCRElementRule (reading add-cr-element-rule) 'concept (reading concept)
          'codeCaretValueRule (reading code-caret-value-rule) 'codeInsertRule (reading code-insert-rule)
          'vsComponent vs-component-rule 'mappingRule (reading mapping-rule)))

;; An Alternative is (alternative RuleReader (listof Symbol)): a rule kind's reader and the rule
;; names that wrap its datum, the outermost first — sdRule's cardRule inside a RuleSet is wrapped
;; (ruleSetRule (sdRule …)).
;; A RuleContext is (listof Alternative), in the grammar's order.
(struct alternative (reader wrappers))
(define sd-kinds '(cardRule flagRule valueSetRule fixedValueRule containsRule onlyRule obeysRule
                   caretValueRule insertRule pathRule))
;; under : Symbol (listof Symbol) [(listof Symbol)] -> RuleContext   each kind wrapped by `outer`
;; (and, inside it, by `inner`)
(define (under outer kinds [inner '()])
  (for/list ([k (in-list kinds)]) (alternative (hash-ref rule-readers k) (cons outer inner))))
(define rule-set-context
  (append (under 'ruleSetRule sd-kinds '(sdRule))
          (under 'ruleSetRule '(addElementRule addCRElementRule concept codeCaretValueRule
                                codeInsertRule vsComponent mappingRule))))
(define rule-contexts
  (hasheq 'sdRule (under 'sdRule sd-kinds)
          'lrRule (append (under 'lrRule sd-kinds '(sdRule)) (under 'lrRule '(addElementRule addCRElementRule)))
          'instanceRule (under 'instanceRule '(fixedValueRule insertRule pathRule))
          'invariantRule (under 'invariantRule '(fixedValueRule insertRule pathRule))
          'vsRule (under 'vsRule '(vsComponent caretValueRule codeCaretValueRule insertRule codeInsertRule))
          'csRule (under 'csRule '(concept codeCaretValueRule codeInsertRule))
          'ruleSetRule rule-set-context
          'mappingEntityRule (under 'mappingEntityRule '(mappingRule insertRule pathRule))
          'none '()))
;; rule : (vectorof Token) Nat Nat RuleContext -> Reading   the rule from its STAR to before `end`:
;; the datum of the first alternative of the context that reads all its tokens, in its wrappers;
;; when none does, the farthest token one of them refused (the STAR itself in an entity that has
;; no rules)
(define (rule tokens star end context)
  (let loop ([alternatives context] [far star])
    (cond [(null? alternatives) far]
          [else
           (define r ((alternative-reader (car alternatives)) tokens star end))
           (if (pair? r)
               (foldr list r (alternative-wrappers (car alternatives)))
               (loop (cdr alternatives) (max far r)))])))

;; ---- the headers ----------------------------------------------------------------------------------
;; An EntitySpec is (entity-spec Symbol Symbol|#f (listof Symbol) (listof Symbol) Nat Symbol):
;; the rule's name, what wraps its metadata (sdMetadata …), the metadata keywords it allows under that
;; wrapper, those it allows bare (context, characteristics), how many metadata it needs at least, and
;; its rules' context.
(struct entity-spec (name wrap metadata bare min-metadata rules))
(define entity-specs
  (hasheq 'KW_PROFILE    (entity-spec 'profile 'sdMetadata '(KW_PARENT KW_ID KW_TITLE KW_DESCRIPTION) '() 1 'sdRule)
          'KW_EXTENSION  (entity-spec 'extension 'sdMetadata '(KW_PARENT KW_ID KW_TITLE KW_DESCRIPTION) '(KW_CONTEXT) 0 'sdRule)
          'KW_LOGICAL    (entity-spec 'logical 'sdMetadata '(KW_PARENT KW_ID KW_TITLE KW_DESCRIPTION) '(KW_CHARACTERISTICS) 0 'lrRule)
          'KW_RESOURCE   (entity-spec 'resource 'sdMetadata '(KW_PARENT KW_ID KW_TITLE KW_DESCRIPTION) '() 0 'lrRule)
          'KW_INSTANCE   (entity-spec 'instance 'instanceMetadata '(KW_INSTANCEOF KW_TITLE KW_DESCRIPTION KW_USAGE) '() 0 'instanceRule)
          'KW_INVARIANT  (entity-spec 'invariant 'invariantMetadata '(KW_DESCRIPTION KW_EXPRESSION KW_XPATH KW_SEVERITY) '() 0 'invariantRule)
          'KW_VALUESET   (entity-spec 'valueSet 'vsMetadata '(KW_ID KW_TITLE KW_DESCRIPTION) '() 0 'vsRule)
          'KW_CODESYSTEM (entity-spec 'codeSystem 'csMetadata '(KW_ID KW_TITLE KW_DESCRIPTION) '() 0 'csRule)
          'KW_MAPPING    (entity-spec 'mapping 'mappingMetadata '(KW_ID KW_SOURCE KW_TARGET KW_DESCRIPTION KW_TITLE) '() 0 'mappingEntityRule)))

;; metadata! : Cursor -> Datum   one metadata item, by its keyword:
;;   parent : KW_PARENT name      id : KW_ID name             title : KW_TITLE STRING
;;   description : KW_DESCRIPTION (STRING | MULTILINE_STRING)    expression : likewise
;;   xpath : KW_XPATH STRING      severity : KW_SEVERITY CODE  instanceOf : KW_INSTANCEOF name
;;   usage : KW_USAGE CODE        source : KW_SOURCE name     target : KW_TARGET (STRING | SEQUENCE)
;;   context : KW_CONTEXT contextItem* lastContextItem
;;   characteristics : KW_CHARACTERISTICS CODE_ITEM* LAST_CODE_ITEM
(define (metadata! c)
  (define kw (peek c))
  (next! c)
  (case kw
    [(KW_PARENT) (list 'parent (name! c))]
    [(KW_ID) (list 'id (name! c))]
    [(KW_TITLE) (list 'title (take! c '(STRING)))]
    [(KW_DESCRIPTION) (list 'description (take! c '(STRING MULTILINE_STRING)))]
    [(KW_EXPRESSION) (list 'expression (take! c (if (published-only?) '(STRING) '(STRING MULTILINE_STRING))))]
    [(KW_XPATH) (list 'xpath (take! c '(STRING)))]
    [(KW_SEVERITY) (list 'severity (take! c '(CODE)))]
    [(KW_INSTANCEOF) (list 'instanceOf (name! c))]
    [(KW_USAGE) (list 'usage (take! c '(CODE)))]
    [(KW_SOURCE) (list 'source (name! c))]
    [(KW_TARGET) (list 'target (take! c (if (published-only?) '(STRING) '(STRING SEQUENCE))))]
    [(KW_CONTEXT)
     (define items (many! c '(QUOTED_CONTEXT UNQUOTED_CONTEXT) (lambda (v) (list 'contextItem v))))
     (append (list 'context) items (list (list 'lastContextItem (take! c '(LAST_QUOTED_CONTEXT LAST_UNQUOTED_CONTEXT)))))]
    [else ; KW_CHARACTERISTICS
     (define items (many! c '(CODE_ITEM) values))
     (append (list 'characteristics) items (list (take! c '(LAST_CODE_ITEM))))]))

;; header : EntitySpec -> (Cursor -> Datum)   the entity's rule name, its name and its metadata
;; (the tokens after the entity's keyword up to its first rule, all of them):
;;   profile : KW_PROFILE name sdMetadata+ …      extension : KW_EXTENSION name (sdMetadata | context)* …
(define ((header spec) c)
  (define n (name! c))
  (define items
    (let loop ()
      (define kw (peek c))
      (cond [(memq kw (entity-spec-metadata spec)) (let ([m (metadata! c)]) (cons (list (entity-spec-wrap spec) m) (loop)))]
            [(memq kw (entity-spec-bare spec)) (let ([m (metadata! c)]) (cons m (loop)))]
            [else '()])))
  (when (< (length items) (entity-spec-min-metadata spec)) (refuse! c))
  (finish! c (list* (entity-spec-name spec) n items)))
;; alias-header : Cursor -> Datum   alias : KW_ALIAS name EQUAL (SEQUENCE | CODE)
(define (alias-header c)
  (define n (name! c))
  (take! c '(EQUAL))
  (finish! c (list 'alias n (take! c '(SEQUENCE CODE)))))
;; rule-set-header : Cursor -> Datum   ruleSet : KW_RULESET RULESET_REFERENCE ruleSetRule+
(define (rule-set-header c) (finish! c (list 'ruleSet (take! c '(RULESET_REFERENCE)))))

;; ---- the entity ---------------------------------------------------------------------------------
;; descend-entity : (listof Token) -> Datum | Refused
;;   entity : alias | profile | extension | invariant | instance | valueSet | codeSystem | ruleSet
;;            | mapping | logical | resource
;; The header is the tokens before the first STAR, each rule a STAR and the tokens up to the next.
(define (descend-entity tokens)
  (define toks (list->vector tokens))
  (define n (vector-length toks))
  (define stars (for/list ([t (in-vector toks)] [k (in-naturals)] #:when (eq? (token-struct-type t) 'STAR)) k))
  (define header-end (if (null? stars) n (car stars)))
  (define kw (and (> header-end 0) (token-struct-type (vector-ref toks 0))))
  ;; with : (Cursor -> Datum) Symbol Boolean -> Datum | Refused   the entity of this header and of
  ;; rules of this context (at least one when `rule-needed?`)
  (define (with header context rule-needed?)
    (define head (read-part toks 1 header-end header))
    (cond [(not (pair? head)) (refused head)]
          [(and rule-needed? (null? stars)) (refused n)]
          [else
           (let loop ([stars stars] [rules '()])
             (cond [(null? stars) (list 'entity (append head (reverse rules)))]
                   [else
                    (define r (rule toks (car stars) (if (null? (cdr stars)) n (cadr stars)) (hash-ref rule-contexts context)))
                    (if (pair? r) (loop (cdr stars) (cons r rules)) (refused r))]))]))
  (case kw
    [(KW_ALIAS) (with alias-header 'none #f)]
    [(KW_RULESET) (with rule-set-header 'ruleSetRule #t)]
    [else
     (define spec (and kw (hash-ref entity-specs kw #f)))
     (if spec
         (with (header spec) (entity-spec-rules spec) #f)
         (refused 0))]))   ; no entity begins with this token (a rule's STAR, when there is no header)

(module+ test
  (require rackunit (only-in "token.rkt" token-struct-skip?) (only-in "lexer.rkt" tokenize) (only-in "ast.rkt" code-tok))
  (define (code-tok* s) (code-tok s))
  ;; tokens : String -> (listof Token)   the text's tokens, spaces and comments left out
  (define (tokens s) (filter (lambda (t) (not (token-struct-skip? t))) (tokenize s)))
  (define (tree s) (descend-entity (tokens s)))
  (check-equal? (tree "Profile: P\nParent: Patient\nId: p\n* name 1..1 MS\n* gender from VS (required)")
                '(entity (profile (name "P") (sdMetadata (parent (name "Patient"))) (sdMetadata (id (name "p")))
                                  (sdRule (cardRule (path "name") "1..1" (flag "MS")))
                                  (sdRule (valueSetRule (path "gender") "from" (name "VS") (strength "(required)"))))))
  (check-equal? (tree "Alias: $a = http://x") '(entity (alias (name "$a") "http://x")))
  ;; the values the grammar reads two ways, as the earlier alternative
  (check-equal? (tree "Instance: i\nInstanceOf: P\n* a = true\n* b = 3 (exactly)\n* c = #x \"d\"\n* d = 1 'mg' : 2")
                `(entity (instance (name "i") (instanceMetadata (instanceOf (name "P")))
                                   (instanceRule (fixedValueRule (path "a") (value (bool "true"))))
                                   (instanceRule (fixedValueRule (path "b") (value 3) "(exactly)"))
                                   (instanceRule (fixedValueRule (path "c") (value (code ,(code-tok* "#x") "d"))))
                                   (instanceRule (fixedValueRule (path "d") (value (ratio (ratioPart (quantity 1 "mg")) (ratioPart 2))))))))
  (check-equal? (tree "CodeSystem: C\n* #a \"A\"\n* #a ^designation.value = \"x\"")
                `(entity (codeSystem (name "C") (csRule (concept ,(code-tok* "#a") "A"))
                                     (csRule (codeCaretValueRule ,(code-tok* "#a") (caretPath "^designation.value") (value "x"))))))
  ;; a rule two kinds read is the kind the grammar lists first …
  (check-equal? (tree "ValueSet: V\n* ^status = #draft\n* insert R\n* insert R(a)\n* include codes from system S")
                `(entity (valueSet (name "V")
                                   (vsRule (caretValueRule (caretPath "^status") (value (code ,(code-tok* "#draft")))))
                                   (vsRule (insertRule "R"))
                                   (vsRule (insertRule (paramRuleSetRef "R" (lastParameter "a)"))))
                                   (vsRule (vsComponent "include" (vsFilterComponent "codes" (vsComponentFrom "from" (vsFromSystem "system" (name "S")))))))))
  (check-equal? (tree "RuleSet: R\n* #a \"d\"\n* ^short = \"s\"\n* insert Q")
                `(entity (ruleSet "R" (ruleSetRule (concept ,(code-tok* "#a") "d"))
                                  (ruleSetRule (sdRule (caretValueRule (caretPath "^short") (value "s"))))
                                  (ruleSetRule (sdRule (insertRule "Q"))))))
  ;; … a RuleSet's insert of a parameterized RuleSet too, with a path or without
  (check-equal? (tree "RuleSet: R\n* insert Q(a, b)\n* x insert Q(a)\n* #c insert Q(a)")
                `(entity (ruleSet "R" (ruleSetRule (sdRule (insertRule (paramRuleSetRef "Q" (parameter "a,") (lastParameter " b)")))))
                                  (ruleSetRule (sdRule (insertRule (path "x") (paramRuleSetRef "Q" (lastParameter "a)")))))
                                  (ruleSetRule (codeInsertRule ,(code-tok* "#c") (paramRuleSetRef "Q" (lastParameter "a)")))))))
  ;; an added element with its short takes any type, a keyword too; without, no keyword (and with
  ;; FSH.g4 alone the short is needed, and a Target its quotes)
  (check-equal? (tree "Logical: L\n* a 0..1 N TU \"s\"\n* b 0..1 MS or TU \"s\" \"d\"\n* c 1..1 MS\n* d 0..1 MS string")
                '(entity (logical (name "L")
                                  (lrRule (addElementRule (path "a") "0..1" (flag "N") (targetType (name "TU")) "s"))
                                  (lrRule (addElementRule (path "b") "0..1" (targetType (name "MS")) (targetType (name "TU")) "s" "d"))
                                  (lrRule (sdRule (cardRule (path "c") "1..1" (flag "MS"))))
                                  (lrRule (addElementRule (path "d") "0..1" (flag "MS") (elementType "string"))))))
  (parameterize ([published-only? #t])
    (check-equal? (tree "Logical: L\n* d 0..1 MS string") (refused 7))
    (check-equal? (tree "Logical: L\n* d 0..1 contentReference #x") (refused 7))
    (check-equal? (tree "Mapping: M\nTarget: http://x") (refused 3)))
  ;; `obeys` as a path, `and system` as a name or as the system
  (check-equal? (tree "Profile: P\nParent: Q\n* obeys obeys a\n* obeys obeys\n* obeys a and b")
                '(entity (profile (name "P") (sdMetadata (parent (name "Q")))
                                  (sdRule (obeysRule (path "obeys") "obeys" (name "a")))
                                  (sdRule (obeysRule "obeys" (name "obeys")))
                                  (sdRule (obeysRule "obeys" (name "a") "and" (name "b"))))))
  (check-equal? (tree "ValueSet: V\n* codes from valueset A and system B\n* codes from valueset A and system")
                '(entity (valueSet (name "V")
                                   (vsRule (vsComponent (vsFilterComponent "codes" (vsComponentFrom "from" (vsFromValueset "valueset" (name "A")) "and" (vsFromSystem "system" (name "B"))))))
                                   (vsRule (vsComponent (vsFilterComponent "codes" (vsComponentFrom "from" (vsFromValueset "valueset" (name "A") "and" (name "system")))))))))
  ;; what is not FSH is refused at a token: the first that cannot stand where it does, the end of
  ;; the tokens when more is needed, the next rule's STAR when a rule ends where more is needed
  (for ([case (in-list '(("Profile: P" 2) ("Profile: P\n* x 1..1" 2) ("RuleSet: R" 2) ("x y" 0)
                         ("Profile: P\nParent: Patient\n* name ^short =" 8)
                         ("Profile: P\nParent: Patient\n* name ^short =\n* x 1..1" 8)
                         ("Profile: P\nParent: Patient\n* name ^short = = 3" 8)
                         ("Profile: P\nParent: Patient\n* name from" 7)        ; a name is needed
                         ("Profile: P\nParent: Patient\n* name from x y" 8)
                         ("Alias: A = B\n* x 1..1" 4) ("Alias: A = " 3)
                         ("Instance: i\n* a = 3 \"x\"" 6) ("Instance: i\n* a = 1 : 2 : 3" 8)
                         ("ValueSet: V\n* codes from valueset A and system B C" 10)
                         ("Profile: P\nParent: Q\n* obeys obeys and x y" 9)))])
    (check-equal? (tree (car case)) (refused (cadr case)) (car case))))
