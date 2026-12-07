#lang racket/base

;;; antlr-compare.rkt — one text as the tokenizer and the parser in use read it and as ANTLR's
;;; generated lexer and parser read it (tests/antlr/Check.java's line), in one form, compared.
;;; Everything that decides is here; tests/antlr-test.rkt asks ANTLR and states what must hold.
;;;
;;; A Tok is (list Symbol Nat Nat): a token's kind and where its text starts and ends (offsets in
;;; characters from 0, the end exclusive). Spaces and comments are no tokens. A `*` that begins a
;;; rule is cut by the tokenizer in use with the blank space that ends the line before it, by
;;; ANTLR's without (that space is hidden there): a STAR's start is the first character that is
;;; not such space, on both sides.
;;; A Skeleton is how the rules nest: (rule-name Skeleton …) with a `|.|` for each token the
;;; published grammar keeps in the tree (grammar.rkt cuts the keywords that begin an entity or a
;;; metadata line, `*`, `=`, `->`, `:` and `insert`).
;;; A Reading is (reading lex-error tokens refused-at skeleton): the offset of the first text no
;;; token rule takes (#f: none); the tokens (the tokenizer in use stops at such text, ANTLR's lexer
;;; skips a character and goes on); the offset of the token the parser refuses, 'end at the end of
;;; the tokens, #f when it reads them; the skeleton when the text is read.

(require racket/list racket/string racket/match racket/port
         (only-in "../parser/token.rkt" token-struct-type token-struct-val token-struct-offset token-struct-span)
         (only-in "../parser/descent.rkt" refused? refused-at)
         (submod "../parser/parse.rkt" syntax))

(provide (struct-out reading) (struct-out comparison)
         read-asked ours compare outcome place)

(struct reading (lex-error tokens refused-at skeleton) #:transparent)

;; ---- the two sides in one form ----------------------------------------------------------------------
(define horizontal '(#\space #\tab #\page #\u00A0))
(define cut-kinds
  '(KW_ALIAS KW_PROFILE KW_EXTENSION KW_LOGICAL KW_RESOURCE KW_INSTANCE KW_INVARIANT KW_VALUESET KW_CODESYSTEM KW_RULESET
    KW_MAPPING KW_PARENT KW_ID KW_TITLE KW_DESCRIPTION KW_EXPRESSION KW_XPATH KW_SEVERITY KW_INSTANCEOF KW_USAGE KW_SOURCE
    KW_TARGET KW_CONTEXT KW_CHARACTERISTICS STAR ARROW COLON KW_INSERT EOF))
;; kept? : Symbol Symbol -> Boolean   does the published grammar keep a token of this kind, under
;; this rule, in the tree? (`=` is kept as a filter's operator, `or` cut between an added element's
;; types)
(define (kept? kind rule)
  (cond [(memq kind cut-kinds) #f]
        [(eq? kind 'EQUAL) (eq? rule 'vsFilterOperator)]
        [(eq? kind 'KW_OR) (not (eq? rule 'addElementRule))]
        [else #t]))

;; read-asked : String -> Reading   one line of the bridge's
(define (read-asked line)
  (match-define (list _ lex errors refused tree tokens) (regexp-match #px"^\\d+ (\\S+) (\\d+) (\\S+) (.*) \\|(.*)$" line))
  (reading (and (not (equal? lex "-")) (string->number lex))
           (for/list ([t (in-list (string-split tokens))])
             (match-define (list _ kind start stop) (regexp-match #px"^(.*):(\\d+):(\\d+)$" t))
             (list (string->symbol kind) (string->number start) (add1 (string->number stop))))
           (cond [(equal? refused "-") #f] [(equal? refused "end") 'end] [else (string->number refused)])
           (and (equal? errors "0") (equal? lex "-")
                (antlr-skeleton (read (open-input-string tree))))))
;; antlr-skeleton : S-expression -> Skeleton   ANTLR's tree (rule names, tokens by their kind) with
;; the cut tokens left out, the kept ones as `.`, and `mostAlphaKeywords` — a rule the published
;; grammar splices into the name or path it stands for — taken out
(define (antlr-skeleton tree)
  (let walk ([t tree])
    (cons (car t)
          (append* (for/list ([child (in-list (cdr t))])
                     (cond [(and (pair? child) (eq? (car child) 'mostAlphaKeywords)) (cdr (walk child))]
                           [(pair? child) (list (walk child))]
                           [(kept? child (car t)) (list '|.|)]
                           [else '()]))))))

;; ours : String [#:published-only? Boolean] -> Reading   the tokenizer's and the parser's reading
;; of the text; with `published-only?`, the parser's without the two forms it reads beyond FSH.g4
;; (an added element with no short, an unquoted Target: parser/descent.rkt)
(define (ours text #:published-only? [published-only? #f])
  (define syntax (document-syntax text #:published-only? published-only?))
  ;; a token's place is a position as Racket's ports count: a line break written \r\n is one
  (define index (position-index text))
  (define (tok t)
    (define start (index (sub1 (token-struct-offset t))))
    (define end (index (+ (sub1 (token-struct-offset t)) (token-struct-span t))))
    (list (token-struct-type t)
          (if (eq? (token-struct-type t) 'STAR)
              (let loop ([k start]) (if (memv (string-ref text k) horizontal) (loop (add1 k)) k))
              start)
          end))
  (define chunks (for/list ([e (in-list (syntax-entities syntax))]) (cons (map tok (car e)) (cdr e))))
  ;; the first entity the parser refuses: the token it refuses, or the one after the entity's last
  (define refused-at*
    (let loop ([chunks chunks])
      (cond [(null? chunks) #f]
            [else
             (define toks (car (car chunks)))
             (define at (entity-refused-at (car chunks)))
             (cond [(not at) (loop (cdr chunks))]
                   [(< at (length toks)) (cadr (list-ref toks at))]
                   [(null? (cdr chunks)) 'end]
                   [else (cadr (car (car (cadr chunks))))])])))
  (define lex (and (syntax-lex-error syntax) (index (syntax-lex-error syntax))))
  (reading lex (append* (map car chunks)) refused-at*
           (and (not refused-at*) (not lex)
                (cons 'doc (for/list ([ch (in-list chunks)] [e (in-list (syntax-entities syntax))])
                             (if (eq? (cdr ch) 'param-ruleset) (param-ruleset-skeleton (car e)) (skeleton (cdr ch))))))))
;; position-index : String -> (Nat -> Nat)   the character index of a position (both from 0): the
;; same number, but in a text with \r\n line breaks, each of which is one position and two characters
(define (position-index text)
  (cond
    [(not (regexp-match? #rx"\r\n" text)) values]
    [else
     (define table (make-vector (add1 (string-length text)) 0))
     (let loop ([k 0] [p 0])
       (vector-set! table p k)
       (when (< k (string-length text))
         (loop (if (and (char=? (string-ref text k) #\return) (< (add1 k) (string-length text)) (char=? (string-ref text (add1 k)) #\newline))
                   (+ k 2)
                   (add1 k))
               (add1 p))))
     (lambda (p) (vector-ref table p))]))
;; entity-refused-at : (cons (listof Tok) Datum|Refused|'param-ruleset) -> Nat | #f   the index of
;; the token of the entity the parser refuses
(define (entity-refused-at ch)
  (and (refused? (cdr ch)) (refused-at (cdr ch))))
;; skeleton : Datum -> Skeleton   the parser's tree, as ANTLR's skeleton names things: the published
;; grammar's `elementType` (an added element's type: SEQUENCE | NUMBER | a reference, a canonical)
;; is FSH.g4's `targetType` with the name a `name`; its `bool` under a filter's value is the token
(define (skeleton d)
  (match d
    [(list 'elementType (? pair? x)) (list 'targetType (skeleton x))]
    [(list 'elementType _) '(targetType (name |.|))]
    [(list 'vsFilterValue (list 'bool _)) '(vsFilterValue |.|)]
    [(cons (? symbol? head) parts) (cons head (for/list ([p (in-list parts)]) (if (and (pair? p) (symbol? (car p))) (skeleton p) '|.|)))]))
;; param-ruleset-skeleton : (listof Token) -> Skeleton   paramRuleSet : KW_RULESET paramRuleSetRef
;; paramRuleSetContent, of a definition's tokens
(define (param-ruleset-skeleton toks)
  (define kinds (map token-struct-type toks))
  (define-values (parameters content)
    (splitf-at (cddr kinds) (lambda (k) (memq k '(BRACKETED_PARAM PLAIN_PARAM)))))
  `(entity (paramRuleSet (paramRuleSetRef |.| ,@(map (lambda (_) '(parameter |.|)) parameters) (lastParameter |.|))
                         (paramRuleSetContent ,@(for/list ([k (in-list (cdr content))] #:when (kept? k 'paramRuleSetContent)) '|.|)))))

;; ---- the comparison -----------------------------------------------------------------------------------
;; A Comparison is (comparison text ours antlr tokens outcome in-use): the text; the Reading of the
;; tokenizer and the parser in use with FSH.g4 alone (`published-only?`); ANTLR's; and
;;   tokens  — 'same, or (list 'differ Tok|#f Tok|#f): the first token one side has and the other
;;             does not (the tokenizer in use's, ANTLR's), or (list 'differ-at Nat|#f Nat|#f): the
;;             same tokens, but the first text no rule takes is elsewhere (or on one side only).
;;             The tokenizer in use stops at such text and ANTLR's lexer goes on: the tokens are those
;;             before the first such text of either;
;;   outcome — 'read-alike | 'read-otherwise (both read, the skeletons differ) | 'refused-alike |
;;             'refused-elsewhere (both refuse, at different places) | 'ours-alone-reads |
;;             'antlr-alone-reads; text no token rule takes is a refusal, at that text;
;;   in-use  — the Reading of the parser as programs run it (it reads two forms more).
(struct comparison (text ours antlr tokens outcome in-use) #:transparent)

;; compare : String Reading -> Comparison
(define (compare text antlr)
  (define mine (ours text #:published-only? #t))
  (define stop (let ([a (reading-lex-error mine)] [b (reading-lex-error antlr)]) (cond [(and a b) (min a b)] [else (or a b)])))
  (define (before toks) (if stop (filter (lambda (t) (< (cadr t) stop)) toks) toks))
  (define tokens
    (let loop ([a (before (reading-tokens mine))] [b (before (reading-tokens antlr))])
      (cond [(and (null? a) (null? b))
             (if (equal? (reading-lex-error mine) (reading-lex-error antlr))
                 'same
                 (list 'differ-at (reading-lex-error mine) (reading-lex-error antlr)))]
            [(or (null? a) (null? b)) (list 'differ (and (pair? a) (car a)) (and (pair? b) (car b)))]
            [(equal? (car a) (car b)) (loop (cdr a) (cdr b))]
            [else (list 'differ (car a) (car b))])))
  (comparison text mine antlr tokens (outcome mine antlr) (ours text)))

;; place : Reading -> Nat | 'end | (list 'lex Nat) | #f   where a reading refuses the text: at the
;; token its parser refuses, or at the first text no token rule takes when that comes first
(define (place r)
  (define lex (reading-lex-error r))
  (define at (reading-refused-at r))
  (cond [(and lex (or (not at) (eq? at 'end) (<= lex at))) (list 'lex lex)]
        [else at]))
;; outcome : Reading Reading -> Symbol   the first reading's against ANTLR's
(define (outcome mine antlr)
  (cond [(and (not (place mine)) (not (place antlr)))
         (if (equal? (reading-skeleton mine) (reading-skeleton antlr)) 'read-alike 'read-otherwise)]
        [(not (place mine)) 'ours-alone-reads]
        [(not (place antlr)) 'antlr-alone-reads]
        [(equal? (place mine) (place antlr)) 'refused-alike]
        [else 'refused-elsewhere]))
