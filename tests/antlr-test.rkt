#lang racket/base

;;; antlr-test.rkt — SUSHI's own grammar (parser/FSHLexer.g4 and parser/FSH.g4, as vendored: see
;;; parser/SOURCE.txt) given to ANTLR itself, and the tokenizer and the parser in use held to what
;;; ANTLR's generated lexer and parser say of the same texts.
;;;
;;; Run where the environment variable FSH_ANTLR names ANTLR 4's complete jar
;;; (antlr-4.13.2-complete.jar) and `java` and `javac` are on the PATH; otherwise it says so and
;;; checks nothing. The two grammar files are given to the tool as they are (FSH.g4's start rule
;;; `doc` ends in EOF: nothing is added). One thing is done to a text before either side sees it, as
;;; SUSHI's importer does it (FSHImporter.import): a text that does not end in a line break is given
;;; one.
;;;
;;; tests/antlr/Check.java only runs the generated lexer and parser and prints; the comparing is
;;; here (antlr-compare.rkt has the reading of both sides). Asked of every text of
;;; tests/grammar-corpus.rkt — the guides' files, SUSHI's importer texts, generated entities, each
;;; with one token changed, character soups — and of every short text: up to three of the
;;; characters the token rules tell apart, up to two after each beginning that changes the lexer's
;;; mode and after a rule's `*`, every pair of the words that begin tokens:
;;;   the tool reads the grammar with no error and no warning;
;;;   the tokens: ANTLR's lexer cuts the text where the tokenizer in use does, into the same kinds;
;;;   the verdict: ANTLR's parser reads a text exactly when the parser in use does;
;;;   the place: a text both refuse, they refuse at the same token;
;;;   the nesting: a text both read, the rules nest the same way, with the same tokens in each.
;;; Every difference is of a class this file names, with its count and why it is there
;;; (`lexer-classes`, `parser-classes`); a difference of no class fails the test.

(require rackunit racket/list racket/string racket/file racket/port racket/system racket/runtime-path racket/match
         (only-in fhir/diagnostic diagnostic-severity diagnostic->string)
         (only-in "../parser/parse.rkt" parse-fsh-doc/diagnostics)
         "grammar-corpus.rkt" "antlr-compare.rkt")

(define-runtime-path bridge "antlr/Check.java")
(define-runtime-path lexer-grammar "../parser/FSHLexer.g4")
(define-runtime-path parser-grammar "../parser/FSH.g4")

(define jar (getenv "FSH_ANTLR"))
(define java (find-executable-path "java"))
(define javac (find-executable-path "javac"))

;; run : path string … -> (values exit-code output)   a program run with no JVM chatter, its two
;; outputs as one text
(define (run program . args)
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port out]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "JAVA_TOOL_OPTIONS" "")
      (putenv "_JAVA_OPTIONS" "")
      (apply system*/exit-code program args)))
  (values code (string-join (filter (lambda (l) (not (regexp-match? #rx"^Picked up " l))) (string-split (get-output-string out) "\n")) "\n")))

;; ask : (listof String) -> (listof Asked)   ANTLR's lexer and parser over the texts
(define (ask texts)
  (define work (make-temporary-file "fsh-antlr-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (copy-file lexer-grammar (build-path work "FSHLexer.g4"))
     (copy-file parser-grammar (build-path work "FSH.g4"))
     (copy-file bridge (build-path work "Check.java"))
     ;; the texts in one file, a character no text holds between them
     (define separator (string (integer->char 1)))
     (for ([text (in-list texts)]) (when (regexp-match? separator text) (error 'ask "a text holds the separator")))
     (display-to-file (string-join texts separator) (build-path work "texts.txt"))
     (parameterize ([current-directory work])
       (define-values (tool-code tool-said) (run java "-jar" jar "-Werror" "FSHLexer.g4" "FSH.g4"))
       (check-equal? (list tool-code tool-said) (list 0 "") "ANTLR reads the grammar with no error and no warning")
       (define-values (javac-code javac-said)
         (apply run javac "-cp" jar "-d" "classes" (for/list ([f (in-list (directory-list work))] #:when (regexp-match? #rx"[.]java$" (path->string f))) (path->string f))))
       (check-equal? javac-code 0 javac-said)
       (define answers (build-path work "answers.txt"))
       (define code
         (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
           (putenv "JAVA_TOOL_OPTIONS" "")
           (putenv "_JAVA_OPTIONS" "")
           (with-output-to-file answers
             (lambda () (parameterize ([current-error-port (open-output-nowhere)])
                          (system*/exit-code java "-Xss512m" "-cp" (format "~a:classes" jar) "Check" "texts.txt"))))))
       (check-equal? code 0 "the bridge ran")
       (for/list ([line (in-list (file->lines answers))] #:when (regexp-match? #rx"^[0-9]+ " line))
         (read-asked line))))
   (lambda () (delete-directory/files work))))

;; ---- the classes of difference ------------------------------------------------------------------------
;; Where the tokenizer in use cuts a text otherwise than FSHLexer.g4. Each is on purpose: the text is
;; none FSHLexer.g4 makes a token of, it is taken as ONE token here, and fsh/lint then says what is
;; wrong with it where it is written (SUSHI's parser stops at it with "extraneous input").
;;   reference       `Reference(A | B)`, `Canonical()`: any text to the first `)` after the word is a
;;                   REFERENCE, CODEABLE_REFERENCE or CANONICAL (FSHLexer.g4: names joined by `or`);
;;   characteristic  after `Characteristics:` any word is an item (FSHLexer.g4: a CODE);
;;   quoted-code     `#" a"`, `#"a  b"`: any text to the closing quote is the code's (FSHLexer.g4's
;;                   CONCEPT_STRING: words with one white space between them).
;; lexer-class : Comparison -> Symbol | #f   the class of the first difference in the tokens; #f when
;; there is none; 'unnamed for a difference of no class (the test fails on one)
(define (lexer-class c)
  (define (wide-kind t)
    (case (car t)
      [(CODE_ITEM LAST_CODE_ITEM) 'characteristic]
      [(REFERENCE CODEABLE_REFERENCE CANONICAL) 'reference]
      [(CODE) 'quoted-code]
      [else #f]))
  (match (comparison-tokens c)
    ['same #f]
    ;; a token of a kind read wider here, where ANTLR's lexer has a shorter token, another, or none
    [(list 'differ (and mine (list kind start end)) theirs)
     (define class (wide-kind mine))
     (cond [(not class) 'unnamed]
           [(eq? class 'characteristic) class]
           ;; (as long, when nothing stands between the brackets: `Reference()` is a word to FSHLexer.g4)
           [(and (eq? class 'reference) theirs (eq? (car theirs) 'SEQUENCE) (= (cadr theirs) start) (<= (caddr theirs) end)) class]
           [(and (eq? class 'quoted-code) theirs (eq? (car theirs) 'CODE) (= (cadr theirs) start) (< (caddr theirs) end)
                 (regexp-match? #rx"#\"" (substring (comparison-text c) start end)))
            class]
           [else 'unnamed])]
    ;; the same tokens up to text ANTLR's lexer refuses and the tokenizer takes: as one of those kinds
    [(list 'differ-at mine (? number? theirs))
     #:when (or (not mine) (> mine theirs))
     (define token (for/first ([t (in-list (reading-tokens (comparison-ours c)))] #:when (= (cadr t) theirs)) t))
     (if (and token (eq? (wide-kind token) 'characteristic)) 'characteristic 'unnamed)]
    [_ 'unnamed]))

;; Where the parser in use reads a text FSH.g4 does not: three forms (parser/descent.rkt's
;; `published-only?`). The first two are reported by fsh/lint when the text is otherwise FSH:
;;   missing-short    an added element with no short (`* x 0..1 string`): FSH.g4 refuses the token
;;                    after the rule;
;;   unquoted-target  a Mapping's `Target:` as a bare word: FSH.g4 refuses the word.
;; The third is FSH as SUSHI v3.21.0 and later read it (their FSH.g4 takes it; the specification
;; posts v3.8.0's, which does not), and is no mistake:
;;   multiline-string a `"""` string as an Invariant's `Expression:` or a mapping rule's comment:
;;                    FSH.g4 refuses the string.
;; parser-class : Comparison -> Symbol | #f   the class of a text the parser in use reads otherwise
;; than with FSH.g4 alone, by where FSH.g4 refuses it ('unnamed: neither); #f when the two readings
;; are one
(define (parser-class c)
  (define strict (comparison-ours c))
  (define in-use (comparison-in-use c))
  (define tokens (reading-tokens strict))
  (define at (reading-refused-at strict))
  ;; the tokens before the one FSH.g4 refuses, the last first
  (define before (reverse (if (number? at) (takef tokens (lambda (t) (< (cadr t) at))) tokens)))
  (define refused (and (number? at) (findf (lambda (t) (= (cadr t) at)) tokens)))
  (cond [(and (equal? (place strict) (place in-use)) (equal? (reading-skeleton strict) (reading-skeleton in-use))) #f]
        [(and refused (eq? (car refused) 'SEQUENCE) (pair? before) (eq? (car (car before)) 'KW_TARGET)) 'unquoted-target]
        [(and refused (eq? (car refused) 'MULTILINE_STRING) (pair? before) (memq (car (car before)) '(KW_EXPRESSION STRING)))
         'multiline-string]
        ;; a rule ends there (at a `*`, an entity's keyword or the end), and it adds an element: after
        ;; its `*`, a path and a cardinality
        [(and (or (not refused) (memq (car refused) (cons 'STAR entity-keywords)))
              (let ([rule (reverse (takef before (lambda (t) (not (eq? (car t) 'STAR)))))])
                (and (>= (length rule) 2) (eq? (car (cadr rule)) 'CARD))))
         'missing-short]
        [else 'unnamed]))
(define entity-keywords
  '(KW_ALIAS KW_PROFILE KW_EXTENSION KW_INSTANCE KW_INVARIANT KW_VALUESET KW_CODESYSTEM KW_RULESET KW_MAPPING KW_LOGICAL KW_RESOURCE))

;; errors-of : String -> (listof String)   what a program is told of the text: its parse errors and
;; fsh/lint's
(define (errors-of text)
  (define-values (_ ds) (parse-fsh-doc/diagnostics text #:source "t.fsh"))
  (for/list ([d (in-list ds)] #:when (eq? (diagnostic-severity d) 'error)) (diagnostic->string d)))

;; ---- what was found -----------------------------------------------------------------------------------
(define outcomes '(read-alike read-otherwise refused-alike refused-elsewhere ours-alone-reads antlr-alone-reads))
(define (tally-of keys) (for/fold ([h (hash)]) ([k (in-list keys)]) (hash-update h k add1 0)))
;; report : (listof Group) (listof Comparison) -> void   a line to a group: its texts, those cut into
;; the same tokens, and how the parsers answered on those
(define (report groups comparisons)
  (printf "the tokenizer and the parser against ANTLR's, of SUSHI's own grammar\n")
  (for/fold ([cs comparisons]) ([g (in-list groups)])
    (define-values (mine rest) (split-at cs (length (cdr g))))
    (define same (filter (lambda (c) (eq? (comparison-tokens c) 'same)) mine))
    (printf "  ~a: ~a texts, the same tokens in ~a:" (car g) (length mine) (length same))
    (for ([o (in-list outcomes)])
      (define n (count (lambda (c) (eq? (comparison-outcome c) o)) same))
      (unless (zero? n) (printf " ~a ~a" o n)))
    (newline)
    rest)
  (void))
;; examples : (listof Comparison) Nat -> void   up to n of each kind of difference, in full (asked
;; for with FSH_ANTLR_EXAMPLES=n, narrowed by FSH_ANTLR_ONLY=<regexp over the kind>)
(define (examples comparisons n)
  (define shown (make-hash))
  (define (key-of c) (list (lexer-class c) (comparison-outcome c)))
  (for ([c (in-list comparisons)])
    (define key (key-of c))
    (unless (or (member key '((#f read-alike) (#f refused-alike))) (>= (hash-ref shown key 0) n)
                (and (getenv "FSH_ANTLR_ONLY") (not (regexp-match? (getenv "FSH_ANTLR_ONLY") (format "~s" key)))))
      (hash-update! shown key add1 0)
      (define mine (comparison-ours c))
      (define theirs (comparison-antlr c))
      (printf "~s\n  ~s\n  tokens ~s\n  ours: lex ~s refused ~s\n  antlr: lex ~s refused ~s\n"
              key (let ([t (comparison-text c)]) (if (> (string-length t) 400) (around t c) t)) (comparison-tokens c)
              (reading-lex-error mine) (reading-refused-at mine) (reading-lex-error theirs) (reading-refused-at theirs))
      (when (eq? (comparison-outcome c) 'read-otherwise)
        (printf "  ours:  ~s\n  antlr: ~s\n" (reading-skeleton mine) (reading-skeleton theirs)))))
  (for ([kv (in-list (sort (hash->list (tally-of (map key-of comparisons))) > #:key cdr))]) (printf "  ~a  ~s\n" (cdr kv) (car kv))))
;; around : String Comparison -> String   a long text near its first difference
(define (around t c)
  (define at (let* ([x (comparison-tokens c)] [tok (and (pair? x) (pair? (cdr x)) (or (cadr x) (caddr x)))])
               (cond [(pair? tok) (cadr tok)]
                     [(number? (reading-refused-at (comparison-antlr c))) (reading-refused-at (comparison-antlr c))]
                     [(number? (reading-refused-at (comparison-ours c))) (reading-refused-at (comparison-ours c))]
                     [else 0])))
  (format "…~a…" (substring t (max 0 (- at 150)) (min (string-length t) (+ at 150)))))

;; ---- the texts ----------------------------------------------------------------------------------
;; with-line-end : String -> String   as SUSHI's importer gives a text to its lexer
(define (with-line-end s) (if (regexp-match? #rx"\n$" s) s (string-append s "\n")))
;; the groups: (cons label texts), each text once in the whole corpus
(define (corpus)
  (define small (append (importer-texts) (block-texts) value-texts (generated-texts)))
  (define groups
    (append (guide-texts)
            (list (cons "SUSHI importer texts" (importer-texts))
                  (cons "guide.md and ig-guide.md" (block-texts))
                  (cons "values" value-texts)
                  (cons "generated" (generated-texts))
                  (cons "the forms read two ways" (append vs-caret-texts vs-insert-texts rs-caret-texts rs-insert-texts rs-param-insert-texts
                                                          rs-path-param-insert-texts rs-concept-texts rs-codes-texts together-texts
                                                          (map cadr two-way)))
                  (cons "`* obeys …`" obeys-texts)
                  (cons "`from valueset A …`" and-system-texts)
                  (cons "one token changed" (text-mutants small))
                  (cons "character soups" (character-soups 3000))
                  ;; every short text: of the characters the token rules tell apart, after each
                  ;; beginning that changes the lexer's mode or half reads a token, and of two words
                  (cons (format "every text of up to three of ~a characters" (length characters)) (all-strings characters 3))
                  (cons "every text of up to four of 12 characters" (all-strings '(" " "\n" "*" "/" "\"" "#" "(" ")" "\\" "a" "0" ":") 4))
                  (cons (format "up to two of ~a characters after each of ~a beginnings" (length fewer-characters) (length beginnings))
                        (for*/list ([b (in-list beginnings)] [s (in-list (cons "" (all-strings fewer-characters 2)))]) (string-append b s)))
                  (cons (format "up to two of ~a characters after the `*` of a rule" (length characters))
                        (for*/list ([b (in-list '("Profile: P\n* " "RuleSet: R\n* " "ValueSet: V\n* " "Instance: I\nInstanceOf: P\n* a = "))]
                                    [s (in-list (all-strings characters 2))])
                          (string-append b s)))
                  (cons (format "every pair of ~a words, joined and apart" (length sample-lexemes))
                        (for*/list ([a (in-list sample-lexemes)] [b (in-list sample-lexemes)] [sep (in-list '("" " "))]) (string-append a sep b))))))
  (define seen (make-hash))
  (for/list ([g (in-list groups)])
    (cons (car g) (for/list ([s (in-list (map with-line-end (cdr g)))] #:unless (hash-ref seen s #f)) (hash-set! seen s #t) s))))

(cond
  [(not (and jar (file-exists? jar) java javac))
   (printf "  ANTLR: not asked (set FSH_ANTLR to antlr-4.13.2-complete.jar, with java and javac on the PATH)\n")]
  [else
   (define groups (corpus))
   (define texts (append* (map cdr groups)))
   (define answers (ask texts))
   (test-case "ANTLR answered for every text"
     (check-equal? (length answers) (length texts)))
   (define comparisons (for/list ([text (in-list texts)] [a (in-list answers)]) (compare text a)))
   (report groups comparisons)
   (when (getenv "FSH_ANTLR_EXAMPLES") (examples comparisons (string->number (getenv "FSH_ANTLR_EXAMPLES"))))
   (define same (filter (lambda (c) (not (lexer-class c))) comparisons))
   (define (of-outcome o cs) (count (lambda (c) (eq? (comparison-outcome c) o)) cs))

   ;; 1. the tokens: the same, or of a named class
   (define lexer-classes (tally-of (filter values (map lexer-class comparisons))))
   (test-case "the tokens are FSHLexer.g4's, but for the three kinds read wider on purpose"
     (for ([c (in-list comparisons)] #:when (eq? (lexer-class c) 'unnamed))
       (check-equal? (comparison-tokens c) 'same (format "~s" (around (comparison-text c) c))))
     (check-equal? (hash-ref lexer-classes 'unnamed 0) 0))

   ;; 2. 3. 4. the same tokens: the same verdict, the same token refused, the same nesting
   (test-case "of the same tokens ANTLR's parser and the parser in use (FSH.g4 alone) read the same texts the same way and refuse the others at the same token"
     (for ([c (in-list same)] #:unless (memq (comparison-outcome c) '(read-alike refused-alike)))
       (check-equal? (list (place (comparison-ours c)) (reading-skeleton (comparison-ours c)))
                     (list (place (comparison-antlr c)) (reading-skeleton (comparison-antlr c)))
                     (format "~s" (around (comparison-text c) c))))
     (check-equal? (+ (of-outcome 'read-alike same) (of-outcome 'refused-alike same)) (length same)))

   ;; what the parser in use reads beyond FSH.g4: of a named class
   (define parser-classes (tally-of (filter values (map parser-class same))))
   (test-case "the parser in use reads three forms more than FSH.g4"
     (for ([c (in-list same)] #:when (eq? (parser-class c) 'unnamed))
       (check-equal? (place (comparison-in-use c)) (place (comparison-ours c)) (format "~s" (around (comparison-text c) c))))
     (check-equal? (hash-ref parser-classes 'unnamed 0) 0))

   ;; whatever the class: a text ANTLR refuses is reported to the program that gives it to this package
   (define refused (filter (lambda (c) (place (comparison-antlr c))) comparisons))
   (define silent (filter (lambda (c) (and (not (eq? (parser-class c) 'multiline-string)) (null? (errors-of (comparison-text c))))) refused))
   (test-case "no text ANTLR's lexer or parser refuses is taken here without an error, but SUSHI v3.21's multi-line strings"
     (for ([c (in-list silent)])
       (check-true #f (format "refused by ANTLR at ~s, no error here: ~s" (place (comparison-antlr c)) (around (comparison-text c) c)))))

   (define wide (filter lexer-class comparisons))
   (printf "  ~a texts. The same tokens on ~a: both read ~a (the rules nest the same way in ~a), both refuse ~a (at the same token in ~a).\n"
           (length comparisons) (length same)
           (+ (of-outcome 'read-alike same) (of-outcome 'read-otherwise same)) (of-outcome 'read-alike same)
           (+ (of-outcome 'refused-alike same) (of-outcome 'refused-elsewhere same)) (of-outcome 'refused-alike same))
   (printf "  Tokens cut wider here on purpose, for fsh/lint to say the mistake: ~a texts (~a); ANTLR refuses ~a of them, and each of those is an error here.\n"
           (length wide)
           (string-join (for/list ([k (in-list '(reference characteristic quoted-code))]) (format "~a ~a" k (hash-ref lexer-classes k 0))) ", ")
           (count (lambda (c) (place (comparison-antlr c))) wide))
   (printf "  Read otherwise by the parser in use than by FSH.g4 alone: ~a texts (~a).\n"
           (apply + (hash-values parser-classes))
           (string-join (for/list ([k (in-list '(missing-short unquoted-target multiline-string))]) (format "~a ~a" k (hash-ref parser-classes k 0))) ", "))
   (printf "  ANTLR refuses ~a texts; ~a of them pass here without an error.\n" (length refused) (length silent))
   ;; TESTING.md says these numbers
   (check-equal? (list (length comparisons) (length same) (of-outcome 'read-alike same) (of-outcome 'refused-alike same))
                 '(109713 108890 8110 100780))])
