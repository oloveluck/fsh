#lang racket/base

;;; lexer-test.rkt — the tokenizer that runs is held to the published token rules.
;;;
;;; parser/lexer.rkt tokenizes FSH: written by hand, it scans the text directly. parser/lexer-rules.rkt
;;; is FSHLexer.g4 as the rules of a generated lexer (a regular expression to a kind of token, a lexer
;;; to a mode); nothing a program runs loads it. This test holds the two to ONE answer for a text:
;;;
;;;   the same tokens — kind, value, offset, line, column, span, and the spaces and comments among
;;;   them (the tokens marked `skip?`) — up to the first text that is no token, and the same
;;;   diagnostic for that text (its words and its place), or none.
;;;
;;; Over: every text of the grammar tests' corpus (tests/grammar-corpus.rkt: the guides' files, SUSHI's
;;; importer texts, the guides' blocks, values in place, generated entities, the forms that take more
;;; than a token, each with one token changed, character soups), each also with Windows line ends;
;;; EVERY text of up to four characters over an alphabet of each kind of character the rules tell
;;; apart (and of up to five over twelve of them), and every one of up to three after each beginning that changes the lexer's mode; and every
;;; pair of the words that begin tokens, joined and with a space between.
;;;
;;; And: a program that parses FSH, right and wrong, has declared neither the published rules nor the
;;; lexer generator.

(require rackunit racket/list racket/string racket/runtime-path
         "grammar-corpus.rkt"
         "../parser/token.rkt"
         (only-in "../parser/lexer.rkt" tokenize/partial)
         (only-in "../parser/lexer-rules.rkt" rules-tokens/partial))

(define-runtime-path parse-module "../parser/parse.rkt")
(define-runtime-path rules-module "../parser/lexer-rules.rkt")

;; An Answer is (cons (listof Token) Diagnostic|#f): a text's tokens and what it was refused for.
;; answer : (String -> (values tokens diagnostic)) String -> Answer
(define (answer tokens/partial s)
  (define-values (toks problem) (tokens/partial s))
  (cons toks problem))

;; differing : (listof String) -> (listof String)   the texts the two tokenizers answer differently
(define (differing texts)
  (for/list ([s (in-list texts)]
             #:unless (equal? (answer tokenize/partial s) (answer rules-tokens/partial s)))
    s))

;; counts : (listof String) -> (values Nat Nat)   how many texts are tokens throughout, how many refused
(define (counts texts)
  (for/fold ([whole 0] [refused 0]) ([s (in-list texts)])
    (define-values (_ problem) (tokenize/partial s))
    (if problem (values whole (add1 refused)) (values (add1 whole) refused))))

;; first-difference : String -> String   where two answers part, for the failure's message
(define (first-difference s)
  (define a (answer tokenize/partial s))
  (define b (answer rules-tokens/partial s))
  (define (show t) (list (token-struct-type t) (token-struct-val t) (token-struct-offset t) (token-struct-line t)
                         (token-struct-column t) (token-struct-span t) (token-struct-skip? t)))
  (let loop ([x (car a)] [y (car b)])
    (cond [(and (null? x) (null? y)) (format "~s\n  by hand: ~s\n  by rule: ~s" s (cdr a) (cdr b))]
          [(or (null? x) (null? y) (not (equal? (car x) (car y))))
           (format "~s\n  by hand: ~s\n  by rule: ~s" s (and (pair? x) (show (car x))) (and (pair? y) (show (car y))))]
          [else (loop (cdr x) (cdr y))])))

(define total 0)
;; held : String (listof String) -> Void   the group's texts answered the same; says the group's size
(define (held label texts)
  (define ds (differing texts))
  (define-values (whole refused) (counts texts))
  (set! total (+ total (length texts)))
  (printf "  ~a: ~a texts (~a tokens throughout, ~a refused), ~a differ\n" label (length texts) whole refused (length ds))
  (check-equal? (length ds) 0
                (string-join (cons (format "~a: the tokenizer and the rules differ on" label) (map first-difference (take ds (min 5 (length ds)))))
                             "\n")))

;; with-crlf : String -> String   the text with Windows line ends
(define (with-crlf s) (string-replace (string-replace s "\r\n" "\n") "\n" "\r\n"))

(test-case "the corpus: the tokenizer and the published rules give the same tokens, or refuse the same text"
  (for ([g (in-list (guide-texts))]) (held (car g) (cdr g)))
  (held "the guides' files with Windows line ends" (map with-crlf (append* (map cdr (guide-texts)))))
  (define small
    (append (importer-texts) (block-texts) value-texts (generated-texts)
            vs-caret-texts vs-insert-texts rs-caret-texts rs-insert-texts rs-param-insert-texts rs-path-param-insert-texts
            rs-concept-texts rs-codes-texts together-texts obeys-texts and-system-texts (map cadr two-way)))
  (held "importer texts, blocks, values, generated entities, the forms of more than a token" small)
  (held "the same with Windows line ends" (map with-crlf small))
  (held "each with one token removed, doubled, swapped or replaced" (text-mutants small))
  (held "character soups" (character-soups 20000)))

(test-case "every short text: up to four characters of each kind, up to three after each beginning, every pair of words"
  (held (format "every text of up to four of ~a characters" (length characters)) (all-strings characters 4))
  (held "every text of up to five of 12 characters" (all-strings '(" " "\n" "*" "/" "\"" "#" "(" ")" "\\" "a" "0" ":") 5))
  (held (format "every text of up to three of ~a characters after each of ~a beginnings" (length fewer-characters) (length beginnings))
        (for*/list ([b (in-list beginnings)] [s (in-list (cons "" (all-strings fewer-characters 3)))]) (string-append b s)))
  (held (format "every pair of ~a words, joined and apart" (length sample-lexemes))
        (for*/list ([a (in-list sample-lexemes)] [b (in-list sample-lexemes)] [sep (in-list '("" " "))]) (string-append a sep b)))
  (printf "  in all: ~a texts\n" total))

(test-case "a program that parses FSH declares neither the published token rules nor the lexer generator"
  (define ns (make-base-namespace))
  (parameterize ([current-namespace ns])
    (define parse (dynamic-require parse-module 'parse-fsh-doc/diagnostics))
    (define-values (entities problems) (parse "Profile: P\nParent: Patient\n* name 1..1 MS\n* gender = #female\n"))
    (check-equal? (length entities) 1)
    (check-equal? problems '())
    ;; a text the parser refuses, and one the tokenizer refuses
    (define-values (_e parse-problems) (parse "Profile: P\nParent: Patient\n* name 1..1 MS from\n"))
    (check-true (pair? parse-problems))
    (define-values (_f lex-problems) (parse "RuleSet: R(a\n* x 1..1\n"))
    (check-true (pair? lex-problems))
    (define (declared? m) (module-declared? m #f))
    (check-false (declared? (path->complete-path rules-module)) "parser/lexer-rules.rkt")
    (check-false (declared? 'br-parser-tools/lex) "br-parser-tools/lex")
    (check-false (declared? 'brag/support) "brag/support")
    (check-false (declared? 'br-parser-tools/cfg-parser) "br-parser-tools/cfg-parser")
    ;; the question is a real one: the tokenizer itself is declared
    (check-true (declared? `(lib "fsh/parser/lexer.rkt")))))
