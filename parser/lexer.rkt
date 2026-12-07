#lang racket/base

;;; lexer.rkt — THE TOKENIZER of FSH: a text's tokens, written by hand.
;;;
;;; The token rules it follows are published twice: as SUSHI publishes them (FSHLexer.g4, vendored
;;; beside this file) and as rules for a generated lexer (lexer-rules.rkt). Neither is what runs:
;;; this module is. It scans the string itself, a character at a time, and makes each token with one
;;; `substring`; the generated lexer walks a table for every character and makes a token three times
;;; over. The rules are held to this tokenizer by test (tests/lexer-test.rkt): the same tokens, at
;;; the same places, or the same refusal, over every text of the corpus and every short string of
;;; the characters the rules tell apart; and to the lexer ANTLR generates from FSHLexer.g4
;;; (tests/antlr-test.rkt).
;;;
;;; How FSHLexer.g4 reads a text, and so this:
;;;   - at each place, the rule that matches the LONGEST text makes the token; of rules that match
;;;     the same text, the one written first. So `Profile:x` is one word (a SEQUENCE: longer than the
;;;     keyword), `"a"b` a word and no string, `40` a NUMBER and no TIME;
;;;   - the rules are in MODES. After `RuleSet:` and `insert` comes a RuleSet's name (anything up to
;;;     white space or a `(`); after a name's `(`, parameters up to the `)`; after `Context:` and
;;;     `Characteristics:`, a list of items up to the first with no comma after it. A mode is left
;;;     when its last token is read.
;;; A rule here is a function from a place in the text to where its match ends (#f: no match). Most
;;; are decided going forward once; three kinds of text need more — a regular expression, a plain
;;; parameter and a list of references can each end at more than one place, and the last is theirs —
;;; and a bracketed parameter (`[[ … ]]`, rare) is asked of a regular expression.
;;;
;;; Three things are read WIDER than FSHLexer.g4, on purpose, so that fsh/lint can say the mistake
;;; where it is written (SUSHI's parser stops at the text with "extraneous input"):
;;;   `Reference(…)`, `CodeableReference(…)`, `Canonical(…)`   any text to the first `)` when the
;;;       inside is no list of names joined by `or` (`Reference(A | B)`);
;;;   a word after `Characteristics:`                           any word, not only a code;
;;;   `#"…"`                                                    any text to the closing quote, not
;;;       only words with one white space between them (`#" a"`).
;;;
;;; What no rule takes (in a mode that expects a RuleSet's name or a parameter, and finds neither)
;;; is refused: a diagnostic at that place.
;;;
;;; A Token is a token-struct (token.rkt). A Mode is one of 'default | 'ruleset | 'param | 'contexts
;;; | 'codes; the modes entered and not yet left are a list, the current one first.

(require racket/contract racket/string racket/match
         (only-in racket/list last)
         "token.rkt"
         (only-in "ast.rkt" code-tok)
         (only-in fhir/diagnostic diagnostic loc raise-diagnostic))

(provide
 (contract-out
  ;; a text's tokens, white space and comments among them (marked `skip?`); text no rule takes
  ;; raises exn:fail:diagnostic
  [tokenize (-> string? list?)]
  ;; the tokens before the first text no rule takes, and the diagnostic of that text (#f: none)
  [tokenize/partial (-> string? (values list? any/c))]
  ;; a token's value of its text (the published rules make their tokens' values with the same)
  [trim-quotes (-> string? string?)]
  [trim-multiline (-> string? string?)]
  [unescape (-> string? string?)]
  [clean-ref (-> string? string?)]))

;; ---- characters -----------------------------------------------------------------------------------
(define nbsp (integer->char #xA0))
;; ws? : Char -> Boolean   FSHLexer.g4's WS: space, tab, return, line feed, form feed, no-break space
(define-syntax-rule (ws? c)
  (let ([ch c])
    (or (char=? ch #\space) (char=? ch #\newline) (char=? ch #\return) (char=? ch #\tab) (char=? ch #\page) (char=? ch nbsp))))
;; hs? : Char -> Boolean   white space that ends no line
(define-syntax-rule (hs? c)
  (let ([ch c]) (or (char=? ch #\space) (char=? ch #\tab) (char=? ch #\page) (char=? ch nbsp))))
(define-syntax-rule (digit? c) (let ([ch c]) (and (char>=? ch #\0) (char<=? ch #\9))))

;; skip-ws, skip-hs : String Nat Nat -> Nat   the index of the first character from i that is not
;; white space (not white space within a line)
(define (skip-ws s n i) (let loop ([k i]) (if (and (< k n) (ws? (string-ref s k))) (loop (add1 k)) k)))
(define (skip-hs s n i) (let loop ([k i]) (if (and (< k n) (hs? (string-ref s k))) (loop (add1 k)) k)))
;; at? : String Nat Nat String -> Boolean   does the text hold this word at i?
(define (at? s n i word)
  (define m (string-length word))
  (and (<= (+ i m) n)
       (let loop ([k 0]) (or (= k m) (and (char=? (string-ref s (+ i k)) (string-ref word k)) (loop (add1 k)))))))

;; ---- a token's value ------------------------------------------------------------------------------
(define (trim-quotes s) (substring s 1 (sub1 (string-length s))))
;; a triple-quoted string: the body without the delimiters, a whitespace-only first and last line
;; dropped, and the common indentation of the remaining lines removed (SUSHI's semantics)
(define (trim-multiline s)
  (define body (substring s 3 (- (string-length s) 3)))
  (define lines (map multiline-unescape (regexp-split #rx"\r?\n" body)))
  (define (blank? l) (regexp-match? #px"^[ \t]*$" l))
  (define trimmed
    (let* ([ls (if (and (pair? lines) (pair? (cdr lines)) (blank? (car lines))) (cdr lines) lines)]
           [ls (if (and (pair? ls) (pair? (cdr ls)) (blank? (last ls))) (reverse (cdr (reverse ls))) ls)])
      ls))
  (define indent
    (for/fold ([m #f]) ([l (in-list trimmed)] #:unless (blank? l))
      (define n (string-length (car (regexp-match #px"^[ \t]*" l))))
      (if m (min m n) n)))
  (string-join (for/list ([l (in-list trimmed)])
                 (cond [(blank? l) ""]
                       [(and indent (>= (string-length l) indent)) (substring l indent)]
                       [else l]))
               "\n"))
;; unescape : String -> String   a string's inside as its value (a string with no backslash is its own)
(define (unescape s)
  (if (for/or ([c (in-string s)]) (char=? c #\\))
      (regexp-replace* unescape-rx s
        ;; only the escapes FSH defines; any other `\x` is kept verbatim
        (lambda (all c) (case c [("n") "\n"] [("t") "\t"] [("r") "\r"]
                              [("\"") "\""] [("\\") "\\"] [else (or (unicode-escape c) all)])))
      s))
;; a `\uXXXX` escape, or two that are a surrogate pair (`🀱`), as SUSHI reads them
(define unescape-rx
  #px"\\\\(u(?:[dD][89abAB][0-9A-Fa-f]{2}\\\\u[dD][c-fC-F][0-9A-Fa-f]{2}|[0-9A-Fa-f]{4})|.)")
;; unicode-escape : string -> string | #f   "uXXXX" or "uHHHH\\uLLLL" as its character; a lone
;; surrogate (no character) as #f, kept as written
(define (unicode-escape c)
  (define codes (map (lambda (h) (string->number h 16)) (regexp-match* #px"[0-9A-Fa-f]{4}" c)))
  (match codes
    [(list hi lo) (string (integer->char (+ #x10000 (* (- hi #xD800) #x400) (- lo #xDC00))))]
    [(list n) #:when (not (<= #xD800 n #xDFFF)) (string (integer->char n))]
    [_ #f]))
;; multiline-unescape : string -> string   what SUSHI replaces in a triple-quoted string, line by
;; line: `\uXXXX`, `\n`, `\r`, `\t` (not `\"` or `\\`)
(define (multiline-unescape l)
  (regexp-replace* #px"\\\\(u(?:[dD][89abAB][0-9A-Fa-f]{2}\\\\u[dD][c-fC-F][0-9A-Fa-f]{2}|[0-9A-Fa-f]{4})|n|r|t)" l
    (lambda (all c) (case c [("n") "\n"] [("t") "\t"] [("r") "\r"] [else (or (unicode-escape c) all)]))))
;; trim surrounding whitespace and a trailing "(" (for RuleSet/insert references)
(define (clean-ref s)
  (string-trim (regexp-replace #px"\\(\\s*$" (string-trim s) "")))

;; ---- the rules of the default mode ------------------------------------------------------------------
;; Each answers where its match at i ends, #f when it does not match there.

;; STAR : ([\r\n] | LINE_COMMENT) WS* '*' [ NBSP]   — with the blank space that ends the line before
;; it (hidden in FSHLexer.g4): a rule's `*` and the line break, or the comment line, before it
(define (star-end s n i)
  (define j (skip-hs s n i))
  (define after-break
    (and (< j n)
         (let ([c (string-ref s j)])
           (cond [(or (char=? c #\newline) (char=? c #\return)) (add1 j)]
                 [(and (char=? c #\/) (< (add1 j) n) (char=? (string-ref s (add1 j)) #\/)) (line-comment-end s n j)]
                 [else #f]))))
  (define (star-at? m)
    (and (< (add1 m) n)
         (char=? (string-ref s m) #\*)
         (let ([d (string-ref s (add1 m))]) (or (char=? d #\space) (char=? d nbsp)))))
  (and after-break
       (let ([m (skip-ws s n after-break)])
         (and (star-at? m) (+ m 2)))))
;; LINE_COMMENT : '//' ~[\r\n]* [\r\n]   (the line break one of \r\n, \n, \r; none at the text's end)
(define (line-comment-end s n i)
  (let loop ([k (+ i 2)])
    (cond [(= k n) k]
          [(char=? (string-ref s k) #\newline) (add1 k)]
          [(char=? (string-ref s k) #\return)
           (if (and (< (add1 k) n) (char=? (string-ref s (add1 k)) #\newline)) (+ k 2) (add1 k))]
          [else (loop (add1 k))])))
;; BLOCK_COMMENT : '/*' .*? '*/'   to the first `*/`
(define (block-comment-end s n i)
  (let loop ([k (+ i 2)])
    (cond [(>= (add1 k) n) #f]
          [(and (char=? (string-ref s k) #\*) (char=? (string-ref s (add1 k)) #\/)) (+ k 2)]
          [else (loop (add1 k))])))
;; MULTILINE_STRING : '"""' .*? '"""'   to the first `"""`
(define (multiline-end s n i)
  (and (at? s n i "\"\"\"")
       (let loop ([k (+ i 3)])
         (cond [(> (+ k 3) n) #f]
               [(and (char=? (string-ref s k) #\") (char=? (string-ref s (add1 k)) #\") (char=? (string-ref s (+ k 2)) #\")) (+ k 3)]
               [else (loop (add1 k))]))))
;; STRING : '"' (~[\\"] | '\\u' | '\\r' | '\\n' | '\\t' | '\\"' | '\\\\')* '"'
(define (string-end s n i)
  (let loop ([k (add1 i)])
    (cond [(>= k n) #f]
          [else
           (define c (string-ref s k))
           (cond [(char=? c #\") (add1 k)]
                 [(char=? c #\\)
                  (and (< (add1 k) n)
                       (memv (string-ref s (add1 k)) '(#\u #\r #\n #\t #\" #\\))
                       (loop (+ k 2)))]
                 [else (loop (add1 k))])])))
;; the quoted part of a CODE as it is read here: '"' (~[\\"] | '\\"' | '\\\\')* '"'   (wider than
;; CONCEPT_STRING: the file's header)
(define (quoted-end s n i)
  (let loop ([k (add1 i)])
    (cond [(>= k n) #f]
          [else
           (define c (string-ref s k))
           (cond [(char=? c #\") (add1 k)]
                 [(char=? c #\\)
                  (and (< (add1 k) n) (memv (string-ref s (add1 k)) '(#\" #\\)) (loop (+ k 2)))]
                 [else (loop (add1 k))])])))
;; CONCEPT_STRING : '"' (NONWS_STR | '\\"' | '\\\\')+ (WS (NONWS_STR | '\\"' | '\\\\')+)* '"'
;; words with one white space between them, none at either end
(define (concept-string-end s n i)
  (let word ([k (add1 i)] [any? #f])
    (cond [(>= k n) #f]
          [else
           (define c (string-ref s k))
           (cond [(char=? c #\\)
                  (and (< (add1 k) n) (memv (string-ref s (add1 k)) '(#\" #\\)) (word (+ k 2) #t))]
                 [(char=? c #\") (and any? (add1 k))]
                 [(ws? c)
                  (and any? (< (add1 k) n)
                       (let ([d (string-ref s (add1 k))]) (and (not (ws? d)) (not (char=? d #\"))))
                       (word (add1 k) #f))]
                 [else (word (add1 k) #t)])])))
;; UNIT : '\'' (~[\\'])* '\''
(define (unit-end s n i)
  (let loop ([k (add1 i)])
    (cond [(>= k n) #f]
          [(char=? (string-ref s k) #\') (add1 k)]
          [(char=? (string-ref s k) #\\) #f]
          [else (loop (add1 k))])))
;; REGEX : '/' ('\\/' | ~[*/\r\n]) ('\\/' | ~[/\r\n])* '/'
;; A `/` ends it, or — after a backslash — is part of it: it ends at the last `/` it can reach.
(define (regex-end s n i)
  (define first (add1 i))
  (and (< first n)
       (not (memv (string-ref s first) '(#\* #\/ #\newline #\return)))
       (let loop ([k (add1 first)] [end #f])
         (cond [(>= k n) end]
               [else
                (define c (string-ref s k))
                (cond [(or (char=? c #\newline) (char=? c #\return)) end]
                      [(char=? c #\/) (if (char=? (string-ref s (sub1 k)) #\\) (loop (add1 k) (add1 k)) (add1 k))]
                      [else (loop (add1 k) end)])]))))
;; the list of a REFERENCE, a CODEABLE_REFERENCE and a CANONICAL, from its `(`:
;;   '(' WS* SEQUENCE WS* (WS 'or' WS+ SEQUENCE WS*)* ')'
;; A SEQUENCE is any run without white space, a `)` too: an item ends the list at a `)` inside it (not
;; its first character) or at a `)` that begins the next word, and the list goes on after an item
;; when the next word is `or` and another follows. Of the places it can end, the last.
(define (reference-list-end s n open)
  ;; the last place the list of FSHLexer.g4 can end, reading the item that begins at k
  (define (item k end)
    (define r (run-end s n k))                             ; the item's word is s[k, r)
    (define inside (let loop ([p (sub1 r)]) (cond [(<= p k) #f] [(char=? (string-ref s p) #\)) (add1 p)] [else (loop (sub1 p))])))
    (define next (skip-ws s n r))                          ; the next word
    (cond [(and (< next n) (char=? (string-ref s next) #\))) (add1 next)]
          [(and (> next r) (at? s n next "or")
                (let ([after (+ next 2)]) (and (< after n) (ws? (string-ref s after)))))
           (define following (skip-ws s n (+ next 2)))
           (if (< following n) (item following (or inside end)) (or inside end))]
          [else (or inside end)]))
  (define start (skip-ws s n (add1 open)))
  (and (< start n) (item start #f)))
;; wider than FSHLexer.g4, on purpose: anything from the `(` up to the first `)` — `Reference(A | B)`
;; is one token, so that fsh/lint can say what is wrong with it. The last of the rules: where it is
;; as long as one of FSHLexer.g4's own, that one is the token
(define (wide-reference-end s n open)
  (let loop ([k (add1 open)]) (cond [(>= k n) #f] [(char=? (string-ref s k) #\)) (add1 k)] [else (loop (add1 k))])))
;; run-end : String Nat Nat -> Nat   where the run without white space that begins at i ends
(define (run-end s n i) (let loop ([k i]) (if (and (< k n) (not (ws? (string-ref s k)))) (loop (add1 k)) k)))

;; CODE : SEQUENCE? '#' (SEQUENCE | CONCEPT_STRING)   in the run s[i, r): the whole run, when a `#`
;; of it has something after it; or to the closing quote of a `#"…"` that begins in it — the longer
(define (code-end s n i r)
  (let loop ([k i] [end #f])
    (cond [(>= k r) end]
          [(char=? (string-ref s k) #\#)
           (define whole (and (< (add1 k) r) r))
           (define quoted (and (< (add1 k) r) (char=? (string-ref s (add1 k)) #\") (quoted-end s n (add1 k))))
           (loop (add1 k) (max (or end 0) (or whole 0) (or quoted 0)))]
          [else (loop (add1 k) end)])))
;; (0 for "none" above: a code is never empty)
(define (code-end* s n i r) (let ([e (code-end s n i r)]) (and e (positive? e) e)))

;; the keywords that end in a colon: 'Word' WS* ':'
(define colon-keywords
  '(("Alias" . KW_ALIAS) ("Profile" . KW_PROFILE) ("Extension" . KW_EXTENSION) ("InstanceOf" . KW_INSTANCEOF)
    ("Instance" . KW_INSTANCE) ("Invariant" . KW_INVARIANT) ("ValueSet" . KW_VALUESET) ("CodeSystem" . KW_CODESYSTEM)
    ("Mapping" . KW_MAPPING) ("Logical" . KW_LOGICAL) ("Resource" . KW_RESOURCE) ("Parent" . KW_PARENT) ("Id" . KW_ID)
    ("Title" . KW_TITLE) ("Description" . KW_DESCRIPTION) ("Expression" . KW_EXPRESSION) ("XPath" . KW_XPATH)
    ("Severity" . KW_SEVERITY) ("Usage" . KW_USAGE) ("Source" . KW_SOURCE) ("Target" . KW_TARGET)
    ("RuleSet" . KW_RULESET) ("Context" . KW_CONTEXT) ("Characteristics" . KW_CHARACTERISTICS)))
;; the keywords in parentheses: '(' WS* 'word' WS* ')'
(define paren-keywords
  '(("example" . KW_EXAMPLE) ("preferred" . KW_PREFERRED) ("extensible" . KW_EXTENSIBLE) ("required" . KW_REQUIRED)
    ("exactly" . KW_EXACTLY)))
;; the words with parentheses after them
(define reference-words '(("Reference" . REFERENCE) ("CodeableReference" . CODEABLE_REFERENCE) ("Canonical" . CANONICAL)))
;; the tokens that are one fixed word, and the marks
(define words
  (hash "?!" 'KW_MOD "MS" 'KW_MS "SU" 'KW_SU "TU" 'KW_TU "N" 'KW_NORMATIVE "D" 'KW_DRAFT "from" 'KW_FROM
        "contains" 'KW_CONTAINS "named" 'KW_NAMED "and" 'KW_AND "only" 'KW_ONLY "or" 'KW_OR "obeys" 'KW_OBEYS
        "true" 'KW_TRUE "false" 'KW_FALSE "include" 'KW_INCLUDE "exclude" 'KW_EXCLUDE "codes" 'KW_CODES
        "where" 'KW_WHERE "valueset" 'KW_VSREFERENCE "system" 'KW_SYSTEM "contentReference" 'KW_CONTENTREFERENCE
        "insert" 'KW_INSERT "->" 'ARROW "=" 'EQUAL ":" 'COLON "," 'COMMA))
;; NUMBER, DATETIME, TIME, CARD, each of a whole word (FSHLexer.g4's rules, in its order)
(define number-rx #px"^[+-]?[0-9]+(?:[.][0-9]+)?(?:[eE][+-]?[0-9]+)?$")
(define datetime-rx
  #px"^[0-9]{4}(?:-[0-9]{2}(?:-[0-9]{2}(?:T[0-9]{2}(?::[0-9]{2}(?::[0-9]{2}(?:[.][0-9]+)?)?)?(?:Z|[+-][0-9]{2}:[0-9]{2})?)?)?)?$")
(define time-rx #px"^[0-9]{2}(?::[0-9]{2}(?::[0-9]{2}(?:[.][0-9]+)?)?)?(?:Z|[+-][0-9]{2}:[0-9]{2})?$")
(define card-rx #px"^[0-9]*[.][.](?:[0-9]+|[*])?$")

;; default-token : String Nat Nat -> (values Nat Symbol String)   the token of the default mode at i:
;; where it ends, its kind, and — when it is cut already — its text (else #f)
;; The rules that match at i are tried from the last written to the first, and one takes the place
;; of another when its text is as long or longer: so the longest wins, and of equals the first.
(define (default-token s n i)
  (define c (string-ref s i))
  (cond
    [(ws? c)
     (define star (star-end s n i))
     (if star (values star 'STAR #f) (values (skip-ws s n i) 'WS #f))]
    [else
     (define r (run-end s n i))
     (define word (substring s i r))
     (define end r)
     (define kind 'SEQUENCE)
     (define-syntax-rule (consider! e k) (let ([e* e]) (when (and e* (>= e* end)) (set! end e*) (set! kind k))))
     ;; a fixed word, a mark
     (consider! (and (hash-ref words word #f) r) (hash-ref words word #f))
     (case c
       [(#\/)
        ;; "BLOCK_COMMENT must precede SEQUENCE" (FSHLexer.g4), and it follows the rest: `/*#a*/` is a code
        (when (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\*))
          (consider! (block-comment-end s n i) 'COMMENT))
        (consider! (regex-end s n i) 'REGEX)]
       [(#\^) (consider! (and (> (- r i) 1) r) 'CARET_SEQUENCE)]
       [else (void)])
     (when (or (digit? c) (char=? c #\.) (char=? c #\+) (char=? c #\-))
       (consider! (and (regexp-match? card-rx word) r) 'CARD)
       (consider! (and (regexp-match? time-rx word) r) 'TIME)
       (consider! (and (regexp-match? datetime-rx word) r) 'DATETIME)
       (consider! (and (regexp-match? number-rx word) r) 'NUMBER))
     (when (or (char=? c #\R) (char=? c #\C))
       (for ([w (in-list reference-words)] #:when (at? s n i (car w)))
         (define open (skip-ws s n (+ i (string-length (car w)))))
         (consider! (and (< open n) (char=? (string-ref s open) #\() (wide-reference-end s n open)) (cdr w))))
     (case c
       [(#\R #\C)
        (for ([w (in-list reference-words)] #:when (at? s n i (car w)))
          (define open (skip-ws s n (+ i (string-length (car w)))))
          (consider! (and (< open n) (char=? (string-ref s open) #\() (reference-list-end s n open)) (cdr w)))]
       [(#\()
        (define k (skip-ws s n (add1 i)))
        (for ([w (in-list paren-keywords)] #:when (at? s n k (car w)))
          (define close (skip-ws s n (+ k (string-length (car w)))))
          (consider! (and (< close n) (char=? (string-ref s close) #\)) (add1 close)) (cdr w)))]
       [else (void)])
     ;; CODE is written before the references in FSHLexer.g4: `Reference(a#b)` is a code
     (consider! (code-end* s n i r) 'CODE)
     ;; UNIT is written before CODE: `'a#b'` is a unit
     (when (char=? c #\') (consider! (unit-end s n i) 'UNIT))
     (when (char-upper-case? c)
       (for ([w (in-list colon-keywords)] #:when (at? s n i (car w)))
         (define colon (skip-ws s n (+ i (string-length (car w)))))
         (consider! (and (< colon n) (char=? (string-ref s colon) #\:) (add1 colon)) (cdr w))))
     (case c
       [(#\")
        (consider! (string-end s n i) 'STRING)
        (consider! (multiline-end s n i) 'MULTILINE_STRING)]
       [(#\/)
        ;; a comment's line break may be the text's end (SUSHI gives a text that does not end in a
        ;; line break one before it reads it): the first of the rules, so that `//#a` is a comment there
        (when (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\/))
          (consider! (line-comment-end s n i) 'COMMENT)
          (consider! (star-end s n i) 'STAR))]
       [else (void)])
     (values end kind (and (= end r) word))]))

;; ---- the other modes ----------------------------------------------------------------------------------
;; ruleset-token : String Nat Nat -> (values Nat|#f Symbol|Nat)   after `RuleSet:` and `insert`
;;   PARAM_RULESET_REFERENCE : WS* RSNONWS+ WS* '('      RULESET_REFERENCE : WS* RSNONWS+
;; (RSNONWS: not white space, not `(`). When neither matches: #f, and how many characters were read
;; before that was known.
(define (ruleset-token s n i)
  (define start (skip-ws s n i))
  (define name-end (let loop ([k start]) (if (and (< k n) (not (ws? (string-ref s k))) (not (char=? (string-ref s k) #\())) (loop (add1 k)) k)))
  (cond [(= name-end start) (values #f (if (< start n) (add1 (- start i)) (- start i)))]
        [else
         (define open (skip-ws s n name-end))
         (if (and (< open n) (char=? (string-ref s open) #\())
             (values (add1 open) 'PARAM_RULESET_REFERENCE)
             (values name-end 'RULESET_REFERENCE))]))

;; BRACKETED_PARAM : WS* '[[' ( ~[\]] | (']'~[\]]) | (']]' WS* ~[,) \t\r\n\f NBSP]) )+ ']]' WS* ','
;; LAST_BRACKETED_PARAM : the same, ending in ')'
(define bracketed-rx
  (let* ([ws (string-append " \t\r\n\f" (string nbsp))]
         [ws* (string-append "[" ws "]*")])
    (pregexp (string-append "^" ws* "\\[\\[(?:[^]]|\\][^]]|\\]\\]" ws* "[^,)" ws "])+\\]\\]" ws* "([,)])"))))
;; param-token : String Nat Nat -> (values Nat|#f Symbol|Nat)   a parameter of a RuleSet's name
;;   PLAIN_PARAM : WS* ('\\)' | '\\,' | '\\\\' | ~[),])* WS* ','      LAST_PLAIN_PARAM : … ')'
;; A `,` or a `)` ends a plain parameter, or — after a backslash — is part of it: it ends at the
;; last it can reach. A bracketed one that is as long wins.
(define (param-token s n i)
  (define-values (plain-end plain-kind)
    (let loop ([k i] [end #f] [kind #f])
      (cond [(>= k n) (values end kind)]
            [else
             (define c (string-ref s k))
             (cond [(or (char=? c #\,) (char=? c #\)))
                    (define this (if (char=? c #\,) 'PLAIN_PARAM 'LAST_PLAIN_PARAM))
                    (if (and (> k i) (char=? (string-ref s (sub1 k)) #\\))
                        (loop (add1 k) (add1 k) this)
                        (values (add1 k) this))]
                   [else (loop (add1 k) end kind)])])))
  (define bracketed
    (let ([start (skip-ws s n i)])
      (and (at? s n start "[[") (regexp-match-positions bracketed-rx s i))))
  (cond [(and bracketed (or (not plain-end) (>= (cdar bracketed) plain-end)))
         (values (cdar bracketed) (if (char=? (string-ref s (sub1 (cdar bracketed))) #\,) 'BRACKETED_PARAM 'LAST_BRACKETED_PARAM))]
        [plain-end (values plain-end plain-kind)]
        [else (values #f (- n i))]))

;; item-token : String Nat Nat Symbol Symbol Symbol Symbol -> (values Nat Symbol)   an item of a list
;; after `Context:` (quoted or not) or `Characteristics:`: with a comma after it, or the last
;;   QUOTED_CONTEXT : STRING WS* ','              LAST_QUOTED_CONTEXT : STRING
;;   UNQUOTED_CONTEXT : (SEQUENCE | CODE) WS* ',' LAST_UNQUOTED_CONTEXT : (SEQUENCE | CODE)
;;   CODE_ITEM : CODE WS* ','                     LAST_CODE_ITEM : CODE        (any word here: the header)
;; `quoted` and `last-quoted` are #f where a string is no item of its own.
(define (item-token s n i quoted last-quoted unquoted last-unquoted)
  (cond
    [(ws? (string-ref s i)) (values (skip-ws s n i) 'WS)]
    [else
     (define r (run-end s n i))
     (define end r)
     (define kind last-unquoted)
     (define-syntax-rule (consider! e k) (let ([e* e]) (when (and e* (>= e* end)) (set! end e*) (set! kind k))))
     ;; with-comma : Nat -> Nat | #f   the place after the comma that follows k (white space between)
     (define (with-comma k) (let ([m (skip-ws s n k)]) (and (< m n) (char=? (string-ref s m) #\,) (add1 m))))
     ;; a code whose quoted part holds white space (the last such `#"` of the word that closes)
     (define code (let loop ([k i] [found #f])
                    (cond [(>= k r) found]
                          [(and (char=? (string-ref s k) #\#) (< (add1 k) r) (char=? (string-ref s (add1 k)) #\"))
                           (loop (add1 k) (let ([e (concept-string-end s n (add1 k))]) (if (and e (or (not found) (> e found))) e found)))]
                          [else (loop (add1 k) found)])))
     (consider! code last-unquoted)
     ;; a word and a comma: the word whole and a comma after it, or the word up to its last comma
     (consider! (let loop ([k (sub1 r)]) (cond [(<= k i) #f] [(char=? (string-ref s k) #\,) (add1 k)] [else (loop (sub1 k))])) unquoted)
     (consider! (with-comma r) unquoted)
     (consider! (and code (with-comma code)) unquoted)
     (when (and quoted (char=? (string-ref s i) #\"))
       (define str (string-end s n i))
       (consider! str last-quoted)
       (consider! (and str (with-comma str)) quoted))
     (values end kind)]))

;; ---- the text's tokens --------------------------------------------------------------------------------
;; tokenize : String -> (listof Token)
(define (tokenize s)
  (define-values (tokens problem) (tokenize/partial s))
  (if problem (raise-diagnostic problem) tokens))

;; tokenize/partial : String -> (values (listof Token) diagnostic|#f)
;; The place of a token is kept as Racket's ports count it (token.rkt): `pos`, `line` and `col` are
;; those of the character at i.
(define (tokenize/partial s)
  (define n (string-length s))
  (let loop ([i 0] [pos 1] [line 1] [col 0] [modes '(default)] [acc '()])
    (cond
      [(= i n) (values (reverse acc) #f)]
      [else
       (define-values (end kind word)
         (case (car modes)
           [(default) (default-token s n i)]
           [(ruleset) (let-values ([(e k) (ruleset-token s n i)]) (values e k #f))]
           [(param) (let-values ([(e k) (param-token s n i)]) (values e k #f))]
           [(contexts) (let-values ([(e k) (item-token s n i 'QUOTED_CONTEXT 'LAST_QUOTED_CONTEXT 'UNQUOTED_CONTEXT 'LAST_UNQUOTED_CONTEXT)])
                         (values e k #f))]
           [else (let-values ([(e k) (item-token s n i #f #f 'CODE_ITEM 'LAST_CODE_ITEM)]) (values e k #f))]))
       (cond
         [(not end)
          ;; no rule takes the text: said at the place, with what follows the characters read on the
          ;; line (`kind` is how many were read)
          (define rest-start (+ i kind))
          (define rest (substring s rest-start (min n (+ rest-start 30))))
          (values (reverse acc)
                  (diagnostic 'fsh 'lex 'error
                              (format "unrecognized text `~a`" (string-trim (car (string-split (string-append rest " ") "\n"))))
                              (loc #f line (add1 col) pos #f)))]
         [else
          (define text (or word (substring s i end)))
          (define-values (pos* line* col*) (advance s i end pos line col))
          (define span (- pos* pos))
          (define-syntax-rule (tok v skip?) (token-struct kind v pos line col span skip?))
          (define-values (token modes*)
            (case kind
              [(SEQUENCE STAR CARD CARET_SEQUENCE REGEX DATETIME TIME REFERENCE CODEABLE_REFERENCE CANONICAL
                BRACKETED_PARAM PLAIN_PARAM QUOTED_CONTEXT UNQUOTED_CONTEXT CODE_ITEM)
               (values (tok text #f) modes)]
              [(WS COMMENT) (values (tok text #t) modes)]
              [(STRING) (values (tok (unescape (trim-quotes text)) #f) modes)]
              [(MULTILINE_STRING) (values (tok (trim-multiline text) #f) modes)]
              [(CODE) (values (tok (code-tok text) #f) modes)]
              [(NUMBER) (values (tok (string->number text) #f) modes)]
              [(UNIT) (values (tok (trim-quotes text) #f) modes)]
              [(KW_RULESET KW_INSERT) (values (tok text #f) (cons 'ruleset modes))]
              [(KW_CONTEXT) (values (tok text #f) (cons 'contexts modes))]
              [(KW_CHARACTERISTICS) (values (tok text #f) (cons 'codes modes))]
              [(PARAM_RULESET_REFERENCE) (values (tok (clean-ref text) #f) (cons 'param modes))]
              [(RULESET_REFERENCE) (values (tok (clean-ref text) #f) (cdr modes))]
              [(LAST_BRACKETED_PARAM LAST_PLAIN_PARAM) (values (tok text #f) (cddr modes))]
              [(LAST_QUOTED_CONTEXT LAST_UNQUOTED_CONTEXT LAST_CODE_ITEM) (values (tok text #f) (cdr modes))]
              [else (values (tok text #f) modes)]))             ; the other keywords and the marks
          (loop end pos* line* col* modes* (cons token acc))])])))

;; advance : String Nat Nat Nat Nat Nat -> (values Nat Nat Nat)   the position, line and column of
;; the character at j, from those of the character at i: a return or a line feed begins a line and
;; is one position — a line feed after a return is part of it —, a tab goes to the next multiple of
;; eight, anything else is one column
(define (advance s i j pos line col)
  (let loop ([k i] [pos pos] [line line] [col col])
    (cond [(>= k j) (values pos line col)]
          [else
           (define c (string-ref s k))
           (cond [(char=? c #\newline)
                  (if (and (> k 0) (char=? (string-ref s (sub1 k)) #\return))
                      (loop (add1 k) pos line col)
                      (loop (add1 k) (add1 pos) (add1 line) 0))]
                 [(char=? c #\return) (loop (add1 k) (add1 pos) (add1 line) 0)]
                 [(char=? c #\tab) (loop (add1 k) (add1 pos) line (+ (- col (modulo col 8)) 8))]
                 [else (loop (add1 k) (add1 pos) line (add1 col))])])))

(module+ test
  (require rackunit (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic->string))
  ;; kinds : String -> (listof (list Symbol Value))   the tokens that are no white space or comment
  (define (kinds s) (for/list ([t (in-list (tokenize s))] #:unless (token-struct-skip? t)) (list (token-struct-type t) (token-struct-val t))))
  ;; the longest text, and of equals the rule written first
  (check-equal? (kinds "Profile: P Profile:x \"a\" \"a\"b 40 2020 2020-01 12:30 12Z 1..* ..3 -5 +2020-01-01")
                '((KW_PROFILE "Profile:") (SEQUENCE "P") (SEQUENCE "Profile:x") (STRING "a") (SEQUENCE "\"a\"b") (NUMBER 40)
                  (NUMBER 2020) (DATETIME "2020-01") (TIME "12:30") (TIME "12Z") (CARD "1..*") (CARD "..3") (NUMBER -5)
                  (SEQUENCE "+2020-01-01")))
  (check-equal? (kinds "MS MSx ?! from -> = : , (required) ( exactly ) ^short ^ 'mg' /a\\/b/ /a/b")
                '((KW_MS "MS") (SEQUENCE "MSx") (KW_MOD "?!") (KW_FROM "from") (ARROW "->") (EQUAL "=") (COLON ":") (COMMA ",")
                  (KW_REQUIRED "(required)") (KW_EXACTLY "( exactly )") (CARET_SEQUENCE "^short") (SEQUENCE "^") (UNIT "mg")
                  (REGEX "/a\\/b/") (SEQUENCE "/a/b")))
  ;; strings: FSH's escapes and no other; three quotes to the next three
  (check-equal? (kinds "\"a\\nb \\\"q\\\"\" \"a\\|b\" \"\"\"m \"x\" \"\"\" \"\"")
                `((STRING "a\nb \"q\"") (SEQUENCE "\"a\\|b\"") (MULTILINE_STRING "m \"x\" ") (STRING "")))
  ;; codes: a `#` in a word; a quoted part with spaces; a system that holds a `#`
  (check-equal? (kinds "#a $s#b a#b#\"c d\" #\" lead\" x#")
                `((CODE ,(code-tok "#a")) (CODE ,(code-tok "$s#b")) (CODE ,(code-tok "a#b#\"c d\"")) (CODE ,(code-tok "#\" lead\""))
                  (SEQUENCE "x#")))
  ;; a rule's `*`, with the line break (and the comment line) before it; comments
  (check-equal? (kinds "a  \n\n  * b // c\n* d /* e */ f\n// g\n*h /***/ i /* j **/ k */")
                '((SEQUENCE "a") (STAR "  \n\n  * ") (SEQUENCE "b") (STAR " // c\n* ") (SEQUENCE "d") (SEQUENCE "f") (SEQUENCE "*h")
                  (SEQUENCE "i") (SEQUENCE "k") (SEQUENCE "*/")))
  ;; references: FSHLexer.g4's list goes on over `) or X` to the last `)`; anything to the first `)` else
  (check-equal? (kinds "Reference(A or B) Reference (A) or Canonical(B|1.0) or C Reference(A | B) Referencex(A) CodeableReference(A)x")
                '((REFERENCE "Reference(A or B)") (REFERENCE "Reference (A) or Canonical(B|1.0)") (KW_OR "or") (SEQUENCE "C")
                  (REFERENCE "Reference(A | B)") (SEQUENCE "Referencex(A)") (SEQUENCE "CodeableReference(A)x")))
  ;; the modes: a RuleSet's name and its parameters; contexts; characteristics
  (check-equal? (kinds "RuleSet: R(a, [[b, c]], d\\) e)\n* insert  S\n* x insert T ( [[u]]v]] , w)")
                '((KW_RULESET "RuleSet:") (PARAM_RULESET_REFERENCE "R") (PLAIN_PARAM "a,") (BRACKETED_PARAM " [[b, c]],")
                  (LAST_PLAIN_PARAM " d\\) e)") (STAR "\n* ") (KW_INSERT "insert") (RULESET_REFERENCE "S") (STAR "\n* ")
                  (SEQUENCE "x") (KW_INSERT "insert") (PARAM_RULESET_REFERENCE "T") (BRACKETED_PARAM " [[u]]v]] ,") (LAST_PLAIN_PARAM " w)")))
  (check-equal? (kinds "Context: \"a b\", c , d#\"e f\"\nCharacteristics: #a, b\n* x")
                '((KW_CONTEXT "Context:") (QUOTED_CONTEXT "\"a b\",") (UNQUOTED_CONTEXT "c ,") (LAST_UNQUOTED_CONTEXT "d#\"e f\"")
                  (KW_CHARACTERISTICS "Characteristics:") (CODE_ITEM "#a,") (LAST_CODE_ITEM "b") (STAR "\n* ") (SEQUENCE "x")))
  ;; places: a \r\n is one position, a tab goes to the next multiple of eight
  (check-equal? (for/list ([t (in-list (tokenize "a\tb\r\nc d\re"))] #:unless (token-struct-skip? t))
                  (list (token-struct-val t) (token-struct-offset t) (token-struct-line t) (token-struct-column t) (token-struct-span t)))
                '(("a" 1 1 0 1) ("b" 3 1 8 1) ("c" 5 2 0 1) ("d" 7 2 2 1) ("e" 9 3 0 1)))
  ;; what no rule takes
  (define (refusal s) (let-values ([(ts d) (tokenize/partial s)]) (list (length ts) (and d (diagnostic->string d)))))
  (check-equal? (refusal "RuleSet: (x)\n* a") '(1 "<input>:1:9: fsh lex error: unrecognized text `x)`"))
  (check-equal? (refusal "* insert R(a b\n* x 1..1\n") '(4 "<input>:1:12: fsh lex error: unrecognized text ``"))
  (check-equal? (refusal "RuleSet:") '(1 #f))
  (check-exn exn:fail:diagnostic? (lambda () (tokenize "RuleSet:  "))))
