#lang racket/base

;;; lexer-rules.rkt — the PUBLISHED token rules of FSH: FSHLexer.g4 (SUSHI's, vendored beside this
;;; file) ported to the rules of a generated lexer.
;;;
;;; It is not what tokenizes FSH: lexer.rkt is, written by hand, and nothing a program runs loads
;;; this module. It is here to say what a token of FSH is in rules — a regular expression to a kind
;;; of token, a lexer to a mode — and it is held to the tokenizer by test (tests/lexer-test.rkt): the
;;; lexer generated from these rules gives, for every text of the test, the tokens lexer.rkt gives,
;;; or refuses the text where it does. A change to the tokens is made in both.
;;;
;;; FSH is line-oriented and the ANTLR lexer uses pushMode/popMode. parser-tools/lex has no
;;; modes, so `tokenize` keeps a local mode-stack box and one `lexer` per ANTLR mode; the
;;; returned thunk dispatches on the stack top, and lexer actions mutate the stack (push/pop).
;;; Named tokens carry symbol types, FSH.g4's terminals (KW_PROFILE, STRING, SEQUENCE, …).
;;; Structured tokens are ordered before SEQUENCE so same-length ties resolve in their favor (ANTLR's
;;; longest match, and of equals the rule written first).

(require (prefix-in brag: (only-in brag/support token-struct? token-struct-type token-struct-val token-struct-offset
                                   token-struct-line token-struct-column token-struct-span token-struct-skip?))
         (only-in brag/support token srcloc-token? srcloc-token-token srcloc-token-srcloc)
         br-parser-tools/lex
         (prefix-in : br-parser-tools/lex-sre)
         racket/string
         racket/contract
         "token.rkt"
         ;; a token's value of its text, as the tokenizer makes it
         (only-in "lexer.rkt" trim-quotes trim-multiline unescape clean-ref)
         (only-in "ast.rkt" code-tok)
         (only-in fhir/diagnostic diagnostic diagnostic? loc raise-diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic))

(provide
 (contract-out
  [tokenize (-> input-port? any/c)]     ; FSH source port -> a thunk that answers the next token
  ;; a text's tokens, spaces and comments among them (marked `skip?`); text no rule takes raises
  ;; exn:fail:diagnostic
  [rules-tokens (-> string? list?)]
  ;; the tokens before the first text no rule takes, and the diagnostic of that text (#f: none)
  [rules-tokens/partial (-> string? (values list? any/c))]))

;; ---- shared character-class / fragment abbreviations ----------------
(define-lex-abbrevs
  [nl       (:or "\r\n" "\n" "\r")]
  [hs       (:or #\space #\tab #\page #\u00A0)]      ; horizontal space (incl nbsp)
  [anyws    (:or nl hs)]
  [nonws    (:~ #\space #\tab #\return #\newline #\page #\u00A0)]
  [digit    (:/ "0" "9")]
  [line-comment (:: "//" (:* (:~ #\newline #\return)) (:? nl))]
  ;; '/*' .*? '*/' : to the FIRST `*/` (the body holds no `*/`: a star in it is followed by more stars
  ;; and then by something that is neither a star nor a slash)
  [block-comment (:: "/*" (:* (:or (:~ #\*) (:: (:+ #\*) (:~ #\* #\/)))) (:+ #\*) "/")]
  ;; a string's inside: any character but a quote or a backslash, or one of FSH's escapes (FSHLexer.g4's
  ;; STRING: a backslash before anything else ends no string)
  [str-body (:* (:or (:~ #\" #\\) "\\u" "\\r" "\\n" "\\t" "\\\"" "\\\\"))]
  [ws1      (:or hs #\return #\newline)]                 ; one character of white space
  [seq      (:+ nonws)]                                   ; FSHLexer.g4's SEQUENCE
  ;; ( ITEM or ITEM … )   as FSHLexer.g4 writes the inside of a Reference, a CodeableReference and a
  ;; Canonical. An ITEM is a SEQUENCE, which a `)` is part of: the list goes on over `) or X` to the
  ;; last `)` it can end at (`Reference(A) or Reference(B)` is ONE token there, and so here)
  [or-list  (:: "(" (:* anyws) seq (:* anyws) (:* (:: ws1 "or" (:+ anyws) seq (:* anyws))) ")")]
  ;; FSHLexer.g4's CONCEPT_STRING: words with one white space between them, none at either end
  [concept-word (:+ (:or (:& nonws (:~ #\\ #\")) "\\\"" "\\\\"))]
  [concept-string (:: "\"" concept-word (:* (:: ws1 concept-word)) "\"")]
  [ml-body  (:* (:or (:~ #\") (:: #\" (:~ #\")) (:: #\" #\" (:~ #\"))))]
  [hh       (:: digit digit)]
  [time-frag (:: hh (:? (:: ":" hh (:? (:: ":" hh (:? (:: "." (:+ digit)))))))
                 (:? (:or "Z" (:: (:or "+" "-") hh ":" hh))))]
  [rsnonws  (:~ #\space #\tab #\return #\newline #\page #\u00A0 #\()]
  ;; what stands between `[[` and `]]`: not empty; a `]]` inside it is one that neither a `,` nor a
  ;; `)` nor white space follows
  [bracketed-body (:+ (:or (:~ #\]) (:: #\] (:~ #\])) (:: "]]" (:* anyws) (:& nonws (:~ #\, #\))))))])

;; -------------------------------------------------------------------
;; tokenize: fresh mode stack per call; lexers close over push!/pop!
;; -------------------------------------------------------------------
;; rules-tokens : String -> (listof Token)
(define (rules-tokens str)
  (define-values (tokens problem) (rules-tokens/partial str))
  (if problem (raise-diagnostic problem) tokens))
;; rules-tokens/partial : String -> (values (listof Token) diagnostic|#f)
(define (rules-tokens/partial str)
  (define next (tokenize (open-input-string str)))
  (let loop ([acc '()])
    (define t (with-handlers ([exn:fail:diagnostic? exn:fail:diagnostic-diagnostic]) (next)))
    (cond [(diagnostic? t) (values (reverse acc) t)]
          [(or (void? t) (eof-object? t)) (values (reverse acc) #f)]
          [else (loop (cons (token-struct (brag:token-struct-type t) (brag:token-struct-val t) (brag:token-struct-offset t)
                                          (brag:token-struct-line t) (brag:token-struct-column t) (brag:token-struct-span t)
                                          (brag:token-struct-skip? t))
                            acc))])))

(define (tokenize ip)
  (port-count-lines! ip)
  ;; positioned : lexer-srcloc result -> token   the token with its line/column/position/span
  ;; (a parse error is said at them; the token accessors downstream are unchanged)
  (define (positioned t)
    (cond [(srcloc-token? t)
           (define tok (srcloc-token-token t))
           (define sl (srcloc-token-srcloc t))
           (if (brag:token-struct? tok)
               (token (brag:token-struct-type tok) (brag:token-struct-val tok)
                      #:line (srcloc-line sl) #:column (srcloc-column sl)
                      #:position (srcloc-position sl) #:span (srcloc-span sl)
                      #:skip? (brag:token-struct-skip? tok))
               tok)]
          [else t]))
  (define modes (box '(default)))
  (define (push! m) (set-box! modes (cons m (unbox modes))))
  (define (pop!)    (set-box! modes (cdr (unbox modes))))

  ;; ===== DEFAULT mode =====
  (define default-lexer
    (lexer-srcloc
     [(eof) (void)]
     ;; STAR: a rule line — newline (or line comment) + ws + '*' + space. Must precede WS.
     ;; Trailing spaces before the newline and BLANK lines after it belong to the STAR too: the WS
     ;; rule below is greedy, so a bare `(:* hs)` here let WS swallow " \n" / "\n\n" (newline
     ;; included) and strand the `*` as a SEQUENCE — any rule after a line with trailing whitespace,
     ;; or after a blank line, failed to parse. Longest match now always prefers STAR.
     ;; The comment before a STAR ends in its line break (FSHLexer.g4's LINE_COMMENT does).
     [(:: (:* hs) (:or nl (:: "//" (:* (:~ #\newline #\return)) nl)) (:* anyws) "*" (:or #\space #\u00A0)) (token 'STAR lexeme)]
     ;; A comment's line break may be the text's end: SUSHI gives a text that does not end in a line
     ;; break one before it reads it, so the last line of a file is a comment there too. Written
     ;; first for that: `//#a` at the end of a text is a comment, as `//#a` and a line break is.
     [line-comment    (token 'COMMENT lexeme #:skip? #t)]
     [(:+ anyws)      (token 'WS lexeme #:skip? #t)]

     ;; strings (multiline before string)
     [(:: "\"\"\"" ml-body "\"\"\"") (token 'MULTILINE_STRING (trim-multiline lexeme))]
     [(:: "\"" str-body "\"")        (token 'STRING (unescape (trim-quotes lexeme)))]

     ;; keyword-with-colon declarations (single tokens; longer than SEQUENCE for "Profile:")
     [(:: "Alias"           (:* anyws) ":") (token 'KW_ALIAS lexeme)]
     [(:: "Profile"         (:* anyws) ":") (token 'KW_PROFILE lexeme)]
     [(:: "Extension"       (:* anyws) ":") (token 'KW_EXTENSION lexeme)]
     [(:: "InstanceOf"      (:* anyws) ":") (token 'KW_INSTANCEOF lexeme)]
     [(:: "Instance"        (:* anyws) ":") (token 'KW_INSTANCE lexeme)]
     [(:: "Invariant"       (:* anyws) ":") (token 'KW_INVARIANT lexeme)]
     [(:: "ValueSet"        (:* anyws) ":") (token 'KW_VALUESET lexeme)]
     [(:: "CodeSystem"      (:* anyws) ":") (token 'KW_CODESYSTEM lexeme)]
     [(:: "Mapping"         (:* anyws) ":") (token 'KW_MAPPING lexeme)]
     [(:: "Logical"         (:* anyws) ":") (token 'KW_LOGICAL lexeme)]
     [(:: "Resource"        (:* anyws) ":") (token 'KW_RESOURCE lexeme)]
     [(:: "Parent"          (:* anyws) ":") (token 'KW_PARENT lexeme)]
     [(:: "Id"              (:* anyws) ":") (token 'KW_ID lexeme)]
     [(:: "Title"           (:* anyws) ":") (token 'KW_TITLE lexeme)]
     [(:: "Description"     (:* anyws) ":") (token 'KW_DESCRIPTION lexeme)]
     [(:: "Expression"      (:* anyws) ":") (token 'KW_EXPRESSION lexeme)]
     [(:: "XPath"           (:* anyws) ":") (token 'KW_XPATH lexeme)]
     [(:: "Severity"        (:* anyws) ":") (token 'KW_SEVERITY lexeme)]
     [(:: "Usage"           (:* anyws) ":") (token 'KW_USAGE lexeme)]
     [(:: "Source"          (:* anyws) ":") (token 'KW_SOURCE lexeme)]
     [(:: "Target"          (:* anyws) ":") (token 'KW_TARGET lexeme)]
     ;; mode-pushing declarations
     [(:: "RuleSet"         (:* anyws) ":") (begin (push! 'ruleset) (token 'KW_RULESET lexeme))]
     [(:: "Context"         (:* anyws) ":") (begin (push! 'contexts) (token 'KW_CONTEXT lexeme))]
     [(:: "Characteristics" (:* anyws) ":") (begin (push! 'codes) (token 'KW_CHARACTERISTICS lexeme))]

     ;; strength / exactly
     [(:: "(" (:* anyws) "example"    (:* anyws) ")") (token 'KW_EXAMPLE lexeme)]
     [(:: "(" (:* anyws) "preferred"  (:* anyws) ")") (token 'KW_PREFERRED lexeme)]
     [(:: "(" (:* anyws) "extensible" (:* anyws) ")") (token 'KW_EXTENSIBLE lexeme)]
     [(:: "(" (:* anyws) "required"   (:* anyws) ")") (token 'KW_REQUIRED lexeme)]
     [(:: "(" (:* anyws) "exactly"    (:* anyws) ")") (token 'KW_EXACTLY lexeme)]
     ["?!" (token 'KW_MOD lexeme)]

     ;; word keywords (before SEQUENCE; whitespace-delimited so won't split paths)
     ["MS" (token 'KW_MS lexeme)] ["SU" (token 'KW_SU lexeme)] ["TU" (token 'KW_TU lexeme)]
     ["N" (token 'KW_NORMATIVE lexeme)] ["D" (token 'KW_DRAFT lexeme)]
     ["from" (token 'KW_FROM lexeme)] ["contains" (token 'KW_CONTAINS lexeme)]
     ["named" (token 'KW_NAMED lexeme)] ["and" (token 'KW_AND lexeme)]
     ["only" (token 'KW_ONLY lexeme)] ["or" (token 'KW_OR lexeme)]
     ["obeys" (token 'KW_OBEYS lexeme)] ["true" (token 'KW_TRUE lexeme)]
     ["false" (token 'KW_FALSE lexeme)] ["include" (token 'KW_INCLUDE lexeme)]
     ["exclude" (token 'KW_EXCLUDE lexeme)] ["codes" (token 'KW_CODES lexeme)]
     ["where" (token 'KW_WHERE lexeme)] ["valueset" (token 'KW_VSREFERENCE lexeme)]
     ["system" (token 'KW_SYSTEM lexeme)] ["contentReference" (token 'KW_CONTENTREFERENCE lexeme)]
     ["insert" (begin (push! 'ruleset) (token 'KW_INSERT lexeme))]


     ;; literals / codes (all before SEQUENCE so same-length ties win), in FSHLexer.g4's order: of
     ;; rules that match the same text the first is the token (`'a#b'` is a unit, `/a#b/` a code)
     [(:: "'" (:* (:~ #\' #\\)) "'") (token 'UNIT (trim-quotes lexeme))]
     ;; CODE : SEQUENCE? '#' (SEQUENCE | CONCEPT_STRING)   — the system may hold a `#` itself. The
     ;; quoted form is read wider than CONCEPT_STRING, on purpose (any text to the closing quote):
     ;; fsh/lint says what is wrong with one that is no concept string
     [(:: (:* nonws) "#" (:or (:: "\"" (:* (:or (:~ #\" #\\) "\\\"" "\\\\")) "\"") (:+ nonws)))
      (token 'CODE (code-tok lexeme))]
     ;; typed forms (before SEQUENCE; after CODE, as FSHLexer.g4 writes them: `Reference(a#b)` is a code)
     ;; FSHLexer.g4's form (`or-list`)
     [(:: "Reference"         (:* anyws) or-list) (token 'REFERENCE lexeme)]
     [(:: "CodeableReference" (:* anyws) or-list) (token 'CODEABLE_REFERENCE lexeme)]
     [(:: "Canonical"         (:* anyws) or-list) (token 'CANONICAL lexeme)]
     ;; wider than FSHLexer.g4, on purpose: anything up to the first `)` — `Reference(A | B)` is one
     ;; token so that fsh/lint can say what is wrong with it. After FSHLexer.g4's own rules: where it
     ;; is as long as one of them, that one is the token
     [(:: "Reference"         (:* anyws) "(" (:* (:~ #\))) ")") (token 'REFERENCE lexeme)]
     [(:: "CodeableReference" (:* anyws) "(" (:* (:~ #\))) ")") (token 'CODEABLE_REFERENCE lexeme)]
     [(:: "Canonical"         (:* anyws) "(" (:* (:~ #\))) ")") (token 'CANONICAL lexeme)]
     ;; NUMBER, DATETIME, TIME as FSHLexer.g4 writes them, NUMBER first: a bare `6000` is a year and
     ;; a bare `40` an hour there too, and of rules that match the same text the first wins — every
     ;; quantity of four or two digits (`6000 'cGy'`, `40 'mg'`) is a NUMBER. A year assigned to a date
     ;; element still compiles to "2020" (compile.rkt's coerce writes numbers as strings there)
     [(:: (:? (:or "+" "-")) (:+ digit) (:? (:: "." (:+ digit)))
          (:? (:: (:or "e" "E") (:? (:or "+" "-")) (:+ digit))))
      (token 'NUMBER (string->number lexeme))]
     [(:: digit digit digit digit (:? (:: "-" hh (:? (:: "-" hh (:? (:: "T" time-frag)))))))
      (token 'DATETIME lexeme)]
     [time-frag (token 'TIME lexeme)]
     [(:: (:? (:+ digit)) ".." (:? (:or (:+ digit) "*"))) (token 'CARD lexeme)]
     [(:: "^" (:+ nonws)) (token 'CARET_SEQUENCE lexeme)]
     [(:: "/" (:or "\\/" (:~ #\* #\/ #\return #\newline))
          (:* (:or "\\/" (:~ #\/ #\return #\newline))) "/")
      (token 'REGEX lexeme)]

     ;; punctuation
     ["->" (token 'ARROW lexeme)]
     ["="  (token 'EQUAL lexeme)]
     [":"  (token 'COLON lexeme)]
     [","  (token 'COMMA lexeme)]

     ;; "BLOCK_COMMENT must precede SEQUENCE so that a block comment without whitespace does not become
     ;; a SEQUENCE" (FSHLexer.g4) — and it follows the rest: `/*#a*/` is a code
     [block-comment   (token 'COMMENT lexeme #:skip? #t)]
     ;; catch-all non-whitespace
     [(:+ nonws) (token 'SEQUENCE lexeme)]))

  ;; ===== RULESET_OR_INSERT mode =====
  (define ruleset-lexer
    (lexer-srcloc
     [(eof) (void)]
     [(:: (:* anyws) (:+ rsnonws) (:* anyws) "(")
      (begin (push! 'param) (token 'PARAM_RULESET_REFERENCE (clean-ref lexeme)))]
     [(:: (:* anyws) (:+ rsnonws))
      (begin (pop!) (token 'RULESET_REFERENCE (clean-ref lexeme)))]))

  ;; ===== PARAM_RULESET_OR_INSERT mode =====
  (define param-lexer
    (lexer-srcloc
     [(eof) (void)]
     [(:: (:* anyws) "[[" bracketed-body "]]" (:* anyws) ")")
      (begin (pop!) (pop!) (token 'LAST_BRACKETED_PARAM lexeme))]
     [(:: (:* anyws) "[[" bracketed-body "]]" (:* anyws) ",")
      (token 'BRACKETED_PARAM lexeme)]
     [(:: (:* anyws) (:* (:or "\\)" "\\," "\\\\" (:~ #\) #\,))) (:* anyws) ")")
      (begin (pop!) (pop!) (token 'LAST_PLAIN_PARAM lexeme))]
     [(:: (:* anyws) (:* (:or "\\)" "\\," "\\\\" (:~ #\) #\,))) (:* anyws) ",")
      (token 'PLAIN_PARAM lexeme)]))

  ;; ===== LIST_OF_CONTEXTS mode =====
  (define contexts-lexer
    (lexer-srcloc
     [(eof) (void)]
     [(:+ anyws) (token 'WS lexeme #:skip? #t)]
     [(:: "\"" str-body "\"" (:* anyws) ",") (token 'QUOTED_CONTEXT lexeme)]
     [(:: "\"" str-body "\"")          (begin (pop!) (token 'LAST_QUOTED_CONTEXT lexeme))]
     ;; (SEQUENCE | CODE): a code whose quoted part holds a space is one context too
     [(:: (:or seq (:: (:* nonws) "#" concept-string)) (:* anyws) ",")   (token 'UNQUOTED_CONTEXT lexeme)]
     [(:or seq (:: (:* nonws) "#" concept-string))                       (begin (pop!) (token 'LAST_UNQUOTED_CONTEXT lexeme))]))

  ;; ===== LIST_OF_CODES mode =====
  (define codes-lexer
    (lexer-srcloc
     [(eof) (void)]
     [(:+ anyws) (token 'WS lexeme #:skip? #t)]
     ;; FSHLexer.g4 takes a CODE here; any word is taken, on purpose: fsh/lint says a characteristic
     ;; without its `#`
     [(:: (:or seq (:: (:* nonws) "#" concept-string)) (:* anyws) ",") (token 'CODE_ITEM lexeme)]
     [(:or seq (:: (:* nonws) "#" concept-string))                     (begin (pop!) (token 'LAST_CODE_ITEM lexeme))]))

  (lambda ()
    (define-values (line col pos) (port-next-location ip))
    ;; text no rule matches is a positioned LEX error
    (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:diagnostic? e))))
                     (lambda (e)
                       (define rest (let ([s (peek-string 30 0 ip)]) (if (eof-object? s) "" (car (string-split (string-append s " ") "\n")))))
                       (raise-diagnostic (diagnostic 'fsh 'lex 'error (format "unrecognized text `~a`" (string-trim rest))
                                                     (loc #f line (and col (add1 col)) pos #f))))])
      (positioned
       ((case (car (unbox modes))
          [(default)  default-lexer]
          [(ruleset)  ruleset-lexer]
          [(param)    param-lexer]
          [(contexts) contexts-lexer]
          [(codes)    codes-lexer])
        ip)))))
