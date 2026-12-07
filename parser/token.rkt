#lang racket/base

;;; token.rkt — a token of FSH text.
;;;
;;; A Token is (token-struct type val offset line column span skip?):
;;;   type    a symbol, the token's kind as SUSHI's grammar names it (KW_PROFILE, STRING, SEQUENCE, …;
;;;           WS and COMMENT for what stands between tokens)
;;;   val     its value: its text, a string without its quotes and escapes, a number for NUMBER, a
;;;           code-tok for CODE, a RuleSet's name without the space and the `(` around it
;;;   offset  where it starts, as a position from 1 — a line break written \r\n is ONE position, as
;;;           Racket's ports count
;;;   line    its line, from 1          column  its column, from 0 (a tab goes to the next multiple of 8)
;;;   span    its length in positions   skip?   #t for white space and comments: no parser reads them
;;; The fields and their names are those of brag's token (brag/support), which this was until
;;; 2026-12-07; brag's module brings the generated-lexer library with it (~100 ms to load), and
;;; nothing a program runs needs that now (the tests that ask the published grammar's parser, brag's,
;;; give it brag's tokens: parse.rkt's `grammar` submodule).

(provide (struct-out token-struct))

(struct token-struct (type val offset line column span skip?) #:transparent)
