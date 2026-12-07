#lang racket/base

;;; grammar-corpus.rkt — the texts the grammar tests ask their questions of.
;;;
;;; Three tests read FSH two ways and hold the two to one answer:
;;;   tests/descent-test.rkt   the parser in use (parser/descent.rkt) and the parser brag builds from
;;;                            the published grammar (parser/grammar.rkt);
;;;   tests/lexer-test.rkt     the tokenizer in use (parser/lexer.rkt, written by hand) and the
;;;                            published token rules (parser/lexer-rules.rkt);
;;;   tests/antlr-test.rkt     the tokenizer and parser in use and the ones ANTLR generates from
;;;                            SUSHI's own FSHLexer.g4 and FSH.g4.
;;; This module is their corpus, so that the three are asked of the same texts:
;;;   - every .fsh file the repository vendors (IPS, mCODE, Genomics Reporting, Plan-Net, HRex, the
;;;     SUSHI golden corpus), SUSHI's 515 importer texts (as written and left-aligned), every FSH block
;;;     of guide.md and ig-guide.md;
;;;   - every value form in every place a value stands;
;;;   - entities grown from the grammar's productions, one in four broken (seeded);
;;;   - a group for each form the grammar reads two ways, or needs more than a token to decide;
;;;   - texts with one token removed, doubled, swapped with the next or replaced by one of another
;;;     kind (`text-mutants`: made of the small texts above by where their tokens stand);
;;;   - character soups (`character-soups`): short random texts over the characters and words the
;;;     token rules tell apart;
;;;   - every short text (`all-strings`): of one character of each kind the rules tell apart
;;;     (`characters`), and after each beginning that changes the lexer's mode (`beginnings`).

(require racket/runtime-path racket/file racket/list racket/string json
         (only-in "../parser/token.rkt" token-struct-type token-struct-skip? token-struct-offset token-struct-span)
         (only-in "../parser/lexer.rkt" tokenize))

(provide fsh-files blocks left-align seeded
         value-forms value-places gen-entity broken words value-set-headers parameters
         ;; the texts, by group: each a (cons label (listof String)), or a thunk of such
         guide-directories guide-texts importer-texts block-texts value-texts generated-texts
         vs-caret-texts vs-insert-texts rs-caret-texts rs-insert-texts rs-param-insert-texts
         rs-path-param-insert-texts rs-concept-texts rs-codes-texts together-texts
         obeys-texts and-system-texts two-way
         sample-lexemes text-mutants character-soups
         all-strings characters fewer-characters beginnings)

(define-runtime-path here ".")
(define-runtime-path vendor "vendor")

;; ---- files, blocks -------------------------------------------------------------------------------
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

;; words : (listof String) Nat -> (listof String)   every sequence of up to n of the words, spaced
(define (words alphabet n)
  (let loop ([n n])
    (if (zero? n) '("")
        (cons "" (for*/list ([w (in-list alphabet)] [rest (in-list (loop (sub1 n)))]) (string-append " " w rest))))))
(define value-set-headers '("ValueSet: V" "ValueSet: V\nId: v" "ValueSet: V\nTitle: \"T\"\nId: v\nDescription: \"d\"" "ValueSet: 3\nDescription: \"\"\"d\"\"\""))
(define parameters '("(a)" "(a, b)" "([[a]])" "([[a, b]], c)" "(a, [[b]], c, d)" "(\\), x)" "(a, b, c, d, e, f)" "( a , b )"))

;; ---- the texts, by group ----------------------------------------------------------------------------
;; A Group is (cons String (listof String)): a label and its texts.
(define guide-directories '("ips-2.0.1" "mcode-4.0.0" "genomics-reporting-2.0.0" "plannet-1.2.0" "hrex-1.1.0" "golden"))
;; guide-texts : -> (listof Group)   every vendored .fsh file, a group to a guide
(define (guide-texts)
  (for/list ([d (in-list guide-directories)])
    (cons d (map file->string (fsh-files (build-path vendor d))))))
;; importer-texts : -> (listof String)   SUSHI's importer test inputs, as written and left-aligned
(define (importer-texts)
  (define cases (call-with-input-file (build-path vendor "sushi-importer" "cases.json") read-json))
  (append* (for/list ([c (in-list cases)]) (let ([s (hash-ref c 'input)]) (list s (left-align s))))))
;; block-texts : -> (listof String)   the FSH blocks of guide.md and ig-guide.md
(define (block-texts)
  (append (blocks (build-path here 'up "guide.md")) (blocks (build-path here 'up "ig-guide.md"))))
;; every value form in every place a value stands
(define value-texts
  (for*/list ([place (in-list value-places)] [v (in-list value-forms)] [exactly (in-list (if (caddr place) '("" " (exactly)") '("")))])
    (string-append (car place) "\n" (cadr place) v exactly "\n")))
;; generated-texts : -> (listof String)   2,000 entities grown from the grammar, one in four broken
(define (generated-texts)
  (define r (seeded 20261114))
  (for/list ([k 2000])
    (define e (gen-entity r))
    (if (zero? (random 4 r)) (broken r e) e)))

;; the forms that take more than a token to read (descent.rkt's header says how each is read)
;; * ^caret = value   in a ValueSet
(define vs-caret-texts
  (for*/list ([h (in-list value-set-headers)] [c (in-list '("^status" "^extension[0].url"))] [v (in-list value-forms)])
    (string-append h "\n* " c " = " v "\n")))
;; * insert R   in a ValueSet, with parameters too
(define vs-insert-texts
  (for*/list ([h (in-list value-set-headers)] [ref (in-list (append '("" "R" "R S") (map (lambda (p) (string-append "R" p)) parameters)))])
    (string-append h "\n* insert " ref "\n")))
;; the same two in a RuleSet
(define rs-caret-texts
  (for*/list ([c (in-list '("^status" "^extension[0].url"))] [v (in-list value-forms)]) (string-append "RuleSet: R\n* " c " = " v "\n")))
(define rs-insert-texts '("RuleSet: R\n* insert S\n" "RuleSet: Other\n* insert R\n"))
;; a RuleSet's insert of a parameterized RuleSet, without a path and with one
(define rs-param-insert-texts (for/list ([p (in-list parameters)]) (string-append "RuleSet: R\n* insert S" p "\n")))
(define rs-path-param-insert-texts (for/list ([p (in-list parameters)]) (string-append "RuleSet: R\n* name insert S" p "\n")))
;; * #code "display"   in a RuleSet
(define rs-concept-texts
  (for*/list ([c (in-list '("#a" "$sct#123" "#\"a b\""))] [d (in-list '("" " \"d\""))]) (string-append "RuleSet: R\n* " c d "\n")))
;; the rules beside them, which one kind reads
(define rs-codes-texts
  (for*/list ([c (in-list '("#a" "#a #b" "include #a" "#a \"d\" \"e\"" "#a \"\"\"m\"\"\"" "#a from system S" "#a \"d\" from valueset V"
                            "#a ^x = 1" "#a insert S" "#a insert S(x)" "#a #b insert S(x, y)" "-> \"t\"" "x -> \"t\" \"c\" #d"))])
    (string-append "RuleSet: R\n* " c "\n")))
;; several of them in one entity
(define together-texts
  (for*/list ([h (in-list '("RuleSet: R" "ValueSet: V"))]
              [a (in-list '("^x = 1" "insert S" "insert S(a)" "#a \"d\""))]
              [b (in-list '("^y = #c" "insert T" "insert T(a, b)" "#b" "x insert S(a)" "include codes from system S"))])
    (string-append h "\n* " a "\n* " b "\n* " a "\n")))
;; * obeys …   every sequence of up to five of these words after it, where a rule may obey
(define obeys-texts
  (for*/list ([h (in-list '("Profile: P\nParent: Q" "Extension: E" "Logical: L" "Resource: R" "RuleSet: R"))]
              [w (in-list (words '("obeys" "and" "a") 5))])
    (string-append h "\n* obeys" w "\n")))
;; … from valueset A …   every sequence of up to six of these words after it
(define and-system-texts
  (append
   (for/list ([w (in-list (words '("and" "system" "where" "B") 6))]) (string-append "ValueSet: V\n* codes from valueset A" w "\n"))
   (for/list ([w (in-list (words '("and" "system" "B") 5))]) (string-append "RuleSet: R\n* #a from valueset A" w "\n"))
   (for/list ([w (in-list (words '("and" "system" "where" "=" "#c") 4))]) (string-append "ValueSet: V\n* include codes from valueset A and system" w "\n"))))
;; the form the grammar reads two ways: one to ten names before `and system and where and x`, in
;; each kind of entity that holds it — (list names-count text)
(define two-way
  (let ([names '("A" "system" "and" "where" "B" "3" "MS" "x" "y" "z")])
    (for*/list ([h (in-list (append value-set-headers '("RuleSet: R")))] [ie (in-list '("" "include " "exclude "))] [n (in-range 1 11)])
      (list n (string-append h "\n* " ie "codes from valueset " (string-join (take names n) " and ") " and system and where and x\n")))))

;; ---- one token changed, as text --------------------------------------------------------------------
;; one piece of text of each kind of token the rules make (a STAR begins a line)
(define sample-lexemes
  '("Alias:" "Profile:" "Extension:" "Instance:" "Invariant:" "ValueSet:" "CodeSystem:" "RuleSet:" "Mapping:" "Logical:" "Resource:"
    "Parent:" "Id:" "Title:" "Description:" "Expression:" "XPath:" "Severity:" "InstanceOf:" "Usage:" "Source:" "Target:"
    "Context:" "Characteristics:" "(example)" "(preferred)" "(extensible)" "(required)" "(exactly)"
    "?!" "MS" "SU" "TU" "N" "D" "from" "contains" "named" "and" "only" "or" "obeys" "true" "false" "include" "exclude" "codes" "where"
    "valueset" "system" "contentReference" "insert" "Reference(x)" "CodeableReference(x)" "Canonical(x)"
    "\"s\"" "\"\"\"m\"\"\"" "#c" "2020-01-01" "10:00" "3" "0..1" "'mg'" "^x" "/r/" "a" "->" "=" ":" "," "\n* "
    "R" "P(" "[[a]]," "a," "[[b]])" "b)" "\"x\"," "x," "\"x\"" "x" "#a," "#b"))
;; real-tokens : String -> (listof Token) | #f   the text's tokens without spaces and comments (#f:
;; the tokenizer refuses it)
(define (real-tokens s)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (filter (lambda (t) (not (token-struct-skip? t))) (tokenize s))))
;; mutants-of : PRNG String -> (listof String)   the text with one token removed, one doubled, one
;; swapped with the next and one replaced by a piece of another kind (never its first token); none
;; of a text of fewer than two tokens, or one the tokenizer refuses
(define (mutants-of r s)
  (define ts (real-tokens s))
  (cond
    [(or (not ts) (< (length ts) 2)) '()]
    [else
     (define n (length ts))
     (define (start k) (sub1 (token-struct-offset (list-ref ts k))))
     (define (end k) (+ (start k) (token-struct-span (list-ref ts k))))
     (define (lexeme k) (substring s (start k) (end k)))
     (define (at) (add1 (random (sub1 n) r)))
     (list (let ([k (at)]) (string-append (substring s 0 (start k)) (substring s (end k))))
           (let ([k (at)]) (string-append (substring s 0 (end k)) " " (lexeme k) (substring s (end k))))
           (let ([k (at)])
             (if (< (add1 k) n)
                 (string-append (substring s 0 (start k)) (lexeme (add1 k)) (substring s (end k) (start (add1 k))) (lexeme k) (substring s (end (add1 k))))
                 (string-append (substring s 0 (end k)) " " (lexeme k))))
           (let ([k (at)])
             (string-append (substring s 0 (start k)) (list-ref sample-lexemes (random (length sample-lexemes) r)) (substring s (end k)))))]))
;; text-mutants : (listof String) -> (listof String)   the mutants of each text (seeded)
(define (text-mutants texts)
  (define r (seeded 20261207))
  (remove-duplicates (append* (for/list ([s (in-list texts)]) (mutants-of r s)))))

;; ---- character soups ---------------------------------------------------------------------------------
;; the pieces a soup is made of: the characters the token rules tell apart, and words that begin tokens
(define soup-pieces
  (append sample-lexemes
          (list (string (integer->char 160)) "**/" "/**" "\r" "\f" "]]" "[[a]]" "\\)" "or" " or " "#\"a  b\"" "\"a\\|b\"")
          '(" " "\n" "\t" "\r\n" "*" "* " "\n* " "\n  * " "//" "// c\n" "/*" "*/" "/* c */" "\"" "\"\"\"" "'" "#" "^" "/" "\\" "(" ")"
            "[[" "]]" "|" "." ".." "-" "+" "e" "T" "Z" "0" "12" "2020" "x" "é" "{a}" "\\\"" "\\n" "or" "Reference" "Canonical(" "#\"a b\"" "$s#c")))
;; character-soups : Nat -> (listof String)   n short texts of up to twelve pieces (seeded)
(define (character-soups n)
  (define r (seeded 1207))
  (for/list ([k n])
    (apply string-append (for/list ([j (add1 (random 12 r))]) (list-ref soup-pieces (random (length soup-pieces) r))))))

;; ---- every short text ---------------------------------------------------------------------------------
;; all-strings : (listof String) Nat -> (listof String)   every text of one to n pieces, each once
(define (all-strings pieces n)
  (remove-duplicates
   (let loop ([k n])
     (if (zero? k)
         '()
         (let ([shorter (cons "" (loop (sub1 k)))])
           (for*/list ([p (in-list pieces)] [s (in-list (remove-duplicates shorter))]) (string-append p s)))))))

;; one character of each kind the rules tell apart
(define characters
  (list " " "\n" "\r" "\t" (string (integer->char 160)) "*" "/" "\"" "'" "#" "^" "(" ")" "[" "]" "," "\\" ":" "=" "-" ">"
        "." "|" "?" "!" "0" "a" "T" "Z" "+" "$"))
;; fewer, for the texts after a beginning
(define fewer-characters
  (list " " "\n" "\t" "*" "/" "\"" "'" "#" "^" "(" ")" "[" "]" "," "\\" ":" "=" "-" "." "|" "0" "a"))
;; beginnings after which the rules read otherwise: a mode entered, a rule begun, a token half read
(define beginnings
  '("RuleSet: " "RuleSet: R(" "RuleSet: R(a" "RuleSet: R([[" "* insert " "* insert R(" "* insert R([[a" "Context: " "Context: a," "Context: \"a\""
    "Characteristics: " "Characteristics: #a" "Reference(" "Reference(A) or " "Canonical(a" "CodeableReference(" "* x = " "\"" "\"\"\"" "#" "#\"" "a#"
    "'" "/" "/*" "//" "* " "\n" "1" "12:" "2020-01" "0." "(" "^"))
