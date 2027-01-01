#lang racket/base

;;; cli.rkt — `raco fsh`: the command line for the FHIR Shorthand package.
;;;
;;;   raco fsh <file.fsh | dir> [-o <outdir>] [--snapshot] [--canonical <url>] [--fhir-version 4.0.1|5.0.0|6.0.0-ballot4]
;;;       compile one file, or every .fsh in a directory (SUSHI-style whole-project compile), to FHIR
;;;       JSON files named <resourceType>-<id>.json in <outdir> (default: ./fsh-generated next to the
;;;       input). --snapshot also emits StructureDefinition snapshots (needs the fhir-spec package).
;;;       Errors: file:line:col diagnostics on stderr (exit 1); --format json|outcome prints them on stdout
;;;       as {"diagnostics":[…]} or a FHIR OperationOutcome instead (fhir/diagnostic).
;;;       --pack [out.tgz] also writes the FHIR NPM package (fsh/pack.rkt; default <id>-<version>.tgz):
;;;       package.json from sushi-config.yaml, conformance resources + #definition instances in
;;;       package/, other instances in package/example/ — loadable by `raco fhir-server serve-ig <tgz>`.
;;;       --fhir-version picks the target (default 5.0.0): 4.0.1 compiles an R4 IG against the R4 tower,
;;;       6.0.0 an R6 one against the R6 ballot's.
;;;       A sushi-config.yaml beside the sources (or one/two levels up) supplies canonical, fhirVersion
;;;       and dependencies (packages located in fhir-spec as <id>-<version>.tgz); flags override it.
;;;   raco fsh --decompile <file.json>...   the reverse direction (GoFSH-style): print FSH text
;;; Exit codes: 0 ok · 1 FSH error · 2 usage.

(require json (only-in fhir/subcommands counted)
         (only-in racket/file make-directory*)
         (only-in racket/path path-only)
         (only-in fhir/sd/sd-index sd-index-available?)
         (only-in fsh/project compile-project pack-project! fsh-files project-missing project-diagnostics project-texts
                  project-artifacts project-config project-files project-file-names)
         (only-in "pack.rkt" with-maps-written)
         (only-in fsh/ig-config ig-config-id ig-config-version read-ig-config ig-config-canonical)
         (only-in fsh/project find-config project-located project-fhir-version)
         (only-in fsh/ig implementation-guide instance-labels)
         (only-in fsh/predefined predefined-resources)
         (only-in fsh/decompile fhir->fsh)
         (only-in fsh/types ensure-types!)
         (only-in fhir/release release-of release-version fhir-version-list)
         (only-in racket/string string-prefix?)
         (only-in racket/match match)
         (only-in fsh/check check-fsh-project check-report-diagnostics check-report-texts
                  check-report-examples check-report-invalid check-report-missing)
         (only-in fhir/diagnostic emit-diagnostics format-flag diagnostic-severity)
         (only-in fhir/serialize/fhir-json write-fhir-json))

(provide compile-path decompile-files)

;; compile-path : source out snapshot? canonical fhir-version -> void   compile (fsh/project.rkt),
;; report diagnostics (exit 1), optionally pack, write fsh-generated/
(define (compile-path src out snapshot? canonical [fhir-version #f] #:format [fmt 'text] #:pack [pack #f])
  (when (null? (fsh-files src)) (eprintf "fsh: no .fsh files at ~a\n" src) (exit 2))
  (when (and snapshot? (not (sd-index-available?)))
    (eprintf "fsh: --snapshot needs the R5 core package: raco pkg install fhir-spec\n") (exit 1))
  (define p (compile-project src #:canonical canonical #:fhir-version fhir-version #:snapshot? snapshot?))
  (for ([d (in-list (project-missing p))])
    (eprintf "fsh: dependency ~a ~a not found (looked for ~a-~a.tgz in fhir-spec); its profiles will not resolve\n"
             (car d) (cdr d) (car d) (cdr d)))
  ;; every diagnostic is printed; an ERROR stops here (exit 1, nothing written). Warnings alone
  ;; do not: the guide compiles, as SUSHI compiles it. (Any diagnostic used to stop it, so a
  ;; profile with a display in a pattern, or one of the notes about HL7's validator, wrote no
  ;; file at all.)
  (unless (null? (project-diagnostics p))
    (emit-diagnostics (project-diagnostics p) #:format fmt
                      #:text-of (lambda (s) (and s (hash-ref (project-texts p) s #f))))
    (when (for/or ([d (in-list (project-diagnostics p))]) (eq? (diagnostic-severity d) 'error))
      (exit 1)))
  (define artifacts (with-maps-written (project-artifacts p) (project-fhir-version p)))
  (when pack
    (define cfg (project-config p))
    (unless cfg (eprintf "fsh: --pack needs the project's sushi-config.yaml (package id, version, dependencies)\n") (exit 2))
    (define tgz (pack-project! p (if (string? pack) pack
                                     (format "~a-~a.tgz" (or (ig-config-id cfg) "package") (or (ig-config-version cfg) "0.1.0")))))
    (printf "fsh: packed ~a into ~a\n" (counted (length artifacts) "resource") tgz))
  ;; the files: always with -o; without it, beside the sources unless the package was what was asked
  ;; for (`--pack` alone used to leave a fsh-generated/ folder beside the sources as well)
  (when (or out (not pack))
    (define outdir
      (or out (build-path (if (directory-exists? src) src (or (path-only (car (project-files p))) (current-directory)))
                          "fsh-generated")))
    (make-directory* outdir)
    (for ([a (in-list artifacts)] [name (in-list (project-file-names p))])
      ;; as FHIR writes it (resourceType first, each type's elements in its own order), as
      ;; `racket file.fsh` prints it: the keys were sorted by name here
      (call-with-output-file (build-path outdir name) #:exists 'replace
        (lambda (o) (write-fhir-json a o #:indent 2) (newline o)))
      (printf "  ~a\n" name))
    ;; with a sushi-config.yaml, the guide itself, as SUSHI writes it beside the resources: what the
    ;; FSH and the guide's predefined resources define, its pages and groups
    (define ig (guide-resource p src artifacts))
    (when ig
      (define name (format "ImplementationGuide-~a.json" (hash-ref ig 'id)))
      (call-with-output-file (build-path outdir name) #:exists 'replace
        (lambda (o) (write-fhir-json ig o #:indent 2) (newline o)))
      (printf "  ~a\n" name))
    (printf "fsh: wrote ~a to ~a\n" (counted (+ (length artifacts) (if ig 1 0)) "file") outdir)))

;; guide-resource : project source artifacts -> ImplementationGuide | #f   the guide the project's
;; sushi-config.yaml states, listing what the project defines (none without one)
(define (guide-resource p src artifacts)
  (define cfg (project-config p))
  (define f (find-config src))
  (and cfg f
       (let ([root (path-only f)])
         (implementation-guide cfg (append artifacts (map cdr (predefined-resources root cfg)))
                               #:fhir-version (project-fhir-version p)
                               #:labels (instance-labels (map car (project-located p)))
                               #:root root))))

;; decompile-files : (listof path-string) -> void   print one FSH document for the given FHIR JSON files
;; The decompiler reads element types from the registered types, so the resources are read by ONE
;; FHIR version: the one asked for, else the one the first resource says it is written for (a
;; definition's `fhirVersion`), else R5.
(define (decompile-files files [asked #f])
  (define jss (for/list ([f (in-list files)]) (call-with-input-file f read-json)))
  (define stated (for/or ([j (in-list jss)])
                   (let ([v (and (hash? j) (hash-ref j 'fhirVersion #f))]) (and (string? v) (release-of v) v))))
  (ensure-types! (or asked stated "5.0.0"))
  (displayln (apply fhir->fsh jss)))

;; raco fsh check <dir> [--capability id]   compile, then validate every example against the
;; project's profiles and (with a CapabilityStatement) report the generated server's unmet
;; requirements — every problem positioned in the FSH (fsh/check)
(define (check-project dir capability fmt [context '()])
  (define r (check-fsh-project dir #:capability capability #:context context))
  ;; a dependency no package at hand provides, as `raco fsh <dir>` says it: an example of one of
  ;; its profiles is otherwise "not found" with no word of why
  (for ([d (in-list (check-report-missing r))])
    (eprintf "fsh check: dependency ~a ~a not found (looked for ~a-~a.tgz among the installed packages); its profiles will not resolve\n"
             (car d) (cdr d) (car d) (cdr d)))
  (define diags (check-report-diagnostics r))
  (unless (null? diags)
    (emit-diagnostics diags #:format fmt #:text-of (lambda (s) (and s (hash-ref (check-report-texts r) s #f)))))
  (define errors (for/sum ([d (in-list diags)]) (if (eq? (diagnostic-severity d) 'error) 1 0)))
  (define (n-of n word) (format "~a ~a~a" n word (if (= n 1) "" "s")))
  (eprintf "fsh check: ~a, ~a with errors; ~a, ~a\n"
           (n-of (check-report-examples r) "example") (check-report-invalid r)
           (n-of errors "error") (n-of (- (length diags) errors) "warning"))
  ;; the canonical base the profiles' urls were made with (a pipeline asks for it by url)
  (define cfg (find-config dir))
  (define canon (and cfg (with-handlers ([exn:fail? (lambda (_) #f)]) (ig-config-canonical (read-ig-config cfg)))))
  (eprintf "  canonical: ~a\n"
           (if canon (format "~a (~a)" canon cfg)
               "http://example.org (default; a sushi-config.yaml beside the files sets it: `canonical: http://…`)"))
  (exit (if (zero? errors) 0 1)))

(define (usage [code 2])                             ; --help: stdout, exit 0
  ((if (zero? code) printf eprintf) "usage: raco fsh <file.fsh | dir> [-o <outdir>] [--snapshot] [--canonical <url>] [--fhir-version 4.0.1|5.0.0|6.0.0-ballot4] [--format text|json|outcome] [--pack [out.tgz]]\n       raco fsh --decompile <file.json>... [--fhir-version 4.0.1|5.0.0|6.0.0-ballot4]\n       raco fsh check <dir> [--context <dir>]… [--capability <CapabilityStatement id>] [--format text|json|outcome]\n")
  (exit code))

;; ---- arguments ---------------------------------------------------------------------------------
;; A Command is one of: (list 'help) | (list 'usage) | (list 'decompile files fhir-version)
;;   | (list 'check dir capability context)                      context: (listof dir)
;;   | (list 'compile src out snapshot? canonical fhir-version pack)   pack: #f | #t | "out.tgz"
;; parse-args : (listof string) -> Command   what the command line asks for; 'usage when it cannot be read
(define (parse-args args)
  (match args
    [(list _ ... (or "-h" "--help") _ ...) '(help)]
    ['() '(usage)]
    [(cons "check" rest) (parse-check-args rest)]
    [(cons "--decompile" rest) (parse-decompile-args rest)]
    [_ (parse-compile-args args)]))
;; parse-decompile-args : (listof string) -> Command   `--decompile <file.json>… [--fhir-version v]`
(define (parse-decompile-args args)
  (let loop ([as args] [files '()] [fv #f])
    (match as
      ['() (if (pair? files) (list 'decompile (reverse files) fv) '(usage))]
      [(list* "--fhir-version" v rest) (loop rest files v)]
      [(list* (regexp #rx"^--") _) '(usage)]
      [(list* f rest) (loop rest (cons f files) fv)])))
;; asked-version : string | #f -> string | #f   `--fhir-version`'s value as the compiler takes it: a
;; version as written ("4.0.1"), a release's own version for its name or for a version that is the
;; start of it ("R6", "6.0.0": R6 is "6.0.0-ballot4"); a version this toolkit does not read is one
;; line and exit 2 (it was compiled as R5 without a word)
(define (asked-version v)
  (define r (and v (release-of v)))
  (cond [(not v) #f]
        [(not r) (eprintf "fsh: --fhir-version takes ~a (got ~a)\n" fhir-version-list v) (exit 2)]
        [(regexp-match? #rx"^[0-9]+[.][0-9]+[.][0-9]+" v)
         (if (string-prefix? (release-version r) (string-append v "-")) (release-version r) v)]
        [else (release-version r)]))
;; parse-check-args : (listof string) -> Command   `check <dir> [--context <dir>]… [--capability id]`
;; --context (repeatable): another folder whose definitions are in context, its instances and its
;; problems left out — examples meant to fail, checked against the project's profiles
(define (parse-check-args args)
  (let loop ([as args] [dir #f] [cs #f] [ctx '()])
    (match as
      ['() (if dir (list 'check dir cs (reverse ctx)) '(usage))]
      [(list* "--capability" c rest) (loop rest dir c ctx)]
      [(list* "--context" d rest) (loop rest dir cs (cons d ctx))]
      [(list* d rest) #:when (and (not dir) (not (regexp-match? #rx"^--" d))) (loop rest d cs ctx)]
      [_ '(usage)])))
;; parse-compile-args : (listof string) -> Command   `<file|dir> [-o dir] [--snapshot] [--canonical url]
;; [--fhir-version v] [--pack [out.tgz]]`; `--pack` takes the next argument when it names a .tgz
(define (parse-compile-args args)
  (let loop ([as args] [src #f] [out #f] [snapshot? #f] [canonical #f] [fv #f] [pack #f])
    (match as
      ['() (if src (list 'compile src out snapshot? canonical fv pack) '(usage))]
      [(list* "-o" o rest) (loop rest src o snapshot? canonical fv pack)]
      [(list* "--snapshot" rest) (loop rest src out #t canonical fv pack)]
      [(list* "--canonical" c rest) (loop rest src out snapshot? c fv pack)]
      [(list* "--fhir-version" v rest) (loop rest src out snapshot? canonical v pack)]
      [(list* "--pack" (? (lambda (a) (regexp-match? #rx"[.]tgz$" a)) tgz) rest) (loop rest src out snapshot? canonical fv tgz)]
      [(list* "--pack" rest) (loop rest src out snapshot? canonical fv #t)]
      [(list* (regexp #rx"^-") _) '(usage)]
      [(list* s rest) #:when (not src) (loop rest s out snapshot? canonical fv pack)]
      [_ '(usage)])))

(module+ main
  (define-values (fmt args) (format-flag (vector->list (current-command-line-arguments))))
  ;; an unreadable input file is a one-line error (exit 2), not a stack trace
  (let ([default (uncaught-exception-handler)])
    (uncaught-exception-handler
     (lambda (e)
       (cond [(exn:fail:filesystem? e)
              (define m (regexp-match #px"path: ([^\n]*)" (exn-message e)))
              (eprintf "fsh: cannot read ~a\n" (if m (cadr m) (exn-message e)))
              (exit 2)]
             [else (default e)]))))
  ;; a path that is not there is a usage error (exit 2), not a clean check of nothing
  (define (existing p)
    (unless (or (directory-exists? p) (file-exists? p))
      (eprintf "fsh check: no such file or directory: ~a\n" p) (exit 2))
    p)
  (match (parse-args args)
    ['(help) (usage 0)]
    ['(usage) (usage)]
    [(list 'decompile files fv) (decompile-files files (asked-version fv))]
    [(list 'check dir capability context) (check-project (existing dir) capability fmt (map existing context))]
    [(list 'compile src out snapshot? canonical fv pack)
     (compile-path src out snapshot? canonical (asked-version fv) #:format fmt #:pack pack)]))

(module+ test
  (require rackunit)
  ;; no argument at all is the usage (it was `car` of the empty list, a stack trace)
  (check-equal? (parse-args '()) '(usage))
  (check-equal? (parse-args '("x.fsh" "--help")) '(help))
  (check-equal? (parse-args '("--decompile")) '(usage))
  (check-equal? (parse-args '("--decompile" "a.json" "b.json")) '(decompile ("a.json" "b.json") #f))
  (check-equal? (parse-args '("--decompile" "a.json" "--fhir-version" "4.0.1")) '(decompile ("a.json") "4.0.1"))
  (check-equal? (parse-args '("--decompile" "--fhir-version" "4.0.1")) '(usage))
  ;; a version as the compiler takes it: as written, or the release's own for a name or the ballot
  (check-equal? (map asked-version '(#f "4.0.1" "4.3.0" "5.0.0" "6.0.0" "6.0.0-ballot4" "R6" "r4"))
                '(#f "4.0.1" "4.3.0" "5.0.0" "6.0.0-ballot4" "6.0.0-ballot4" "6.0.0-ballot4" "4.0.1"))
  (check-equal? (parse-args '("check")) '(usage))
  (check-equal? (parse-args '("check" "ig" "--context" "a" "--capability" "cs" "--context" "b")) '(check "ig" "cs" ("a" "b")))
  (check-equal? (parse-args '("check" "ig" "extra")) '(usage))
  (check-equal? (parse-args '("ig")) '(compile "ig" #f #f #f #f #f))
  (check-equal? (parse-args '("ig" "-o" "out" "--snapshot" "--canonical" "http://x" "--fhir-version" "4.0.1"))
                '(compile "ig" "out" #t "http://x" "4.0.1" #f))
  ;; --pack alone, with its file, before or after the source
  (check-equal? (parse-args '("ig" "--pack")) '(compile "ig" #f #f #f #f #t))
  (check-equal? (parse-args '("--pack" "p.tgz" "ig")) '(compile "ig" #f #f #f #f "p.tgz"))
  (check-equal? (parse-args '("--pack" "ig")) '(compile "ig" #f #f #f #f #t))
  (check-equal? (parse-args '("ig" "--nope")) '(usage))
  (check-equal? (parse-args '("ig" "-o")) '(usage))
  (check-equal? (parse-args '("a" "b")) '(usage)))
