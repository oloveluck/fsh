#lang racket/base

;;; guide-file-check-test.rkt: `fsh check` reads the guide file too: what sushi-config.yaml says
;;; wrongly is an error at its line; what it leaves out (a folder that has one only for its
;;; canonical) is not.

(require rackunit racket/file (only-in fsh/check check-fsh-project check-report-diagnostics)
         (only-in fhir/diagnostic diagnostic-message diagnostic-loc loc-line))

(define dir (make-temporary-file "fsh-guide-file~a" 'directory))
(define (put! name text) (call-with-output-file (build-path dir name) #:exists 'truncate (lambda (o) (write-string text o))))
(void (put! "p.fsh" "Profile: P\nParent: Patient\n* birthDate 1..1\n"))

(void (put! "sushi-config.yaml" "canonical: http://example.org/x\nfhirVersion: 4.0.1\n"))
(check-equal? (check-report-diagnostics (check-fsh-project dir)) '())

(void (put! "sushi-config.yaml" "id: x\ncanonical: http://example.org/x\nstatus: actve\nfhirVersion: 4.0.1\n"))
(define ds (check-report-diagnostics (check-fsh-project dir)))
(check-equal? (length ds) 1)
(check-regexp-match #rx"status `actve` is not draft, active, retired or unknown [(]did you mean `active`[?][)]" (diagnostic-message (car ds)))
(check-equal? (loc-line (diagnostic-loc (car ds))) 3)
(delete-directory/files dir)
