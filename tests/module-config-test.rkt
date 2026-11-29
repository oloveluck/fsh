#lang racket/base

;;; module-config-test.rkt — a `#lang fsh` module compiles as `raco fsh` does: with the nearest
;;; sushi-config.yaml's canonical and FHIR version, and says a profile's url by name (canonical-of).

(require rackunit racket/file)

(define dir (make-temporary-directory "fsh-module-~a"))
(call-with-output-file (build-path dir "sushi-config.yaml")
  (lambda (o) (void (write-string "id: intake\ncanonical: http://example.org/intake\nfhirVersion: 4.0.1\nname: Intake\nstatus: draft\nversion: 0.1.0\n" o))))
(make-directory (build-path dir "input"))
(define src (build-path dir "input" "intake.fsh"))
(call-with-output-file src
  (lambda (o) (void (write-string "#lang fsh\nProfile: IntakePatient\nParent: Patient\nId: intake-patient\n* birthDate 1..1\n" o))))
(define compiled (dynamic-require src 'compiled))
(define canonical-of (dynamic-require src 'canonical-of))
(define sd (car compiled))
(check-equal? (hash-ref sd 'url) "http://example.org/intake/StructureDefinition/intake-patient")
(check-equal? (hash-ref sd 'fhirVersion) "4.0.1")
(check-equal? (canonical-of "IntakePatient") "http://example.org/intake/StructureDefinition/intake-patient")
(check-equal? (canonical-of "intake-patient") "http://example.org/intake/StructureDefinition/intake-patient")
(check-exn #rx"defines nothing named \"Nope\"" (lambda () (canonical-of "Nope")))
;; a misspelt name: the nearest, as a user error (no stack)
(check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"named \"IntakePatien\" [(]did you mean `IntakePatient`" (exn-message e))))
           (lambda () (canonical-of "IntakePatien")))
(delete-directory/files dir)

;; a configuration with dependencies: the module's packages are the dependencies, then what a
;; project gets (base.rkt `config-packages`). With no packages set by the caller the list ended in
;; #f: the module failed when loaded (a contract violation), and its build said nothing of a
;; misspelt element, because the check that would have could not run.
(define dep-dir (make-temporary-directory "fsh-module-deps-~a"))
(call-with-output-file (build-path dep-dir "sushi-config.yaml")
  (lambda (o) (void (write-string (string-append "id: clinic\ncanonical: http://example.org/clinic\nfhirVersion: 4.0.1\n"
                                                 "name: Clinic\nstatus: draft\nversion: 0.1.0\n"
                                                 "dependencies:\n  hl7.fhir.us.core: 6.1.0\n") o))))
(define (module-text rule)
  (string-append "#lang fsh\nProfile: ClinicPatient\nParent: USCorePatientProfile\nId: clinic-patient\n" rule "\n"))
(define good (build-path dep-dir "good.fsh"))
(call-with-output-file good (lambda (o) (void (write-string (module-text "* birthDate 1..1") o))))
(define clinic (car (dynamic-require good 'compiled)))
(check-equal? (hash-ref clinic 'baseDefinition) "http://hl7.org/fhir/us/core/StructureDefinition/us-core-patient")
(check-equal? (hash-ref clinic 'type) "Patient")
(define bad (build-path dep-dir "bad.fsh"))
(call-with-output-file bad (lambda (o) (void (write-string (module-text "* birthdate 1..1") o))))
(check-exn #rx"`birthdate` is not an element of Patient" (lambda () (dynamic-require bad 'compiled)))
(delete-directory/files dep-dir)
