#lang racket/base

;;; kept-translation-test.rkt — a `#lang cql` module runs from the translation its build kept.
;;;
;;; 1. The kept route gives what the source route gives: every definition of the four eCQMs over
;;;    their 76 test patients, each library run (a) from its text, translated when run, and (b) from
;;;    the translations the reader keeps — the library's and its includes' — written out and read
;;;    back as a compiled file holds them. Every Outcome (a value, or an error's message) is the same.
;;; 2. A built module: it loads without the parser or the translator, answers what its text means,
;;;    names the files of its includes as dependencies, and is built again when one of them changes.

(require rackunit racket/file racket/list racket/runtime-path compiler/cm
         "measure-harness.rkt")

;; ---- 1. the corpus, both routes ----------------------------------------------------------------
(define-runtime-path ecqm "vendor/ecqm")
(define from-text (measure-corpus-definitions ecqm))
(define from-kept (measure-corpus-definitions ecqm #:kept? #t))
(check-equal? (length from-text) 76)
(define rows
  (for*/list ([t (in-list from-text)] [k (in-value (assoc (car t) from-kept))] [(d o) (in-hash (cdr t))])
    (list (format "~a: ~a" (car t) d) o (and k (hash-ref (cdr k) d #f)))))
(define differing (filter (lambda (r) (not (equal? (cadr r) (caddr r)))) rows))
(printf "kept translations: ~a definitions over ~a patients, ~a differ from the source route\n"
        (length rows) (length from-text) (length differing))
(for ([r (in-list (take differing (min 5 (length differing))))])
  (printf "  ~a\n    text: ~s\n    kept: ~s\n" (car r) (cadr r) (caddr r)))
(check-equal? (length differing) 0)
;; not vacuous: definitions evaluate to values, not only errors
(check-true (> (count (lambda (r) (eq? 'value (car (cadr r)))) rows) 1000))

;; ---- 2. a built module -------------------------------------------------------------------------
(define dir (make-temporary-directory "cql-kept-~a"))
(define main (build-path dir "Main.cql"))
(define helper (build-path dir "Helper.cql"))
(define (write! file text) (call-with-output-file file #:exists 'truncate (lambda (o) (void (write-string text o)))))
(define (helper-text limit)
  (format "library Helper version '1'\nusing FHIR version '4.0.1'\ndefine function \"Old Enough\"(age Integer): age >= ~a\n" limit))
(write! helper (helper-text 18))
(write! main (string-append "#lang cql\nlibrary Main version '1'\nusing FHIR version '4.0.1'\n"
                            "include FHIRHelpers version '4.0.1'\ninclude Helper version '1' called H\n"
                            "context Patient\n"
                            "define \"Female\": Patient.gender = 'female'\n"
                            "define \"Adult\": H.\"Old Enough\"(AgeInYearsAt(@2025-07-01))\n"))
(define patient (hasheq 'resourceType "Patient" 'id "p" 'gender "female" 'birthDate "2005-01-01"))

;; built : -> (values answers translator-loaded? parser-loaded?)   the module built if it needs to
;; be (as `raco make` decides), then loaded in a namespace of its own
(define (built)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (managed-compile-zo main))
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define evaluate (dynamic-require main 'evaluate))
    (values (evaluate (list patient))
            (module-declared? '(lib "cql/compile.rkt") #f)
            (module-declared? '(lib "cql/parser/parse.rkt") #f))))

(define-values (answers translator? parser?) (built))
(check-equal? answers (hash "Female" #t "Adult" #t))
(check-false translator? "a built module loads without the translator")
(check-false parser? "a built module loads without the parser")
;; the Patient define a context adds is not one of the library's own
(check-false (hash-has-key? answers "Patient"))

;; its dependencies: the included file beside it and the bundled FHIRHelpers
(define dep (call-with-input-file (build-path dir "compiled" "Main_cql.dep") read))
(define externals (for/list ([d (in-list (cdddr dep))] #:when (and (pair? d) (eq? (car d) 'ext))) (cdr d)))
;; (a file under a collection is recorded by its collection: (collects #"cql" #"libraries" …))
(define (names-file? name) (for/or ([e (in-list externals)]) (regexp-match? (regexp-quote name) (format "~s" e))))
(check-true (names-file? "Helper.cql") (format "~s" externals))
(check-true (names-file? "FHIRHelpers.cql") (format "~s" externals))

;; an included file changes: the module is built again, and answers by the new text
(write! helper (helper-text 21))
(file-or-directory-modify-seconds helper (+ (current-seconds) 5))
(define-values (answers* _t _p) (built))
(check-equal? answers* (hash "Female" #t "Adult" #f))

(delete-directory/files dir)
