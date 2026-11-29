#lang racket/base

;;; kept-translation-test.rkt — a `#lang cql` module runs from the translation its build kept.
;;;
;;; 1. The kept route gives what the source route gives: every definition of the four eCQMs over
;;;    their 76 test patients, each library run (a) from its text, translated when run, and (b) from
;;;    the translations the reader keeps — the library's and its includes' — written out and read
;;;    back as a compiled file holds them. Every Outcome (a value, or an error's message) is the same.
;;; 2. A built module: it loads without the parser or the translator, answers what its text means,
;;;    names the files of its includes as dependencies, and is built again when one of them changes.
;;;    It keeps the translation of the library beside it and NOT of FHIRHelpers, which the engine's
;;;    own build translated (cql/bundled) — unless a FHIRHelpers.cql beside it takes its place.
;;; 3. From text: the shipped library a resolver answers comes with its translation, the same
;;;    object each time, so a run from text translates the user's library alone.

(require rackunit racket/file racket/list racket/runtime-path
         (submod fhir/lang/kept testing)
         (only-in cql/run bundled-library directory-resolver library-translation load-runtime-library rlib-value)
         (only-in cql/bundled bundled-elm)
         (only-in cql/elm/ast elm-library-id)
         (only-in cql/parser/parse parse-cql)
         (only-in fhir/result/result ok-value)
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
  (build! main)
  (in-new-namespace
   (lambda ()
     (define evaluate (dynamic-require main 'evaluate))
     (values (evaluate (list patient))
             (declared? "cql/compile.rkt")
             (declared? "cql/parser/parse.rkt")))))

(define-values (answers translator? parser?) (built))
(check-equal? answers (hash "Female" #t "Adult" #t))
(check-false translator? "a built module loads without the translator")
(check-false parser? "a built module loads without the parser")
;; the Patient define a context adds is not one of the library's own
(check-false (hash-has-key? answers "Patient"))

;; its dependencies: the included file beside it and the shipped FHIRHelpers (its own translation
;; was typed by FHIRHelpers' definitions)
(define externals (external-dependencies main))
(define (names-file? name) (for/or ([e (in-list externals)]) (regexp-match? (regexp-quote name) e)))
(check-true (names-file? "Helper.cql") (format "~s" externals))
(check-true (names-file? "FHIRHelpers.cql") (format "~s" externals))

;; what it keeps: Helper's translation, not FHIRHelpers' (the engine holds that one)
(define main-library (ok-value (parse-cql (cadr (regexp-match #rx"^#lang cql\n(.*)$" (file->string main))))))
(define (kept-names) (let-values ([(includeds _files) (library-translation main-library dir)]) (map car includeds)))
(check-equal? (kept-names) '("Helper"))

;; an included file changes: the module is built again, and answers by the new text
(write! helper (helper-text 21))
(file-or-directory-modify-seconds helper (+ (current-seconds) 5))
(define-values (answers* _t _p) (built))
(check-equal? answers* (hash "Female" #t "Adult" #f))

;; a FHIRHelpers.cql beside the module takes the shipped one's place: it is what the module keeps
;; and runs (this one's ToString answers 'x' for everything, so no patient is 'female')
(define own-helpers (build-path dir "FHIRHelpers.cql"))
(write! own-helpers (string-append "library FHIRHelpers version '4.0.1'\nusing FHIR version '4.0.1'\n"
                                   "define function ToString(value FHIR.AdministrativeGender): 'x'\n"))
(file-or-directory-modify-seconds main (+ (current-seconds) 10))
(define-values (answers** _t* _p*) (built))
(check-equal? answers** (hash "Female" #f "Adult" #f))
(check-equal? (sort (kept-names) string<?) '("FHIRHelpers" "Helper"))
(delete-file own-helpers)

;; ---- 3. from text: a shipped library comes translated -------------------------------------------
(define shipped (bundled-library "FHIRHelpers" "4.0.1"))
(check-eq? shipped (bundled-library 'FHIRHelpers "4.0.1"))
(check-eq? shipped ((directory-resolver dir) 'FHIRHelpers "4.0.1") "a resolver answers the engine's own object")
;; the runtime library a run from text links for it runs the translation the engine's build kept
(define from-text-library
  (load-runtime-library (ok-value (parse-cql "library T\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\ndefine X: 1"))
                        #:resolver bundled-library))
(check-equal? (rlib-value from-text-library "X") 1)
(check-equal? (elm-library-id (bundled-elm "FHIRHelpers" "4.0.1")) "FHIRHelpers")

(delete-directory/files dir)
