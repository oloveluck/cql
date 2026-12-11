#lang racket/base

;;; bundled.rkt — the libraries the engine ships (libraries/: FHIRHelpers), translated when the
;;; ENGINE is built.
;;;
;;; libraries/*.cql are the only source: nothing translated is stored beside them. Building this
;;; module parses and translates each file named below and keeps both forms in the engine's own
;;; compiled code, so a process that runs CQL neither parses nor translates FHIRHelpers (about
;;; 21 ms each time, against under 2 ms to read the kept forms back). It is fhir/lang/kept's rule
;;; applied to the engine's own libraries:
;;;   - the parser and the translator are loaded only while this module is built (`dynamic-require`
;;;     inside the macro), never by a program that loads it;
;;;   - `raco make` builds it again when a .cql file changes (registered below) or the parser or
;;;     the translator does (the compilation manager records what a build loaded);
;;;   - each library's forms are bytes (racket/fasl) read back the first time one is asked for.
;;; A library that does not parse, or a definition of it that does not translate, fails the build.
;;;
;;; To ship another library: put its .cql in libraries/ (verbatim, with its source in SOURCE.txt)
;;; and name it in `shipped` below.
;;;
;;; A file is named <Name>.cql or <Name>-<version>.cql. An include of (name, version) is answered by
;;; <Name>-<version>.cql when it is shipped, else by <Name>.cql: FHIRHelpers '4.4.000' has its own
;;; file, any other version of FHIRHelpers gets FHIRHelpers.cql (4.0.1).

(require (for-syntax racket/base racket/file racket/fasl compiler/cm-accomplice)
         racket/contract racket/fasl racket/promise racket/runtime-path
         (only-in "parser/ast.rkt" cql-library?)
         (only-in "elm/ast.rkt" elm-library?)
         (only-in "interp.rkt" register-native-provider!)
         (only-in "native/fhirhelpers.rkt" fhirhelpers-natives))

(provide
 (contract-out
  ;; bundled-library : name version|#f -> cql-library|#f   the shipped library an include of
  ;; (name, version) means, as parsed when the engine was built: the same object each time
  [bundled-library (-> string? (or/c string? #f) (or/c cql-library? #f))]
  ;; bundled-elm : name version|#f -> elm-library|#f   its translation, the same object each time
  [bundled-elm     (-> string? (or/c string? #f) (or/c elm-library? #f))]
  ;; bundled-file : name version|#f -> path|#f   the source file it was built from
  [bundled-file    (-> string? (or/c string? #f) (or/c path? #f))]))

;; (translated-libraries "<file>.cql" …) -> ((stem ast-bytes elm-bytes) …)
;; each named file of libraries/ parsed and translated NOW, while this module is compiled
(define-syntax (translated-libraries stx)
  (define-values (here _name _dir?) (split-path (syntax-source stx)))
  (define parse-cql (dynamic-require 'cql/parser/parse 'parse-cql))
  (define translate (dynamic-require 'cql/compile 'compile-library/partial))
  (define resolver (dynamic-require 'cql/resolver 'current-library-resolver))
  (define ok? (dynamic-require 'fhir/result/result 'ok?))
  (define ok-value (dynamic-require 'fhir/result/result 'ok-value))
  (define names (map syntax-e (cdr (syntax->list stx))))
  (define (stem name) (regexp-replace #rx"[.]cql$" name ""))
  ;; parsed : file name -> cql-library   (a file that does not parse fails the build)
  (define parsed
    (let ([memo (make-hash)])
      (lambda (name)
        (hash-ref! memo name
                   (lambda ()
                     (define file (path->complete-path (build-path here "libraries" name)))
                     (register-external-file file)
                     (define r (parse-cql (file->string file)))
                     (unless (ok? r) (raise-syntax-error 'bundled (format "libraries/~a does not parse" name) stx))
                     (ok-value r))))))
  ;; an include among the shipped libraries resolves as it does when the engine runs
  (define (shipped name version)
    (define wanted (list (and version (format "~a-~a.cql" name version)) (format "~a.cql" name)))
    (for/first ([w (in-list wanted)] #:when (and w (member w names))) (parsed w)))
  (define kept
    (for/list ([name (in-list names)])
      (define ast (parsed name))
      (define-values (elm errors)
        (parameterize ([resolver shipped]) (translate ast)))
      (unless (and elm (null? errors))
        (raise-syntax-error 'bundled (format "libraries/~a does not translate: ~a" name errors) stx))
      (list (stem name) (s-exp->fasl ast) (s-exp->fasl elm))))
  (datum->syntax stx (list 'quote kept)))

;; A Forms is (forms ast elm): promises of the two forms of one shipped library, the parsed
;; library and its translation
(struct forms (ast elm))

;; the shipped libraries, by file stem ("FHIRHelpers", "FHIRHelpers-4.4.000")
(define shipped
  (for/hash ([k (in-list (translated-libraries "FHIRHelpers.cql" "FHIRHelpers-4.4.000.cql"
                                               "FHIRHelpers-5.0.0.cql" "FHIRHelpers-6.0.0-ballot4.cql"))])
    (values (car k) (forms (delay (fasl->s-exp (cadr k))) (delay (fasl->s-exp (caddr k)))))))

;; stem-of : name version|#f -> string|#f   the stem of the file that answers the include
(define (stem-of name version)
  (define versioned (and version (format "~a-~a" name version)))
  (cond [(and versioned (hash-has-key? shipped versioned)) versioned]
        [(hash-has-key? shipped name) name]
        [else #f]))

(define (bundled-library name version)
  (define stem (stem-of name version))
  (and stem (force (forms-ast (hash-ref shipped stem)))))
(define (bundled-elm name version)
  (define stem (stem-of name version))
  (and stem (force (forms-elm (hash-ref shipped stem)))))

;; The shipped libraries' definitions are the references the engine's natives answer for
;; (native/fhirhelpers.rkt; interp.rkt, "native functions"): a library whose function is equal to
;; one of them, and calls only such functions of its own, is answered without interpreting its CQL.
;; Read when a native is first looked for.
(register-native-provider!
 (lambda () (for*/list ([f (in-hash-values shipped)] [r (in-list (fhirhelpers-natives (force (forms-elm f))))]) r)))

(define-runtime-path libraries "libraries")
(define (bundled-file name version)
  (define stem (stem-of name version))
  (and stem (build-path libraries (string-append stem ".cql"))))

(module+ test
  (require rackunit racket/file
           (only-in "parser/parse.rkt" parse-cql)
           (only-in "compile.rkt" compile-library/partial)
           (only-in "parser/ast.rkt" cql-library-version)
           (only-in "elm/ast.rkt" elm-library-version elm-library-statements)
           (only-in fhir/result/result ok-value))
  ;; which file answers which include
  (check-equal? (stem-of "FHIRHelpers" "4.0.1") "FHIRHelpers")
  (check-equal? (stem-of "FHIRHelpers" #f) "FHIRHelpers")
  (check-equal? (stem-of "FHIRHelpers" "4.4.000") "FHIRHelpers-4.4.000")
  (check-false (stem-of "Nothing" "1"))
  (check-false (bundled-library "Nothing" "1"))
  (check-false (bundled-elm "Nothing" #f))
  (check-equal? (cql-library-version (bundled-library "FHIRHelpers" "4.0.1")) "4.0.1")
  (check-equal? (elm-library-version (bundled-elm "FHIRHelpers" "4.4.000")) "4.4.000")
  ;; the same objects each time: what is remembered of a library is remembered by the object
  (check-eq? (bundled-library "FHIRHelpers" "4.0.1") (bundled-library "FHIRHelpers" "3.0.0"))
  (check-eq? (bundled-elm "FHIRHelpers" "4.4.000") (bundled-elm "FHIRHelpers" "4.4.000"))
  ;; THE LAW: what was kept when the engine was built is what its source parses and translates to
  ;; now, for every shipped file — and every .cql file of libraries/ is shipped
  (define files (for/list ([f (in-list (directory-list libraries))] #:when (regexp-match? #rx"[.]cql$" (path->string f)))
                  (regexp-replace #rx"[.]cql$" (path->string f) "")))
  (check-equal? (sort files string<?) (sort (hash-keys shipped) string<?))
  (for ([(stem b) (in-hash shipped)])
    (define ast (ok-value (parse-cql (file->string (build-path libraries (string-append stem ".cql"))))))
    (define-values (elm errors) (compile-library/partial ast))
    (check-equal? errors '() stem)
    (check-equal? (force (forms-ast b)) ast stem)
    (check-equal? (force (forms-elm b)) elm stem)
    (check-true (> (length (elm-library-statements elm)) 50) stem)))
