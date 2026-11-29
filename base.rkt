#lang racket/base

;;; base.rkt — the module language for #lang cql.
;;;
;;; The reader (lang/reader.rkt) parses a CQL source file into one library AST, translates it and
;;; the libraries it includes (<Name>.cql beside the file; a library the engine ships, FHIRHelpers,
;;; is translated by the engine's own build: cql/bundled), and emits a single
;;; (cql-library-form <ast> <text> <elm> <included translations> <files>) form here.
;;; This custom #%module-begin KEEPS the translations in the module and provides:
;;;   library  the CQL AST          elm  the ELM AST          elm-json  the canonical ELM JSON
;;; So a built module runs from what its build translated: loading it parses and translates nothing
;;; (the parser and the translator are not loaded), and `raco make` builds it again when the file,
;;; an included file or the translator changes (the files are registered as its dependencies).
;;; It is the family's rule for module languages, stated in fhir/lang/kept.
;;;   (evaluate resources #:parameters h #:valuesets vss #:now t #:define name)   the library over
;;;            FHIR resources (a patient's data, the Patient among them): define-name -> value, or the
;;;            one define's value — how other modules (and the other FHIR languages') use a CQL
;;;            library. `#:now` fixes Now()/Today() (a DateTime string) so a run is repeatable.
;;;   (results)  every define evaluated with no data (for libraries without retrieves)
;;;   resource  the library as a FHIR Library (cql/library), registered with fhir/registry when the
;;;            module is instantiated — the module system as the FHIR registry — so a Measure or an
;;;            `include` finds it by url or name without a data source
;;; Nothing else runs when the module is required. Run the file to print the ELM JSON.

(require (for-syntax racket/base syntax/parse compiler/cm-accomplice
                     (only-in cql/parser/ast cql-library? cql-library-defs cql-def? cql-def-name)
                     (only-in cql/elm/ast elm-library?))
         (only-in cql/elm/json elm->json-string)
         (only-in cql/interp run-library)
         (only-in cql/run evaluate-translated)
         (only-in fhir/lang/kept define-forced define-reader-form)
         (only-in fhir/registry register-resources!)
         (only-in cql/library library-resource)
         (only-in cql/error cql-error-string cql-error? cql-error-diagnostic)
         (only-in fhir/diagnostic raise-diagnostic)
         (only-in fhir/suggest did-you-mean)
         (only-in cql/value current-evaluation-time))

(provide (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [cql-module-begin #%module-begin])
         cql-library-form)

;; (cql-library-form ast text elm includeds files): the body of a module, as the reader writes it
(define-reader-form cql-library-form "cql")

;; the module body the reader produces: one cql-library-form (an empty file is an empty library).
;; names: the library's own defines, in order (what `evaluate` answers); files: complete paths
(begin-for-syntax
  (define-syntax-class library-form
    #:description "a (cql-library-form <library> <source-text> <elm> <included> <files>) form, as the #lang cql reader writes it"
    (pattern ((~datum cql-library-form) ast text:str elm ((name:str version elm*) ...) (file:str ...))
             #:fail-unless (cql-library? (syntax->datum #'ast)) "not a CQL library AST"
             #:fail-unless (elm-library? (syntax->datum #'elm)) "not a translated library"
             #:fail-unless (andmap elm-library? (syntax->datum #'(elm* ...))) "not a translated library"
             #:with (define-name ...) (for/list ([d (in-list (cql-library-defs (syntax->datum #'ast)))] #:when (cql-def? d))
                                        (format "~a" (cql-def-name d)))
             #:attr files (map syntax-e (syntax->list #'(file ...))))))

;; define-value : (hash name value) name -> value   one define's value; a name the library does not
;; define is an error naming the nearest (a bare hash-ref error said nothing about the library)
(define (define-value all name)
  (hash-ref all name
            (lambda () (raise (exn:fail (format "cql: the library defines no `~a`~a" name (did-you-mean name (hash-keys all)))
                                        (current-continuation-marks))))))

;; as-exn : thunk -> value   a CQL error raised while evaluating is an exn:fail — positioned at its
;; define (exn:fail:diagnostic) when it knows where — so a caller's `exn:fail?` handler catches it
(define (as-exn thunk)
  (with-handlers ([cql-error? (lambda (e)
                                (define d (cql-error-diagnostic e))
                                (if d (raise-diagnostic d)
                                    (raise (exn:fail (string-append "cql: " (cql-error-string e)) (current-continuation-marks)))))])
    (thunk)))

(define-syntax (cql-module-begin stx)
  (syntax-parse stx
    [(_ form:library-form)
     ;; what the translation read besides this file: `raco make` builds the module again when one changes
     (for ([f (in-list (attribute form.files))]) (register-external-file (string->path f)))
     #'(#%module-begin
        (define library 'form.ast)                               ; the CQL library AST
        (define resource (library-resource form.text))           ; the Library resource, or #f without a header
        (when resource (register-resources! (list resource) #:source (variable-reference->module-source (#%variable-reference))))
        ;; the translations the build kept: the library's, and those of the libraries its includes
        ;; reach (the engine holds those of the libraries it ships)
        (define elm 'form.elm)                                   ; the ELM library AST
        (define includeds (list (list 'form.name 'form.version 'form.elm*) ...))
        (define names '(form.define-name ...))
        (define-forced elm-json (elm->json-string elm))          ; canonical ELM JSON string, written when asked for
        (define (results) (as-exn (lambda () (run-library elm))))                     ; define-name -> value, no data
        (define (evaluate resources #:parameters [ps (hash)] #:valuesets [vss '()] #:now [now #f] #:define [name #f])
          (as-exn (lambda ()
                    (parameterize ([current-evaluation-time (or now (current-evaluation-time))])
                      (define all (evaluate-translated elm includeds names resources #:parameters ps #:valuesets vss))
                      (if name (define-value all name) all)))))
        (provide library elm elm-json results evaluate resource)
        (module+ main (displayln elm-json)))]))
