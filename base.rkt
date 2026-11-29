#lang racket/base

;;; base.rkt — the module language for #lang cql.
;;;
;;; The reader (lang/reader.rkt) parses a CQL source file into one library AST, translates it and
;;; the libraries it includes (<Name>.cql beside the file, else a bundled library: FHIRHelpers), and
;;; emits a single (cql-library-form <ast> <text> <elm> <included translations> <files>) form here.
;;; This custom #%module-begin KEEPS the translations in the module and provides:
;;;   library  the CQL AST          elm  the ELM AST          elm-json  the canonical ELM JSON
;;; So a built module runs from what its build translated: loading it parses and translates nothing
;;; (the parser and the translator are not loaded), and `raco make` builds it again when the file,
;;; an included file or the translator changes (the files are registered as its dependencies).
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
         (only-in cql/run evaluate-translated shared-translation)
         (only-in fhir/registry register-resources!)
         (only-in cql/library library-resource)
         (only-in cql/error cql-error-string cql-error? cql-error-diagnostic)
         (only-in fhir/diagnostic raise-diagnostic)
         (only-in fhir/suggest did-you-mean)
         (only-in cql/value current-evaluation-time))

(provide (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [cql-module-begin #%module-begin])
         cql-library-form)

;; (cql-library-form ast text elm includeds files) yields the prefab library-AST literal;
;; module-begin picks the form up.
(define-syntax-rule (cql-library-form ast . _) (quote ast))

;; the module body the reader produces: one cql-library-form, or none for an empty file.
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
    [(_ (~optional form:library-form))
     ;; what the translation read besides this file: `raco make` builds the module again when one changes
     (for ([f (in-list (or (attribute form.files) '()))]) (register-external-file (string->path f)))
     #'(#%module-begin
        (define library (~? 'form.ast #f))                       ; the CQL library AST
        (define resource (~? (library-resource form.text) #f))   ; the Library resource, or #f without a header
        (when resource (register-resources! (list resource) #:source (variable-reference->module-source (#%variable-reference))))
        ;; the translations the build kept: the library's, and those of the libraries its includes reach
        (define elm (~? (shared-translation 'form.elm) #f))      ; the ELM library AST
        (define includeds (~? (list (list 'form.name 'form.version (shared-translation 'form.elm*)) ...) '()))
        (define names (~? '(form.define-name ...) '()))
        (define elm-json (and elm (elm->json-string elm)))       ; canonical ELM JSON string
        (define (results) (as-exn (lambda () (if elm (run-library elm) (hash)))))     ; define-name -> value, no data
        (define (evaluate resources #:parameters [ps (hash)] #:valuesets [vss '()] #:now [now #f] #:define [name #f])
          (as-exn (lambda ()
                    (parameterize ([current-evaluation-time (or now (current-evaluation-time))])
                      (define all (if elm
                                      (evaluate-translated elm includeds names resources #:parameters ps #:valuesets vss)
                                      (hash)))
                      (if name (define-value all name) all)))))
        (provide library elm elm-json results evaluate resource)
        (module+ main
          (if elm (displayln elm-json) (eprintf "empty CQL library\n"))))]))
