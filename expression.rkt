#lang racket/base

;;; expression.rkt — CQL as a language of FHIR's Expression datatype (fhir/expression). Requiring
;;; this module registers the evaluator; the foundation loads it by name the first time one of its
;;; languages is asked.
;;;
;;;   text/cql-identifier   the name of a definition of a Library (a parameter's or a term's name
;;;                         reads as that too; a function's name is known, and has a value only
;;;                         when applied). `Lib.Name` names a definition of another Library the
;;;                         holder lists, by that Library's name.
;;;   text/cql-expression   CQL read IN the Library, as one more definition of it would be; with no
;;;                         Library, an expression that needs none
;;;   text/cql              FHIR R4's one code for both: the Library's definition of that name when
;;;                         it has one, else an expression
;;; The Library is the Expression's own `reference`, else the first the Scope lists. It is found in
;;; the Context's content by its canonical, else by its name (the canonical's last step: CQL held
;;; locally for a published definition), and read from its `text/cql` content. Its includes are the
;;; content's Libraries by name, then the libraries the engine ships; its value sets the content's,
;;; then those of the packages in context, then `current-fallback-valuesets`.
;;;
;;; Run for a Context: the Library is linked once an evaluation over the subject's records (the
;;; Context's memo), so the definitions one evaluation asks share what they compute. The subject is
;;; a Patient (`Patient/<id>`, or a bare id); with none, the data is one patient's as it stands.
;;; The Context's parameters are the evaluation's, by name, as CQL values. The evaluation's time
;;; zone is `current-evaluation-offset` (cql/value) where the Library is first run.
;;;
;;; A Value is a CQL value; a criterion holds when it is true, or a list of something. No reading
;;; as FHIR JSON yet (the CQL IG's mapping to Parameters: the plan's phase C).

(require racket/list racket/string racket/match racket/promise net/base64
         fhir/expression fhir/context fhir/data-source
         (only-in fhir/canonical canonical-url)
         (only-in fhir/suggest did-you-mean)
         (only-in fhir/package read-package)
         (only-in fhir/sd/sd-index sd-context)
         (only-in fhir/result/result ok? ok-value err-error)
         (only-in "parser/parse.rkt" parse-cql parse-cql-expr)
         (only-in "parser/ast.rkt" cql-library? cql-library-defs cql-def? cql-def-name cql-func? cql-func-name)
         (only-in "compile.rkt" compile-expr compile-library/errors library-expression-compiler current-library-resolver)
         (only-in "interp.rkt" eval-elm make-ienv rlib-eval)
         (only-in "value.rkt" current-evaluation-offset)
         (only-in "error.rkt" cql-error-string)
         (only-in "run.rkt" caching-resolver library-linker valuesets->terminology bundled-library rlib-value truthy?))

(provide cql-evaluator
         ;; current-fallback-valuesets : (parameter (url -> members|#f))   asked for a value set
         ;; neither the content nor the packages hold, where a Library is prepared
         current-fallback-valuesets
         ;; library-source : Library resource -> String|#f   its text/cql content
         library-source
         ;; context-library : Context canonical|name -> cql-library|#f   the Library as the content
         ;; holds it, parsed; an `exn:fail:expression` when its CQL does not parse
         context-library
         ;; library-problems : Context canonical|name -> (listof String)   every translation error
         ;; of the Library as the content holds it, its includes found as an evaluation finds them
         ;; (preparing an expression translates what it names when it is first run, not before)
         library-problems
         ;; packages-valuesets : -> (url -> members|#f)   the ValueSets of the packages in context
         ;; (sd-context), indexed once per package list
         packages-valuesets)

(define current-fallback-valuesets (make-parameter (lambda (url) #f)))

;; ---- a Library of the content -------------------------------------------------------------------
;; decoded once a resource (by its identity: a source held in memory gives the same resource each
;; time it is asked, and a Library's CQL is some tens of kilobytes of base64)
(define sources (make-weak-hasheq))
(define (library-source lib)
  (hash-ref! sources lib
             (lambda ()
               (for/or ([c (in-list (hash-ref lib 'content '()))])
                 (and (regexp-match? #rx"^text/cql" (hash-ref c 'contentType ""))
                      (string? (hash-ref c 'data #f))
                      (bytes->string/utf-8 (base64-decode (string->bytes/utf-8 (hash-ref c 'data)))))))))

;; library-resource : Context key -> Library|#f   by canonical, else by name, else by the
;; canonical's last step as a name
(define (library-resource ctx key)
  (define name (last (string-split (canonical-url key) "/")))
  (or (context-definition ctx "Library" key)
      (let ([libs (context-definitions ctx "Library")])
        (or (findf (lambda (l) (equal? (hash-ref l 'name #f) (canonical-url key))) libs)
            (findf (lambda (l) (equal? (hash-ref l 'name #f) name)) libs)))))

;; parsed : Library Expression -> cql-library   its CQL, or the reason there is none
(define no-expression (hasheq))
(define (parsed lib expression)
  (define src (library-source lib))
  (unless src
    (expression-error 'no-source expression "Library ~a holds no text/cql content"
                      (hash-ref lib 'url (hash-ref lib 'id "(no url)"))))
  (define r (parse-cql src))
  (if (ok? r)
      (ok-value r)
      (expression-error 'not-compiled expression "Library ~a: ~a"
                        (hash-ref lib 'url (hash-ref lib 'id "")) (cql-error-string (err-error r)))))

(define (context-library ctx key)
  (define lib (library-resource ctx key))
  (and lib (parsed lib no-expression)))

;; ---- terminology --------------------------------------------------------------------------------
(define package-valuesets (make-hash))
(define (packages-valuesets)
  (define pkgs (sd-context))
  (hash-ref! package-valuesets pkgs
             (lambda ()
               (valuesets->terminology
                (append* (for/list ([p (in-list pkgs)])
                           (define-values (_m rs _e) (read-package p #:select (lambda (f) (regexp-match? #rx"^ValueSet-" f))))
                           (map cdr rs)))))))

;; ---- a Library made ready -----------------------------------------------------------------------
;; A Held is (held ast resolver valuesets compiler linkers): a Library of a Context's content
;;   ast       : cql-library
;;   resolver  : (name version -> cql-library|#f)   its includes, each resolved once
;;   valuesets : (url -> members|#f)
;;   compiler  : promise of (cql-ast -> ok elm | err)   an expression read in the library
;;   linkers   : mutable (listof (list parameters offset linker))   the library ready to be linked
;;               over a subject's records, per evaluation parameters (compared by identity: one
;;               run over many subjects gives the same hash) and time zone
(struct held (ast resolver valuesets compiler [linkers #:mutable]))

;; held-of : Context canonical Expression -> Held   made once per preparing Context and Library
(define (held-of ctx key expression)
  (context-memo!
   ctx (cons 'cql/library key)
   (lambda ()
     (define lib (or (library-resource ctx key)
                     (expression-error 'no-library expression "Library ~a is not in the content" key)))
     (define ast (parsed lib expression))
     (define libraries (delay (context-definitions ctx "Library")))
     (define (include name version)
       (define named (filter (lambda (l) (equal? (hash-ref l 'name #f) (symbol->string name))) (force libraries)))
       (define hit (or (findf (lambda (l) (equal? (hash-ref l 'version #f) version)) named) (and (pair? named) (car named))))
       (or (and hit (library-source hit) (parsed hit expression)) (bundled-library name version)))
     (define resolver (caching-resolver include))
     (define content-vs (delay (valuesets->terminology (context-definitions ctx "ValueSet"))))
     (define package-vs (delay (packages-valuesets)))
     (define fallback (current-fallback-valuesets))
     (define (valuesets url) (or ((force content-vs) url) ((force package-vs) url) (fallback url)))
     (held ast resolver valuesets
           (delay (parameterize ([current-library-resolver resolver]) (library-expression-compiler ast)))
           '()))))

(define (library-problems ctx key)
  (define h (held-of ctx key no-expression))
  (define-values (_elm errors)
    (parameterize ([current-library-resolver (held-resolver h)]) (compile-library/errors (held-ast h))))
  (map cql-error-string errors))

;; linker-of : Held parameters -> (Data -> rlib)
(define (linker-of h parameters)
  (define offset (current-evaluation-offset))
  (define hit (findf (lambda (l) (and (eq? (car l) parameters) (eqv? (cadr l) offset))) (held-linkers h)))
  (cond
    [hit (caddr hit)]
    [else
     (define link (library-linker (held-ast h) #:resolver (held-resolver h) #:valuesets (held-valuesets h)
                                  #:parameters parameters #:offset offset))
     (set-held-linkers! h (cons (list parameters offset link)
                                (if (> (length (held-linkers h)) 3) (take (held-linkers h) 3) (held-linkers h))))
     link]))

;; subject-data : Context -> (type -> records)   the subject's records, a type read once
(define (subject-data ctx)
  (define ds (context-data ctx))
  (define subject (context-subject ctx))
  (cond
    [(not subject) (data-source-all ds)]
    [(regexp-match? #rx"^(?!Patient/)[^/]+/" subject)
     (raise-user-error 'cql "a CQL library is evaluated for a patient: the subject is ~a" subject)]
    [else
     (define pid (context-subject-id ctx))
     (define cache (make-hash))
     (lambda (type) (hash-ref! cache type (lambda () ((data-source-of-patient ds) type pid))))]))

;; runtime-of : Held Context -> rlib   the library linked over this evaluation's records, once
(define (runtime-of h ctx)
  (context-memo! ctx (cons 'cql/runtime h)
                 (lambda () ((linker-of h (context-parameters ctx)) (subject-data ctx)))))

;; ---- preparing ----------------------------------------------------------------------------------
(define (definition-names ast)
  (for/list ([d (in-list (cql-library-defs ast))] #:when (cql-def? d)) (format "~a" (cql-def-name d))))
(define (function-names ast)
  (remove-duplicates
   (for/list ([d (in-list (cql-library-defs ast))] #:when (cql-func? d)) (format "~a" (cql-func-name d)))))

;; read-in : Held text Expression -> (Context -> Value)   CQL text read in the library
(define (read-in h text expression)
  (define ast
    (let ([r (parse-cql-expr text)])
      (if (ok? r) (ok-value r) (expression-error 'not-compiled expression "~a" (cql-error-string (err-error r))))))
  (define node
    (let ([r ((force (held-compiler h)) ast)])
      (if (ok? r) (ok-value r) (expression-error 'not-compiled expression "~a" (cql-error-string (err-error r))))))
  (lambda (ctx) (rlib-eval (runtime-of h ctx) node)))

;; read-alone : text Expression -> (Context -> Value)   CQL text that needs no library
(define (read-alone text expression)
  (define (fail e) (expression-error 'not-compiled expression "~a (no Library is in scope)" (cql-error-string e)))
  (define ast (let ([r (parse-cql-expr text)]) (if (ok? r) (ok-value r) (fail (err-error r)))))
  (define node (let ([r (compile-expr ast)]) (if (ok? r) (ok-value r) (fail (err-error r)))))
  (lambda (_ctx) (eval-elm node (make-ienv))))

;; named : Held name Scope Context Expression -> (Context -> Value)   a definition by its name
(define (named h name sc ctx expression)
  (define names (definition-names (held-ast h)))
  (cond
    [(member name names) (lambda (run-ctx) (rlib-value (runtime-of h run-ctx) name))]
    ;; a function's name (a measure observation's criteria): it has a value only when applied
    [(member name (function-names (held-ast h)))
     (lambda (_ctx)
       (raise-user-error 'cql "~s is a function of the Library: it is applied to each member of a population, which is not done here yet"
                         name))]
    ;; Lib.Name: a definition of another Library the holder lists, by that Library's name
    [(for/or ([key (in-list (scope-libraries sc))])
       (define lib-name (last (string-split (canonical-url key) "/")))
       (and (string-prefix? name (string-append lib-name "."))
            (let ([other (held-of ctx key expression)]
                  [rest (substring name (add1 (string-length lib-name)))])
              (and (member rest (definition-names (held-ast other)))
                   (lambda (run-ctx) (rlib-value (runtime-of other run-ctx) rest))))))
     => values]
    ;; a parameter's or a term's name: the name as CQL writes a reference to it
    [else
     (with-handlers ([exn:fail:expression?
                      (lambda (_)
                        (expression-error 'no-definition expression "the Library has no definition ~s~a"
                                          name (did-you-mean name names)))])
       (read-in h (string-append "\"" (regexp-replace* #rx"\"" name "\\\\\"") "\"") expression))]))

(define (prepare language expression sc ctx)
  (define text (hash-ref expression 'expression #f))
  (unless (string? text) (expression-error 'not-compiled expression "the expression has no text"))
  (define key (or (hash-ref expression 'reference #f)
                  (and (pair? (scope-libraries sc)) (car (scope-libraries sc)))))
  (match language
    ["text/cql-identifier"
     (unless key (expression-error 'no-library expression "~s names a definition, and no Library is in scope" text))
     (named (held-of ctx key expression) text sc ctx expression)]
    ["text/cql-expression"
     (if key (read-in (held-of ctx key expression) text expression) (read-alone text expression))]
    ["text/cql"
     (cond [(not key) (read-alone text expression)]
           [else
            (define h (held-of ctx key expression))
            (cond
              [(or (member text (definition-names (held-ast h))) (member text (function-names (held-ast h))))
               (named h text sc ctx expression)]
              [else
               ;; read as an expression; when that fails and the text reads like a name, say both
               (with-handlers ([exn:fail:expression?
                                (lambda (e)
                                  (if (regexp-match? #px"^[\\w ?-]+$" text)
                                      (expression-error 'no-definition expression
                                                        "the Library has no definition ~s~a, and as an expression: ~a"
                                                        text (did-you-mean text (definition-names (held-ast h))) (exn-message e))
                                      (raise e)))])
                 (read-in h text expression))])])]))

(define cql-evaluator (evaluator prepare truthy? #f))
(register-evaluator! '("text/cql-identifier" "text/cql-expression" "text/cql") cql-evaluator)
