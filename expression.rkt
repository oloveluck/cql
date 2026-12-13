#lang racket/base

;;; expression.rkt — CQL as a language of FHIR's Expression datatype (fhir/expression). Requiring
;;; this module registers the evaluator; the foundation loads it by name the first time one of its
;;; languages is asked.
;;;
;;;   text/cql-identifier   the name of a definition of a Library (a parameter's or a term's name
;;;                         reads as that too; a function's name is the function: a Racket
;;;                         procedure of the values it is applied to). `Lib.Name` names a definition of another Library the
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
;;; A Value is a CQL value; a criterion holds when it is true, or a list of something; as FHIR JSON
;;; it is `value->fhir-json` (fhir-values.rkt: the CQL IG's mapping).
;;;
;;; A Library that carries no `text/cql` is held by its `application/elm+json` (elm/read.rkt): its
;;; definitions are asked by name; no expression is read in it.

(require racket/list racket/string racket/match racket/promise net/base64
         fhir/expression fhir/context fhir/data-source
         (only-in fhir/canonical canonical-url)
         (only-in fhir/suggest did-you-mean)
         (only-in fhir/package read-package)
         (only-in fhir/sd/sd-index sd-context current-sd-packages)
         (only-in fhir/result/result ok? ok-value err-error)
         (only-in "parser/parse.rkt" parse-cql parse-cql-expr)
         (only-in "parser/ast.rkt" cql-library? cql-library-defs cql-def? cql-def-name cql-func? cql-func-name)
         (only-in "compile.rkt" compile-expr compile-library/errors library-expression-compiler current-library-resolver
                  library-signature)
         (only-in "elm/ast.rkt" elm-library-usings elm-using-local-id elm-using-uri elm-library-statements
                  elm-def? elm-def-name elm-def-access elm-function-def? elm-function-def-name)
         (only-in "elm/read.rkt" json->elm exn:fail:elm-read?)
         (only-in "library.rkt" computable-library)
         (only-in "requirements.rkt" library-terminology)
         (only-in "interp.rkt" eval-elm make-ienv rlib-eval rlib-call coded-data)
         (only-in "value.rkt" current-evaluation-offset)
         (only-in "error.rkt" cql-error-string cql-error?)
         (only-in "run.rkt" caching-resolver library-linker valuesets->terminology bundled-library rlib-value truthy?
                  library-elm elm-linker)
         (only-in "fhir-values.rkt" value->fhir-json))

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
         ;; library-computed : Context canonical|name [#:elm? boolean] -> (values Library|#f (listof String))
         ;; the Library of the content as its own CQL states it: translated, with the ELM, the
         ;; parameters, what it depends on and the data it retrieves (cql/library
         ;; `computable-library`); #f and the translation errors when it does not translate
         library-computed
         ;; library-results : Context canonical|name [#:names] [#:private?] -> (listof (list name value CType|#f))
         ;; the Library's definitions evaluated for the Context's subject (Library/$evaluate)
         library-results
         ;; packages-valuesets : -> (url -> members|#f)   the ValueSets of the packages in context
         ;; (sd-context), indexed once per package list
         packages-valuesets)

(define current-fallback-valuesets (make-parameter (lambda (url) #f)))

;; ---- a Library of the content -------------------------------------------------------------------
;; decoded once a resource (by its identity: a source held in memory gives the same resource each
;; time it is asked, and a Library's CQL is some tens of kilobytes of base64)
(define sources (make-weak-hasheq))
(define (library-source lib) (hash-ref! sources lib (lambda () (content-text lib "text/cql"))))
;; library-elm-json : Library -> String|#f   its application/elm+json content
(define elm-texts (make-weak-hasheq))
(define (library-elm-json lib) (hash-ref! elm-texts lib (lambda () (content-text lib "application/elm+json"))))
;; content-text : Library content-type -> String|#f   the first content of that type given as data
(define (content-text lib type)
  (for/or ([c (in-list (hash-ref lib 'content '()))])
    (and (string-prefix? (hash-ref c 'contentType "") type)
         (string? (hash-ref c 'data #f))
         (bytes->string/utf-8 (base64-decode (string->bytes/utf-8 (hash-ref c 'data)))))))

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

;; read-elm : Library Expression -> elm-library   its ELM, for a Library that carries no CQL
(define (read-elm lib expression)
  (define text (library-elm-json lib))
  (unless text
    (expression-error 'no-source expression "Library ~a holds neither text/cql nor application/elm+json content"
                      (hash-ref lib 'url (hash-ref lib 'id "(no url)"))))
  (with-handlers ([exn:fail? (lambda (e)
                               (expression-error 'not-compiled expression "Library ~a: its ELM is not read: ~a"
                                                 (hash-ref lib 'url (hash-ref lib 'id "")) (exn-message e)))])
    (json->elm text)))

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

;; included-library : (listof Library) name version|#f Library -> Library|#f   the Library an
;; `include name [version]` of `home` means: of those of that name, the version asked for when one
;; has it; then the one that lives where `home` does (a guide may hold two Libraries of one name
;; under two canonical bases: WHO's immunization guide does); else the first
(define (included-library libraries name version home)
  (define (base l) (let ([url (hash-ref l 'url #f)]) (and (string? url) (regexp-replace #rx"/Library/[^/]*$" url ""))))
  (define named (filter (lambda (l) (equal? (hash-ref l 'name #f) name)) libraries))
  (define versioned (if version (filter (lambda (l) (equal? (hash-ref l 'version #f) version)) named) '()))
  (define candidates (if (pair? versioned) versioned named))
  (or (findf (lambda (l) (and (base l) (equal? (base l) (base home)))) candidates)
      (and (pair? candidates) (car candidates))))

;; ---- a Library made ready -----------------------------------------------------------------------
;; A Held is (held ast elm resolver included valuesets compiler linkers): a Library of a Context's
;; content, by its CQL — or, when it carries none, by its ELM (application/elm+json, cql/elm/read)
;;   ast       : cql-library | #f   its CQL parsed; #f for a Library held by its ELM alone
;;   elm       : promise of elm-library   what runs: the CQL's translation, or the ELM read
;;   resolver  : (name version -> cql-library|#f)   its includes as CQL, each resolved once
;;   included  : (name version -> elm-library|#f)   its includes as what runs (for a Library held
;;               by its ELM: the content's Library of that name, by its CQL or its ELM)
;;   valuesets : (url -> members|#f)
;;   compiler  : promise of (cql-ast -> ok elm | err)   an expression read in the library (a
;;               Library held by its ELM reads none: only its definitions are asked, by name)
;;   linkers   : mutable (listof (list parameters offset linker))   the library ready to be linked
;;               over a subject's records, per evaluation parameters (the same hash, or an equal
;;               one: one $evaluate-measure a patient gives equal ones) and time zone
(struct held (ast elm resolver included valuesets compiler [linkers #:mutable]))

;; held-of : Context canonical Expression -> Held   made once per preparing Context and Library,
;; and kept for the next Context whose content is the same (`kept-held`): one $evaluate-measure
;; a patient prepares its Library once, not once a call
(define (held-of ctx key expression)
  (context-memo!
   ctx (cons 'cql/library key)
   (lambda ()
     (define lib (or (library-resource ctx key)
                     (expression-error 'no-library expression "Library ~a is not in the content" key)))
     (kept-held lib (content-snapshot ctx) (lambda () (made-held ctx key lib expression))))))

;; A Snapshot is (list Libraries ValueSets fallback packages): what a Held is made from besides its
;; Library. Two are the same when each list holds the same objects in order (a data source that
;; reads its content again gives new objects, and is prepared again) and the rest are the same.
(define (content-snapshot ctx)
  (list (context-definitions ctx "Library") (context-definitions ctx "ValueSet") (current-fallback-valuesets) (current-sd-packages)))
(define (same-snapshot? a b)
  (for/and ([x (in-list a)] [y (in-list b)])
    (if (and (list? x) (list? y))
        (and (= (length x) (length y)) (andmap eq? x y))
        (eq? x y))))
;; kept-helds : Library -> (cons Snapshot Held), weakly by the Library resource
(define kept-helds (make-weak-hasheq))
(define (kept-held lib snapshot make)
  (define kept (hash-ref kept-helds lib #f))
  (if (and kept (same-snapshot? (car kept) snapshot))
      (cdr kept)
      (let ([h (make)]) (hash-set! kept-helds lib (cons snapshot h)) h)))

;; made-held : Context canonical Library Expression -> Held
(define (made-held ctx key lib expression)
  (let ()
     (define ast (and (library-source lib) (parsed lib expression)))
     (define read (and (not ast) (read-elm lib expression)))        ; refused here, where it is prepared
     (define libraries (delay (context-definitions ctx "Library")))
     (define (hit-of name version) (included-library (force libraries) (format "~a" name) version lib))
     (define (include name version)
       (define hit (hit-of name version))
       (or (and hit (library-source hit) (parsed hit expression)) (bundled-library name version)))
     (define resolver (caching-resolver include))
     ;; an include as what runs: the content's Library of that name, held in its own right
     ;; (a path with a namespace, `<uri>/<name>`: the Library at `<uri>/Library/<name>`, else by name)
     (define (included path version)
       (define name (last (string-split path "/")))
       (define namespace (and (regexp-match? #rx"/" path) (substring path 0 (- (string-length path) (string-length name) 1))))
       (define hit (or (and namespace
                            (findf (lambda (l) (equal? (hash-ref l 'url #f) (string-append namespace "/Library/" name)))
                                   (force libraries)))
                       (hit-of name version)))
       (and hit (or (library-source hit) (library-elm-json hit))
            (force (held-elm (held-of ctx (or (hash-ref hit 'url #f) (hash-ref hit 'name)) expression)))))
     (define content-vs (delay (valuesets->terminology (context-definitions ctx "ValueSet"))))
     (define package-vs (delay (packages-valuesets)))
     (define fallback (current-fallback-valuesets))
     (define (valuesets url) (or ((force content-vs) url) ((force package-vs) url) (fallback url)))
     (held ast
           (delay (if ast (library-elm ast #:resolver resolver) read))
           resolver included valuesets
           (delay (if ast
                      (parameterize ([current-library-resolver resolver]) (library-expression-compiler ast))
                      (expression-error 'not-compiled expression
                                        "Library ~a is held by its ELM alone: its definitions are asked by name, no expression is read in it"
                                        key)))
           '())))

(define (library-problems ctx key)
  (define h (held-of ctx key no-expression))
  (cond
    [(held-ast h)
     (define-values (_elm errors)
       (parameterize ([current-library-resolver (held-resolver h)]) (compile-library/errors (held-ast h))))
     (map cql-error-string errors)]
    [else '()]))                                   ; held by its ELM, which was read: nothing to translate

(define (library-computed ctx key #:elm? [elm? #t])
  (define h (held-of ctx key no-expression))
  (define lib (library-resource ctx key))
  (define-values (elm errors)
    (if (held-ast h)
        (parameterize ([current-library-resolver (held-resolver h)]) (compile-library/errors (held-ast h)))
        (values #f '())))
  (if elm
      (values (computable-library lib elm (library-signature elm) (included-canonical ctx lib elm) #:elm? elm?
                                  #:included (lambda (path version)
                                               (define ast ((held-resolver h) (string->symbol path) version))
                                               (and ast (library-terminology ast))))
              '())
      (values #f (if (held-ast h)
                     (map cql-error-string errors)
                     (list "the Library carries no text/cql content: there is nothing to compute it from")))))

;; included-canonical : Context elm-library -> (name version|#f -> canonical|#f)   where an included
;; library lives: the content's Library of that name (and version, when the include states one),
;; by its url; one the engine ships, under the url of the model the including library uses
(define (included-canonical ctx home elm)
  (define libraries (delay (context-definitions ctx "Library")))
  (define model-url (for/first ([u (in-list (elm-library-usings elm))] #:unless (equal? (elm-using-local-id u) "System"))
                      (elm-using-uri u)))
  (lambda (name version)
    (define hit (included-library (filter (lambda (l) (string? (hash-ref l 'url #f))) (force libraries)) name version home))
    (define url (cond [hit (hash-ref hit 'url)]
                      [model-url (string-append model-url "/Library/" name)]
                      [else #f]))
    (and url (if (string? version) (string-append url "|" version) url))))

;; linker-of : Held parameters -> (Data -> rlib)
(define (linker-of h parameters)
  (define offset (current-evaluation-offset))
  (define hit (findf (lambda (l) (and (or (eq? (car l) parameters) (equal? (car l) parameters)) (eqv? (cadr l) offset))) (held-linkers h)))
  (cond
    [hit (caddr hit)]
    [else
     (define link
       (if (held-ast h)
           (library-linker (held-ast h) #:resolver (held-resolver h) #:valuesets (held-valuesets h)
                           #:parameters parameters #:offset offset)
           (elm-linker (force (held-elm h)) (held-included h) #:valuesets (held-valuesets h)
                       #:parameters parameters #:offset offset)))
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
     (define (all type) (hash-ref! cache type (lambda () ((data-source-of-patient ds) type pid))))
     ;; a source that answers a patient's records by code (a store, by its index) is asked so by a
     ;; retrieve that names codes
     (define coded (data-source-coded ds))
     (if coded
         (coded-data all (lambda (type property codes) (coded type pid property codes)))
         all)]))

;; runtime-of : Held Context -> rlib   the library linked over this evaluation's records, once
(define (runtime-of h ctx)
  (context-memo! ctx (cons 'cql/runtime h)
                 (lambda () ((linker-of h (context-parameters ctx)) (subject-data ctx)))))

;; ---- preparing ----------------------------------------------------------------------------------
;; definition-names, function-names : Held -> (listof String)   from its CQL, else from its ELM
(define (definition-names h)
  (if (held-ast h)
      (for/list ([d (in-list (cql-library-defs (held-ast h)))] #:when (cql-def? d)) (format "~a" (cql-def-name d)))
      (for/list ([d (in-list (elm-library-statements (force (held-elm h))))] #:when (elm-def? d)) (elm-def-name d))))
(define (function-names h)
  (remove-duplicates
   (if (held-ast h)
       (for/list ([d (in-list (cql-library-defs (held-ast h)))] #:when (cql-func? d)) (format "~a" (cql-func-name d)))
       (for/list ([d (in-list (elm-library-statements (force (held-elm h))))] #:when (elm-function-def? d))
         (elm-function-def-name d)))))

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
  (define names (definition-names h))
  (cond
    [(member name names) (lambda (run-ctx) (rlib-value (runtime-of h run-ctx) name))]
    ;; a function's name (a measure observation's criteria): its value is the function, a
    ;; procedure of the values it is applied to (each member of a population)
    [(member name (function-names h))
     (lambda (run-ctx)
       (define rl (runtime-of h run-ctx))
       (lambda args (rlib-call rl name args)))]
    ;; Lib.Name: a definition of another Library the holder lists, by that Library's name
    [(for/or ([key (in-list (scope-libraries sc))])
       (define lib-name (last (string-split (canonical-url key) "/")))
       (and (string-prefix? name (string-append lib-name "."))
            (let ([other (held-of ctx key expression)]
                  [rest (substring name (add1 (string-length lib-name)))])
              (and (member rest (definition-names other))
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
              [(or (member text (definition-names h)) (member text (function-names h)))
               (named h text sc ctx expression)]
              [else
               ;; read as an expression; when that fails and the text reads like a name, say both
               (with-handlers ([exn:fail:expression?
                                (lambda (e)
                                  (if (regexp-match? #px"^[\\w ?-]+$" text)
                                      (expression-error 'no-definition expression
                                                        "the Library has no definition ~s~a, and as an expression: ~a"
                                                        text (did-you-mean text (definition-names h)) (exn-message e))
                                      (raise e)))])
                 (read-in h text expression))])])]))

;; ---- a Library evaluated whole -------------------------------------------------------------------
;; library-results : Context key [#:names (listof name)|#f] [#:private? boolean] -> (listof Result)
;; A Result is (list name value CType|#f): a definition's value for the Context's subject, or the
;; exception its evaluation raised, with the type its translation gave it. With no names, every
;; public definition (every definition with `private?`), in the order written — the context's own
;; definition (`Patient`) among them; a name may be any the seam reads (`Lib.Name`, a parameter).
;; A name the Library does not define is an `exn:fail:expression` (no-definition), raised.
(define (library-results ctx key #:names [names #f] #:private? [private? #f])
  (define h (held-of ctx key no-expression))
  ;; a Library held by its ELM has no translation to ask for types: its definitions, untyped
  (define signature
    (or (library-signature (force (held-elm h)))
        (for/list ([d (in-list (elm-library-statements (force (held-elm h))))] #:when (elm-def? d))
          (list 'out (elm-def-name d) #f (if (member (elm-def-access d) '(private "Private")) 'private 'public)))))
  (define outs (filter (lambda (e) (eq? (car e) 'out)) signature))
  (define chosen (or names
                     (for/list ([e (in-list outs)] #:when (or private? (not (eq? (cadddr e) 'private)))) (cadr e))))
  (define sc (scope (list key) #f))
  (for/list ([name (in-list chosen)])
    (define ready (prepare-expression (hasheq 'language "text/cql-identifier" 'expression name) sc ctx))
    (define entry (findf (lambda (e) (equal? (cadr e) name)) outs))
    (list name
          ;; (the engine raises its own error value, which is no exception: an exception here)
          (with-handlers ([(lambda (e) (not (exn:break? e)))
                           (lambda (e) (if (exn? e) e (exn:fail (if (cql-error? e) (cql-error-string e) (format "~a" e))
                                                                (current-continuation-marks))))])
            (run-expression ready ctx))
          (and entry (caddr entry)))))

;; prepared : what `prepare` answers, with what the ENGINE raises when it runs made an exception
;; of the seam's: the engine raises its own error value (a cql-error, no `exn`), which a caller's
;; `exn:fail?` handler does not see — an applicability condition that failed on a patient's data
;; escaped every handler of the operation asking it.
(define (prepared language expression sc ctx)
  (define run (prepare language expression sc ctx))
  (lambda (run-ctx)
    (with-handlers ([cql-error? (lambda (e) (expression-error 'cannot-run expression "~a" (cql-error-string e)))])
      (run run-ctx))))

(define cql-evaluator (evaluator prepared truthy? value->fhir-json))
(register-evaluator! '("text/cql-identifier" "text/cql-expression" "text/cql") cql-evaluator)
