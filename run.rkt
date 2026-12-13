#lang racket/base

;;; run.rkt — run CQL over a data model's data: libraries with their includes, a data source,
;;; terminology, and measure populations.
;;;
;;;   (define rl (load-runtime-library ast #:resolver r #:data (resources->data rs)
;;;                                    #:valuesets (valuesets->terminology vss)))
;;;   (rlib-value rl "Initial Population")            ; one definition
;;;   (measure-populations measure-json rl)           ; proportion scoring for one patient (first group)
;;;   (measure-group-populations measure-json rl)     ; … for every Measure.group
;;;
;;; Data: a Resources is (listof jsexpr) — records that name their class under the model's type key
;;; (FHIR resources, Bundles of them) — or (hash class-name -> (listof jsexpr)) for a model whose
;;; records do not; all for one context patient. The retrieve source answers a class's records for a
;;; model, scoped to the patient by the model's own relationships (its ModelInfo's Patient
;;; compartment). Terminology: value set url -> its expansion (system, code) pairs.
;;; Parameters (e.g. "Measurement Period") apply to every library in the evaluation, the way a
;;; measure evaluator passes them; a library's own default is used otherwise.

(require racket/contract racket/match racket/list racket/string racket/file racket/lazy-require json
         "parser/ast.rkt"
         "resolver.rkt"
         (prefix-in shipped: "bundled.rkt")
         (only-in "interp.rkt" make-rlib rlib-value runtime rlib? eval-elm make-ienv)
         (only-in "elm/ast.rkt" elm-library? elm-library-id elm-library-version elm-library-includes
                  elm-include-local-id elm-include-path elm-include-version
                  elm-library-parameters elm-parameter-def-name elm-parameter-def-default)
         (only-in "value.rkt" current-evaluation-offset model-node? model-node-data)
         (only-in "error.rkt" cql-error? cql-error-string)
         (only-in "model/modelinfo.rkt" model? model-name model-context context-info-type context-info-key-element model-relationships model-subtype?)
         (only-in "representation.rkt" model-representation record-type-name record->node node-property reference-key
                  json-path-reader)
         (only-in fhir/data-source bundle-resources)
         (only-in "cqm.rkt" cqm-patient-records)
         (only-in fhir/result/result ok? ok-value err-error))

;; The parser and the translator are loaded when a library's TEXT is first read or translated: a
;; program that runs libraries translated when it was built (`#lang cql` modules, and the libraries
;; the engine ships: bundled.rkt) never loads them.
(lazy-require ["parser/parse.rkt" (parse-cql parse-cql-expr)]
              ["compile.rkt" (compile-library/partial compile-expr)])

(provide
 (contract-out
  ;; caching-resolver : resolver -> resolver   the same answers, each (name, version) resolved once.
  ;; For one evaluation over many patients, where the libraries do not change: a resolver typically
  ;; reads a file or a data source and parses it, which otherwise happens for every include of every
  ;; patient. A resolution that raises is not stored.
  [caching-resolver (-> procedure? procedure?)]
  ;; library-linker : the runtime library of a library over each data given, what does not depend
  ;; on the data (translations, parameter defaults, value sets' vocabularies) worked out once
  [library-linker (->* (cql-library?)
                       (#:resolver procedure? #:valuesets procedure? #:parameters hash?
                        #:offset (or/c exact-integer? #f))
                       (-> procedure? rlib?))]
  ;; library-elm : the translation a run of this library uses (made once for the library over
  ;; the same includes; a definition that does not translate raises its error when evaluated)
  [library-elm (->* (cql-library?) (#:resolver procedure?) elm-library?)]
  ;; elm-linker : a library given as its ELM over each data given; an include is what the procedure
  ;; answers for its name and version, else a library the engine ships
  [elm-linker (->* (elm-library? (-> string? (or/c string? #f) (or/c elm-library? #f)))
                   (#:valuesets procedure? #:parameters hash? #:offset (or/c exact-integer? #f))
                   procedure?)]
  [load-runtime-library (->* (cql-library?)
                             (#:resolver procedure? #:data procedure? #:valuesets procedure? #:parameters hash?
                              #:offset (or/c exact-integer? #f))
                             rlib?)]
  ;; link-runtime-library : the runtime library of a TRANSLATED library and the translated libraries
  ;; its includes resolved to (an Included is (list name version elm-library): the name and version
  ;; an include asks for, and what answers it; an include not among them is a library the engine
  ;; ships) — no CQL text is read or translated
  [link-runtime-library (->* (elm-library? (listof (list/c string? (or/c string? #f) elm-library?)))
                             (#:data procedure? #:valuesets procedure? #:parameters hash?
                              #:offset (or/c exact-integer? #f))
                             rlib?)]
  ;; library-translation : a library and the directory its includes are found in (and the resolver
  ;; over that directory, when the caller has one) -> (values Includeds files): every library its
  ;; includes reach that the engine does not ship, translated, and the files the includes were read
  ;; from — what a `#lang cql` module keeps when it is built, and what it is rebuilt for
  [library-translation  (->* (cql-library? (or/c path-string? #f)) (procedure?)
                             (values (listof (list/c string? (or/c string? #f) elm-library?)) (listof path?)))]
  ;; evaluate-translated : the named defines of a translated library over these resources
  [evaluate-translated  (->* (elm-library? (listof (list/c string? (or/c string? #f) elm-library?)) (listof string?)
                                           (listof hash?))
                             (#:parameters hash? #:valuesets (listof (or/c hash? list?)) #:offset (or/c exact-integer? #f))
                             hash?)]
  ;; resources->data : Resources -> (class-name model -> (listof jsexpr))   the retrieve source: a
  ;; class's records, scoped to the context patient by that model
  [resources->data      (->* ((or/c (listof hash?) hash?)) (#:patient-context? boolean?) (-> string? model? (listof hash?)))]
  ;; patient-data : (class-name -> records) patient-key -> (class-name model -> records)   every record
  ;; of a class, scoped to one patient by the model's relationships (the records read once per class)
  [patient-data         (-> procedure? string? (-> string? model? (listof hash?)))]
  ;; patients-data : the same for every patient of a run, a class's records sorted to their patients once
  [patients-data        (-> procedure? (-> string? (-> string? model? (listof hash?))))]
  ;; patient-class : model -> (values class-name key-element) | (values #f #f)   the Patient context's
  ;; class (its unqualified name, as data names it) and the element that keys it
  [patient-class        (-> model? (values (or/c string? #f) (or/c string? #f)))]
  [valuesets->terminology (-> (listof (or/c hash? list?)) procedure?)]
  [measure-populations  (-> hash? rlib? (hash/c string? exact-nonnegative-integer?))]
  [measure-group-populations (-> hash? rlib? (listof (hash/c string? exact-nonnegative-integer?)))]
  ;; group-populations/by : a Measure.group and whether a population's criteria (its Expression)
  ;; holds for the subject -> the subject's populations (proportion scoring)
  [group-populations/by (-> hash? (-> hash? any/c) (hash/c string? exact-nonnegative-integer?))]
  ;; truthy? : a population definition's value -> is the subject in it (true, or a list of something)
  [truthy? (-> any/c boolean?)]
  [read-json-files      (-> path-string? (listof hash?))]
  ;; bundled-library : name version|#f -> cql-library|#f   a library the engine ships (libraries/:
  ;; <name>-<version>.cql when that version is there, else <name>.cql), as the engine's build parsed
  ;; it — what a CLI run or a workspace includes without supplying it. Its translation was made by
  ;; that build too: nothing is read, parsed or translated here.
  [bundled-library      (-> (or/c symbol? string?) (or/c string? #f) (or/c cql-library? #f))]
  ;; directory-resolver : dir|#f -> (name version -> cql-library|#f)   <Name>.cql in dir, else a
  ;; bundled library — how a CLI run and a #lang cql module find their includes
  [directory-resolver   (-> (or/c path-string? #f) procedure?)]
  ;; cql-value : string [#:offset minutes] -> CqlValue   a CQL expression's value with no data or
  ;; library (a parameter's value: "Interval[@2024-01-01T00:00:00Z, @2025-01-01T00:00:00Z)");
  ;; raises exn:fail with the parse or translation error
  [cql-value            (->* (string?) (#:offset (or/c exact-integer? #f)) any/c)]
  ;; evaluate-library : the library over these resources -> define-name -> value (every define)
  [evaluate-library     (->* (cql-library? (listof hash?))
                             (#:parameters hash? #:valuesets (listof (or/c hash? list?)) #:offset (or/c exact-integer? #f)
                              #:resolver procedure?)
                             hash?)])
 rlib-value)

;; load-runtime-library : cql-library … -> rlib   compiles the library and (recursively, once each)
;; the libraries it includes, binding include aliases to their runtime libraries
(define (load-runtime-library lib #:resolver [resolver (lambda (n v) #f)] #:data [data (lambda (t) '())]
                              #:valuesets [valuesets (lambda (u) #f)] #:parameters [params (hash)]
                              #:offset [offset #f])
  ((library-linker lib #:resolver resolver #:valuesets valuesets #:parameters params #:offset offset) data))

;; library-linker : cql-library … -> (Data -> rlib)   the runtime library of one library over each
;; patient's data in turn. What depends only on the library, its includes, the value sets and the
;; parameters is worked out once — the translations, the parameters' defaults, each value set's
;; vocabulary — and each call makes a runtime of the data and links the libraries over it. Asked
;; patient by patient, load-runtime-library did all of it again for every patient (a third of a
;; population's time).
(define (library-linker lib #:resolver [resolver (lambda (n v) #f)] #:valuesets [valuesets (lambda (u) #f)]
                        #:parameters [params (hash)] #:offset [offset #f])
  (define translate (translator resolver))
  ;; an include of a translated library, as the source it resolves to translates
  (define (included i)
    (define name (elm-include-path i))
    (translate (or (resolver (string->symbol name) (elm-include-version i))
                   (error 'cql-run "library ~a not found" name))))
  (linker (translate lib) included valuesets params offset))

;; link-runtime-library : elm-library (listof Included) … -> rlib
(define (link-runtime-library elm includeds #:data [data (lambda (t) '())] #:valuesets [valuesets (lambda (u) #f)]
                              #:parameters [params (hash)] #:offset [offset #f])
  (define by-request (for/hash ([i (in-list includeds)]) (values (cons (car i) (cadr i)) (caddr i))))
  (define (included i)
    (define name (elm-include-path i))
    (define version (elm-include-version i))
    (or (hash-ref by-request (cons name version) #f)
        (shipped:bundled-elm name version)
        (error 'cql-run "library ~a not found" name)))
  ((linker elm included valuesets params offset) data))

;; elm-linker : elm-library (name version -> elm-library|#f) … -> (Data -> rlib)   a library given as
;; its ELM (read from a Library's application/elm+json, cql/elm/read), over each data given: each
;; include is what `included` answers for it — its ELM, read or translated, the same object each
;; time it is asked — else the library of that name the engine ships
(define (elm-linker elm included #:valuesets [valuesets (lambda (u) #f)] #:parameters [params (hash)]
                    #:offset [offset #f])
  ;; an include's path may be the library's name under its namespace (`<namespace uri>/<name>`, as
  ;; the reference translator writes it when a namespace is in force): `included` is asked the path
  ;; as written, the engine's own libraries the name
  (define (answer i)
    (define path (elm-include-path i))
    (define version (elm-include-version i))
    (or (included path version)
        (shipped:bundled-elm (last (string-split path "/")) version)
        (error 'cql-run "library ~a not found" path)))
  (linker elm answer valuesets params offset))

;; linker : elm-library (elm-include -> elm-library) valuesets params offset -> (Data -> rlib)
;; the library's runtime library over each data given: each include's alias bound to the runtime
;; library of what answers it, every translated library made once a link (by its own name and
;; version). What answers each include, the parameters and the value sets' vocabularies are found
;; once for every link.
;; offset: the evaluation request's timezone offset in minutes (DateTimes written without one take it)
(define (linker main included valuesets params offset)
  ;; a parameter of an included library that the evaluation gives no value and that has no default
  ;; of its own takes the main library's default of that name, the way a measure evaluator passes
  ;; the evaluation's parameters to every library (an include often declares "Measurement Period"
  ;; without a default). An include's OWN default stands before the main library's: a default is
  ;; the library's word for "no value was given", which another library's default is not.
  (define main-defaults
    (parameterize ([current-evaluation-offset offset])
      (for/hash ([p (in-list (elm-library-parameters main))]
                 #:when (elm-parameter-def-default p)
                 #:unless (hash-has-key? params (elm-parameter-def-name p)))
        (values (elm-parameter-def-name p) (eval-elm (elm-parameter-def-default p) (make-ienv))))))
  (define answers (make-hasheq))                   ; elm-include -> elm-library
  (define (answer i) (hash-ref! answers i (lambda () (included i))))
  (define vocabularies (make-hash))                ; shared by every runtime over `valuesets`
  ;; a library is linked once a runtime, whichever include reaches it: it is known by its name and
  ;; version, which stand as one object found from the library by identity (the text was hashed for
  ;; every include of every library of every patient)
  (define names (make-hash))                       ; (cons id version) -> the object standing for it
  (define name-of (make-hasheq))                   ; elm-library -> that object
  (define (linked-name elm)
    (or (hash-ref name-of elm #f)
        (let ([n (hash-ref! names (cons (elm-library-id elm) (elm-library-version elm)) (lambda () (box #f)))])
          (hash-set! name-of elm n)
          n)))
  (lambda (data)
    (define rt (runtime data valuesets offset #:vocabularies vocabularies))
    (define memo (make-hasheq))
    (define (build elm)
      (hash-ref! memo (linked-name elm)
                 (lambda ()
                   (define included (for/list ([i (in-list (elm-library-includes elm))]) (build (answer i))))
                   (make-rlib elm
                              (for/hash ([i (in-list (elm-library-includes elm))] [rl (in-list included)])
                                (values (elm-include-local-id i) rl))
                              rt params #:included included #:fallbacks main-defaults))))
    (build main)))

;; include-closure : resolver -> (cql-library -> (listof cql-library|#f))   what a library's
;; translation reads besides its own text: the libraries its includes resolve to, and theirs, depth
;; first (#f: an include that is not found; a cycle adds nothing)
(define (include-closure resolver)
  (define closures (make-hasheq))
  (define (closure ast)
    (hash-ref! closures ast
               (lambda ()
                 (hash-set! closures ast '())
                 (append* (for/list ([d (in-list (cql-library-defs ast))] #:when (cql-include? d))
                            (define src (resolver (cql-include-lib d) (cql-include-version d)))
                            (cons src (if src (closure src) '())))))))
  closure)

;; translator : resolver -> (cql-library -> elm-library)   a library translated, once for the same
;; library over the same includes (the libraries its includes resolve to, and theirs)
(define (translator resolver)
  (define closure (include-closure resolver))
  ;; a library whose definitions partly fail to translate still runs: a failed definition raises its
  ;; error when evaluated (a library that does not translate at all is an error here)
  (define (translate* ast)
    (parameterize ([current-library-resolver resolver])
      (let-values ([(elm errors) (compile-library/partial ast)])
        (or elm
            (error 'cql-run "~a: ~a" (cql-library-id ast)
                   (let ([e (car errors)]) (if (cql-error? e) (cql-error-string e) e)))))))
  (lambda (ast)
    (define includes (closure ast))
    (define hit (hash-ref compiled-libraries ast #f))
    (cond [(and hit (same-libraries? (translation-includes hit) includes)) (translation-elm hit)]
          [else (define elm (translate* ast))
                (hash-set! compiled-libraries ast (translation elm includes))
                elm])))

(define (library-elm lib #:resolver [resolver (lambda (n v) #f)]) ((translator resolver) lib))

;; library-translation : cql-library dir|#f [resolver] -> (values (listof Included) (listof path))
;; every include the library reaches (its own, and those of what they resolve to), each (name,
;; version) asked for once. What an include resolves to is translated as a run translates it and
;; kept — unless it is a library the engine ships, whose translation the engine holds
;; (link-runtime-library finds it there) — and the file it was read from is listed either way: the
;; includer's own translation was typed by it. An include nothing answers is left out: the library's
;; own translation has said so.
(define (library-translation lib dir [resolver (directory-resolver dir)])
  (define translate (translator resolver))
  (define seen (make-hash))                  ; (name . version) -> #t, in the order met
  (define (with-file file files) (if (and file (not (member file files))) (cons file files) files))
  (define-values (includeds files)
    (let walk ([ast lib] [includeds '()] [files '()])
      (for/fold ([includeds includeds] [files files])
                ([d (in-list (cql-library-defs ast))]
                 #:when (cql-include? d)
                 #:unless (hash-ref seen (cons (cql-include-lib d) (cql-include-version d)) #f))
        (define name (symbol->string (cql-include-lib d)))
        (define version (cql-include-version d))
        (hash-set! seen (cons (cql-include-lib d) version) #t)
        (define src (resolver (cql-include-lib d) version))
        (cond
          [(not src) (values includeds files)]
          ;; a shipped library is the same object whoever asks: its includes are shipped ones too
          [(eq? src (shipped:bundled-library name version))
           (values includeds (with-file (shipped:bundled-file name version) files))]
          [else (walk src
                      (cons (list name version (translate src)) includeds)
                      (with-file (file-beside dir name) files))]))))
  (values (reverse includeds) (reverse files)))

;; evaluate-translated : elm-library (listof Included) (listof name) resources … -> (hash name -> value)
(define (evaluate-translated elm includeds names resources #:parameters [params (hash)] #:valuesets [vss '()]
                             #:offset [offset #f])
  (define rl (link-runtime-library elm includeds #:data (resources->data resources) #:parameters params
                                   #:valuesets (valuesets->terminology vss) #:offset offset))
  (for/hash ([name (in-list names)]) (values name (rlib-value rl name))))

;; caching-resolver : (name version -> cql-library|#f) -> (name version -> cql-library|#f)
(define (caching-resolver resolver)
  (define memo (make-hash))
  (lambda (name version) (hash-ref! memo (cons name version) (lambda () (resolver name version)))))

;; compiled ELM by library AST (parse-cql memoises ASTs by source text, so the same CQL is the same
;; object): evaluating a measure for many patients compiles each library once.
;; A Translation is (translation elm includes): a library's ELM and the libraries its includes
;; resolved to when it was translated (its include closure). The ELM is typed by them — which
;; overload a call names, which conversions an operand gets — so it is the library's translation only
;; while they are the same: an included library edited between two runs of a server (the includer's
;; own text unchanged) used to leave the includer running ELM typed by the old one.
(struct translation (elm includes))
(define compiled-libraries (make-weak-hasheq))
;; same-libraries? : (listof cql-library|#f) (listof cql-library|#f) -> boolean   the same objects, in order
(define (same-libraries? a b) (and (= (length a) (length b)) (andmap eq? a b)))

;; resources->data : Resources [#:patient-context?] -> (class-name model -> (listof jsexpr))
;; Patient context: when the data holds exactly one record of the model's Patient context class, a
;; record that references a patient through any of its relationships to that context (the model's
;; Patient compartment: an Observation's subject or performer, a Coverage's beneficiary, subscriber,
;; policyHolder or payor) is that patient's only when one of them is this patient; a record that
;; references no patient is everyone's.
(define (resources->data rs #:patient-context? [ctx? #t])
  (define flat (if (hash? rs) #f (append-map records-in rs)))
  (define memo (make-hash))
  ;; the records by their class, once a model: class -> (listof (cons position record)), in order
  (define by-class (make-hasheq))
  (define (classes-of m)
    (hash-ref! by-class m
               (lambda ()
                 (define h (make-hash))
                 (for ([r (in-list flat)] [i (in-naturals)])
                   (define t (record-type-name m r))
                   (when t (hash-update! h t (lambda (es) (cons (cons i r) es)) '())))
                 (for/hash ([(t es) (in-hash h)]) (values t (reverse es))))))
  (define (records-of m type)
    (cond [(hash? rs) (hash-ref rs type (hash-ref rs (string->symbol type) '()))]
          [else (define want (string-append (model-name m) "." type))
                ;; a record of the class or of a subclass (a QDM PositiveX record answers X), in order
                (define lists (for/list ([(t es) (in-hash (classes-of m))]
                                         #:when (or (equal? t want) (model-subtype? m t want)))
                                es))
                (map cdr (if (and (pair? lists) (null? (cdr lists)))
                             (car lists)
                             (sort (append* lists) < #:key car)))]))
  ;; the patient's key and the test of a record being theirs, once a model (not once a class asked)
  (define contexts (make-hasheq))
  (define (in-context m)
    (hash-ref! contexts m (lambda () (in-patient-context m (single-patient m (lambda (t) (records-of m t)))))))
  (lambda (type m)
    (hash-ref! memo (cons type m)
               (lambda ()
                 (define rs* (records-of m type))
                 (if ctx? (filter (in-context m) rs*) rs*)))))

;; records-in : json -> (listof record)   a Bundle's resources, a cqm-models QDM patient document's
;; patient and data elements (cqm.rkt), else the record itself
(define (records-in r)
  (if (and (hash? r) (or (hash? (hash-ref r 'qdmPatient #f)) (list? (hash-ref r 'dataElements #f))))
      (cqm-patient-records r)
      (bundle-resources r)))

;; single-patient : model (class-name -> records) -> key|#f   the patient's key when the data holds one
(define (single-patient m records-of)
  (define-values (pclass key) (patient-class m))
  (define patients (if pclass (records-of pclass) '()))
  (and (= 1 (length patients)) (key-string (hash-ref (car patients) (string->symbol key) #f))))

(define (patient-class m)
  (define ctx (model-context m "Patient"))
  (if ctx (values (local-name (context-info-type ctx)) (context-info-key-element ctx)) (values #f #f)))

;; patients-data : (class-name -> records) -> (patient-key -> (class-name model -> records))
;; Each patient's records of a class, with the class's records sorted to their patients ONCE for all
;; of them (`scope-records`): asked patient by patient, every record of a class was held to every
;; patient (200 patients and 1,000 observations: 200,000 walks of a record's references, 1.4 s of a
;; 1.4 s run).
(define (patients-data all-of)
  (define scopes (make-hash))                      ; (cons class-name model) -> Scope
  (define (scope-of type m) (hash-ref! scopes (cons type m) (lambda () (scope-records m type (all-of type)))))
  (lambda (pid)
    (define memo (make-hash))
    (lambda (type m) (hash-ref! memo (cons type m) (lambda () (scope-ref (scope-of type m) pid))))))

;; patient-data : (class-name -> records) patient-key -> (class-name model -> records)
(define (patient-data all-of pid) ((patients-data all-of) pid))

;; A Scope is (scope own everyone): a class's records by the patient each is in the context of —
;; `own` : patient key -> (listof (cons position record)), `everyone` the records that are every
;; patient's — each list in the records' own order (ascending position).
(struct scope (own everyone))

;; scope-records : model class-name records -> Scope
;; a record of the Patient context class is the patient's whose key it has; any other is sorted by
;; `patient-reach`
(define (scope-records m type rs)
  (define-values (pclass key) (patient-class m))
  (define own (make-hash))
  (define (add! pid entry) (hash-update! own pid (lambda (es) (cons entry es)) '()))
  (define everyone
    (cond
      [(equal? type pclass)
       (for ([r (in-list rs)] [i (in-naturals)])
         (define k (key-string (hash-ref r (string->symbol key) #f)))
         (when k (add! k (cons i r))))
       '()]
      [else
       (define reach (patient-reach m))
       (for/fold ([everyone '()] #:result (reverse everyone)) ([r (in-list rs)] [i (in-naturals)])
         (define to (reach r))
         (cond [(eq? to 'everyone) (cons (cons i r) everyone)]
               [else (for ([pid (in-list (remove-duplicates to))]) (add! pid (cons i r)))
                     everyone]))]))
  (scope (for/hash ([(pid es) (in-hash own)]) (values pid (reverse es))) everyone))

;; scope-ref : Scope patient-key -> records   the patient's records and everyone's, in the records' order
(define (scope-ref s pid)
  (let merge ([a (hash-ref (scope-own s) pid '())] [b (scope-everyone s)])
    (cond [(null? a) (map cdr b)]
          [(null? b) (map cdr a)]
          [(< (caar a) (caar b)) (cons (cdar a) (merge (cdr a) b))]
          [else (cons (cdar b) (merge a (cdr b)))])))

;; A Reach is 'everyone | (listof patient-key): the patients a record is in the context of — every
;; patient's (a record of the context class itself, or one that names no patient), else those its
;; relationships to the Patient context name.
;; patient-reach : model -> (record -> Reach)
(define (patient-reach m #:read-json? [read-json? #t])
  (define ctx (model-context m "Patient"))
  (define ctype (and ctx (context-info-type ctx)))
  (define local (and ctype (local-name ctype)))
  (define rep (model-representation m))
  (define steps (make-hash))                       ; a relationship's path -> its steps
  (define (steps-of p) (hash-ref! steps p (lambda () (string-split p "."))))
  ;; a class's relationship paths read from the JSON, once a class: #f when any path is not one the
  ;; model fixes the shape of (json-path-reader), and then every record of it is read generically
  (define readers (make-hash))                     ; class -> (listof reader) | #f
  (define relationships (make-hash))               ; class -> its paths to the Patient context
  (define (readers-of type paths)
    (and read-json?
         (hash-ref! readers type
                    (lambda () (let ([rs (for/list ([p (in-list paths)]) (json-path-reader m type (steps-of p)))])
                                 (and (andmap values rs) rs))))))
  (define (generic r paths)
    (for*/list ([p (in-list paths)] [v (in-list (values-at (record->node m r) (steps-of p)))])
      (if (model-node? v) (model-node-data v) v)))
  (lambda (r)
    (define type (record-type-name m r))
    (define paths (if type (hash-ref! relationships type (lambda () (model-relationships m type "Patient"))) '()))
    (define rs (readers-of type paths))
    (define found (if rs
                      (let ([vss (for/list ([rd (in-list rs)]) (rd r))])
                        (if (memq 'unshaped vss) (generic r paths) (append* vss)))
                      (generic r paths)))
    (define keys (for*/list ([v (in-list found)] [k (in-value (reference-key rep v))] #:when k) k))
    (if (or (equal? type ctype) (null? keys))
        'everyone
        (for/list ([k (in-list keys)] #:when (or (not (car k)) (equal? (car k) local))) (cdr k)))))

;; in-patient-context : model key|#f -> (record -> boolean)
(define (in-patient-context m pid)
  (cond
    [(not pid) (lambda (r) #t)]
    [else
     (define reach (patient-reach m))
     (lambda (r) (let ([to (reach r)]) (or (eq? to 'everyone) (and (member pid to) #t))))]))
(define (local-name t) (let ([x (regexp-match #rx"[.]([^.]+)$" t)]) (if x (cadr x) t)))
(define (key-string v) (cond [(string? v) v] [(exact-integer? v) (number->string v)] [else #f]))
;; values-at : node steps -> (listof value)   the element values along a path, lists fanned out
(define (values-at v steps)
  (cond [(null? steps) (if (list? v) v (list v))]
        [(list? v) (append-map (lambda (x) (values-at x steps)) v)]
        [(model-node? v) (with-handlers ([exn:fail? (lambda (_) '())]) (values-at (node-property v (car steps)) (cdr steps)))]
        [else '()]))

;; valuesets->terminology : (listof ValueSet jsexpr | list of them) -> (url -> (hash (cons system code) -> #t) | #f)
;; from each value set's expansion (else its enumerated compose concepts)
(define (valuesets->terminology vss0)
  ;; a list of value sets may arrive as one JSON array (cqm-models' value_sets.json)
  (define vss (map cqm-value-set->fhir (filter hash? (append-map (lambda (v) (if (list? v) v (list v))) vss0))))
  ;; the value sets by url (the last of a url, as before); a value set's members are read the first
  ;; time it is asked for: a measure asks a few of the hundreds a content carries
  (define by-url-vs (for/hash ([v (in-list vss)] #:when (hash-ref v 'url #f)) (values (hash-ref v 'url) v)))
  (define (members v)
    (define from-expansion
      (for/list ([c (in-list (hash-ref (hash-ref v 'expansion (hash)) 'contains '()))])
        (cons (hash-ref c 'system #f) (hash-ref c 'code #f))))
    (define from-compose
      (for*/list ([inc (in-list (hash-ref (hash-ref v 'compose (hash)) 'include '()))]
                  [c (in-list (hash-ref inc 'concept '()))])
        (cons (hash-ref inc 'system #f) (hash-ref c 'code #f))))
    (for/hash ([p (in-list (if (pair? from-expansion) from-expansion from-compose))]) (values p #t)))
  ;; by url (a |version is ignored), memoised: membership asks for every value set of every patient
  (define by-url (make-hash))
  (lambda (url) (hash-ref! by-url url (lambda () (let ([v (hash-ref by-url-vs (car (string-split url "|")) #f)]) (and v (members v)))))))

;; cqm-value-set->fhir : jsexpr -> jsexpr   a value set in cqm-models' shape ({oid, version, concepts:
;; [{code, code_system_oid, display_name}]}, as Bonnie and cqm-execution carry them) in the url +
;; expansion shape read above: url urn:oid:<oid>, systems urn:oid:<code_system_oid> (QDM libraries
;; declare both as urn:oid: urls); any other value is returned as it is
(define (cqm-value-set->fhir v)
  (if (and (string? (hash-ref v 'oid #f)) (list? (hash-ref v 'concepts #f)) (not (hash-ref v 'url #f)))
      (hasheq 'url (string-append "urn:oid:" (hash-ref v 'oid))
              'expansion (hasheq 'contains
                                 (for/list ([c (in-list (hash-ref v 'concepts))])
                                   (hasheq 'system (string-append "urn:oid:" (hash-ref c 'code_system_oid ""))
                                           'code (hash-ref c 'code #f)))))
      v))

(define (cql-value text #:offset [offset #f])
  (define p (parse-cql-expr text))
  (unless (ok? p) (error 'cql-value "~a" (cql-error-string (err-error p))))
  (define c (compile-expr (ok-value p)))
  (unless (ok? c) (error 'cql-value "~a" (cql-error-string (err-error c))))
  (parameterize ([current-evaluation-offset offset]) (eval-elm (ok-value c) (make-ienv))))

;; directory-resolver : dir|#f -> resolver   <Name>.cql in dir when it is there and parses, else a
;; library the engine ships
(define (directory-resolver dir)
  (caching-resolver
   (lambda (name version)
     (define f (file-beside dir name))
     (or (and f (read-library f))
         (bundled-library name version)))))
;; file-beside : dir|#f name -> path|#f   <Name>.cql in dir (a complete path), when there is one
(define (file-beside dir name)
  (define f (and dir (simplify-path (path->complete-path (build-path dir (format "~a.cql" name))))))
  (and f (file-exists? f) f))
;; read-library : path -> cql-library|#f   the file's library, #f when it does not parse
(define (read-library f) (let ([r (parse-cql (file->string f))]) (and (ok? r) (ok-value r))))

;; bundled-library : name version|#f -> cql-library|#f   a shipped library, with the translation the
;; engine's build made of it remembered as its translation: `translator` answers it for as long as
;; the library's includes resolve to what they did in that build (the shipped libraries)
(define (bundled-library name version)
  (define n (if (symbol? name) (symbol->string name) name))
  (define ast (shipped:bundled-library n version))
  (when (and ast (not (hash-ref compiled-libraries ast #f)))
    (hash-set! compiled-libraries ast
               (translation (shipped:bundled-elm n version) (shipped-closure ast))))
  ast)
;; shipped-closure : cql-library -> (listof cql-library|#f)   a shipped library's include closure
;; among the shipped libraries
(define shipped-closure
  (include-closure (lambda (name version) (shipped:bundled-library (symbol->string name) version))))

;; read-json-files : dir -> (listof jsexpr)   every *.json under dir (MeasureReports excluded); a file
;; holding a JSON array gives its objects
(define (read-json-files dir)
  (for/list ([f (in-directory dir)]
             #:when (regexp-match? #rx"[.]json$" (path->string f))
             #:unless (regexp-match? #rx"(?i:measurereport)" (path->string f))
             [j (in-list (let ([x (call-with-input-file f read-json)]) (if (list? x) x (list x))))]   ; an array file: its objects
             #:when (hash? j))
    j))

;; measure-group-populations : Measure jsexpr rlib -> (listof (hash code -> 0|1))   one patient, one
;; hash per Measure.group (a measure may have several: BCS-E's general and Medicare groups share
;; population codes with different criteria)
(define (measure-group-populations measure rl)
  (for/list ([g (in-list (hash-ref measure 'group '()))]) (group-populations g rl)))

;; measure-populations : Measure jsexpr rlib -> (hash code -> 0|1)   the first group's populations
(define (measure-populations measure rl)
  (match (hash-ref measure 'group '())
    [(cons g _) (group-populations g rl)]
    ['() (hash)]))

;; group-populations : Measure.group jsexpr rlib -> (hash code -> 0|1)   one patient, proportion
;; scoring (patient-based): IP; denominator ⊆ IP; exclusion ⊆ denominator; numerator ⊆ denominator
;; minus exclusions; exception ⊆ denominator minus exclusions and numerator
(define (group-populations g rl)
  (group-populations/by g (lambda (criteria) (truthy? (rlib-value rl (hash-ref criteria 'expression))))))

;; group-populations/by : Measure.group (Expression -> Any) -> (hash code -> 0|1)   the same, a
;; population's criteria asked of whoever evaluates it (fhir/expression, for a Measure evaluated as
;; an operation)
(define (group-populations/by g criteria-holds?)
  (define crit
    (for/hash ([p (in-list (hash-ref g 'population '()))])
      (values (hash-ref (car (hash-ref (hash-ref p 'code) 'coding)) 'code)
              (hash-ref p 'criteria))))
  (define (holds? code) (let ([e (hash-ref crit code #f)]) (and e (criteria-holds? e) #t)))
  (define ip (holds? "initial-population"))
  (define den (and ip (if (hash-has-key? crit "denominator") (holds? "denominator") #t)))
  (define excl (and den (holds? "denominator-exclusion")))
  (define num (and den (not excl) (holds? "numerator")))
  (define exc (and den (not excl) (not num) (holds? "denominator-exception")))
  (for/hash ([(code _e) (in-hash crit)])
    (values code (if (case code
                       [("initial-population") ip] [("denominator") den] [("denominator-exclusion") excl]
                       [("numerator") num] [("denominator-exception") exc] [else #f])
                     1 0))))
;; a population definition is boolean (patient-based) or a list (non-empty = in)
(define (truthy? v) (or (eq? v #t) (and (pair? v) #t)))

;; evaluate-library : library resources [#:parameters #:valuesets #:offset] -> (hash name -> value)
;; the library run over the given FHIR resources (in a Patient context: the Patient among them and
;; their data), each `define` evaluated — what #lang cql's `evaluate` is
(define (evaluate-library library resources #:parameters [params (hash)] #:valuesets [vss '()] #:offset [offset #f]
                          #:resolver [resolver bundled-library])
  (define rl (load-runtime-library library #:resolver resolver #:data (resources->data resources) #:parameters params
                                   #:valuesets (valuesets->terminology vss) #:offset offset))
  (for/hash ([d (in-list (cql-library-defs library))] #:when (cql-def? d))
    (define name (format "~a" (cql-def-name d)))
    (values name (rlib-value rl name))))

;; ---- living examples ------------------------------------------------------------------------
(module+ test
  (require rackunit)
  ;; a shipped library comes translated: the translator answers the translation the engine's build
  ;; kept (the same object for every resolver that answers the shipped library), and translates
  ;; nothing — under a resolver that answers ANOTHER library for one of its includes it would
  (let ([helpers (bundled-library 'FHIRHelpers "4.0.1")])
    (check-eq? helpers (bundled-library "FHIRHelpers" "3.0.0"))
    (check-eq? ((translator bundled-library) helpers) (shipped:bundled-elm "FHIRHelpers" "4.0.1"))
    (check-eq? ((translator (directory-resolver #f)) helpers) (shipped:bundled-elm "FHIRHelpers" "4.0.1"))
    (check-equal? (shipped-closure helpers) '())
    (check-false (bundled-library "NoSuchLibrary" #f)))
  ;; data: a Bundle flattens; in a Patient context another patient's resources are not retrieved
  (define p1 (hasheq 'resourceType "Patient" 'id "p1"))
  (define mine (hasheq 'resourceType "Observation" 'id "o1" 'subject (hasheq 'reference "Patient/p1")))
  (define theirs (hasheq 'resourceType "Observation" 'id "o2" 'subject (hasheq 'reference "Patient/p2")))
  (define nobodys (hasheq 'resourceType "Observation" 'id "o3"))
  (define bundle (hasheq 'resourceType "Bundle" 'entry (list (hasheq 'resource theirs) (hasheq 'resource nobodys))))
  (define fhir ((dynamic-require 'cql/model/modelinfo 'find-model) "FHIR" "4.0.1"))
  (define data (resources->data (list p1 mine bundle)))
  (check-equal? (map (lambda (r) (hash-ref r 'id)) (data "Observation" fhir)) '("o1" "o3"))
  (check-equal? (map (lambda (r) (hash-ref r 'id)) (data "Patient" fhir)) '("p1"))
  (check-equal? (data "Condition" fhir) '())
  (check-equal? (map (lambda (r) (hash-ref r 'id)) ((resources->data (list p1 mine theirs) #:patient-context? #f) "Observation" fhir))
                '("o1" "o2"))
  ;; an absolute reference to the patient counts as the patient's
  (check-equal? (length ((resources->data (list p1 (hash-set mine 'subject (hasheq 'reference "http://s/fhir/Patient/p1")))) "Observation" fhir)) 1)
  ;; the compartment comes from the model: a Coverage is the patient's through any of its relationships
  (define cov (hasheq 'resourceType "Coverage" 'id "c1" 'beneficiary (hasheq 'reference "Patient/p2") 'subscriber (hasheq 'reference "Patient/p1")))
  (check-equal? (length ((resources->data (list p1 cov)) "Coverage" fhir)) 1)
  (check-equal? (length ((resources->data (list p1 (hash-remove cov 'subscriber))) "Coverage" fhir)) 0)
  ;; every patient of a run: a class's records sorted to their patients once give what holding
  ;; each record to each patient gives (the definition), in the records' order
  (let* ([named (lambda (id . refs) (for/fold ([o (hasheq 'resourceType "Observation" 'id id)]) ([r (in-list refs)] [k '(subject performer)])
                                      (hash-set o k (if (eq? k 'performer) (list (hasheq 'reference r)) (hasheq 'reference r)))))]
         [records (hash "Patient" (list p1 (hasheq 'resourceType "Patient" 'id "p2") (hasheq 'resourceType "Patient"))
                        "Observation" (list (named "a" "Patient/p1") (named "b") (named "c" "Patient/p2") (named "d" "Patient/p1" "Patient/p1")
                                            (named "e" "http://s/fhir/Patient/p2") (named "f" "Patient/p2" "Patient/p1") (named "g" "Group/p1")
                                            (named "h" "p1"))
                        "Coverage" (list cov (hash-remove cov 'subscriber)))]
         [all-of (lambda (type) (hash-ref records type '()))]
         [each (patients-data all-of)])
    (for* ([pid '("p1" "p2" "nobody")] [type '("Patient" "Observation" "Coverage" "Condition")])
      (check-equal? ((each pid) type fhir)
                    (if (equal? type "Patient")
                        (filter (lambda (r) (equal? (hash-ref r 'id #f) pid)) (all-of type))
                        (filter (in-patient-context fhir pid) (all-of type)))
                    (format "~a of ~a" type pid))
      (check-equal? ((patient-data all-of pid) type fhir) ((each pid) type fhir)))
    (check-equal? (map (lambda (r) (hash-ref r 'id)) ((each "p1") "Observation" fhir)) '("a" "b" "d" "f" "h")))
  ;; a model whose records do not name their class: the data keyed by class name
  (check-equal? ((resources->data (hash "Visit" (list (hasheq 'id "v1"))) #:patient-context? #f) "Visit" fhir) (list (hasheq 'id "v1")))
  ;; terminology: an expansion, else the enumerated compose; |version ignored; unknown -> #f
  (define vs-exp (hasheq 'url "http://x/vs1" 'expansion (hasheq 'contains (list (hasheq 'system "http://x/cs" 'code "a")))))
  (define vs-cmp (hasheq 'url "http://x/vs2" 'compose (hasheq 'include (list (hasheq 'system "http://x/cs" 'concept (list (hasheq 'code "b")))))))
  (define tx (valuesets->terminology (list vs-exp vs-cmp)))
  (check-true (hash-ref (tx "http://x/vs1") (cons "http://x/cs" "a") #f))
  (check-true (hash-ref (tx "http://x/vs2|1.0") (cons "http://x/cs" "b") #f))
  (check-false (hash-ref (tx "http://x/vs2") (cons "http://x/cs" "a") #f))
  (check-false (tx "http://x/none"))
  (check-true (truthy? (list 1))) (check-false (truthy? '())) (check-false (truthy? #f))
  ;; a library is translated again when a library it includes is another one: Main's call names the
  ;; overload by its argument's type, which is Lib's to say (it kept calling F(Integer) after Lib's
  ;; "V" became a Decimal, and answered 'int')
  (define main (ok-value (parse-cql "library Main\ninclude Lib called L\ndefine R: L.F(L.\"V\")\n")))
  (define (lib-with v)
    (ok-value (parse-cql (format "library Lib\ndefine \"V\": ~a\ndefine function F(x Integer): 'int'\ndefine function F(x Decimal): 'dec'\n" v))))
  (define (run-main lib) (rlib-value (load-runtime-library main #:resolver (lambda (n v) (and (eq? n 'Lib) lib))) "R"))
  (check-equal? (run-main (lib-with "1")) "int")
  (check-equal? (run-main (lib-with "1.5")) "dec")
  (check-equal? (run-main (lib-with "1")) "int")
  ;; a caching resolver asks the underlying one once per (name, version)
  (define asked 0)
  (define r (caching-resolver (lambda (n v) (set! asked (add1 asked)) (and (eq? n 'A) 'library-a))))
  (check-equal? (list (r 'A "1") (r 'A "1") (r 'B "1") (r 'B "1")) '(library-a library-a #f #f))
  (check-equal? asked 2))

;; patient-reach with and without the relationship paths read from the JSON, for the test that holds
;; the two to the same reach
(module+ reach (provide patient-reach))
