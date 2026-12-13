#lang racket/base

;;; modelinfo.rkt — the data models a CQL library's `using` names, as the translator sees them.
;;;
;;; A model (from a ModelInfo, see gen-modelinfo.rkt) answers the questions translation asks:
;;;   * what is the type of element `e` on class `T`?            (property typing)
;;;   * is `T` a subtype of `U`?                                  (overloads, choices)
;;;   * how is a model type implicitly converted to a System type? (FHIRHelpers.ToString, ToConcept, …)
;;;   * which classes are retrievable, by which code path, under which profile url?  (Retrieve)
;;;   * what does `context Patient` mean?                         (the implicit context definition)
;;;
;;; A CType (the compiler's type descriptor, shared with compile.rkt) is one of:
;;;   - "Integer" | "String" | …     a System type, by simple name
;;;   - "FHIR.Encounter" | …         a model type, namespace-qualified
;;;   - "Any"                        unknown
;;;   - (list-ctype CType) | (interval-ctype CType)      (vector 'list CType) | (vector 'interval CType)
;;;   - (choice-ctype (listof CType))                     (vector 'choice (listof CType))
;;;   - (tuple-ctype (listof (cons symbol CType)))        (vector 'tuple (listof (cons symbol CType)))
;;; The vectors are the representation (equal? compares them, the harnesses print them); the
;;; constructors, predicates and accessors below are how code reads and writes them.

(require racket/contract racket/match racket/runtime-path racket/list racket/string racket/promise)

;; ---- CType ----------------------------------------------------------------------------------
(provide list-ctype interval-ctype choice-ctype tuple-ctype
         list-ctype? interval-ctype? choice-ctype? tuple-ctype? compound-ctype?
         ctype-element choice-members tuple-fields ctype->string)
;; list-ctype / interval-ctype : CType -> CType ; choice-ctype : (listof CType) -> CType ;
;; tuple-ctype : (listof (cons symbol CType)) -> CType
(define (list-ctype el) (vector 'list el))
(define (interval-ctype el) (vector 'interval el))
(define (choice-ctype members) (vector 'choice members))
(define (tuple-ctype fields) (vector 'tuple fields))
;; the predicates: one per compound variant, and the compound kinds together
(define (ctype-tag? t tag) (and (vector? t) (eq? (vector-ref t 0) tag)))
(define (list-ctype? t) (ctype-tag? t 'list))
(define (interval-ctype? t) (ctype-tag? t 'interval))
(define (choice-ctype? t) (ctype-tag? t 'choice))
(define (tuple-ctype? t) (ctype-tag? t 'tuple))
(define (compound-ctype? t) (vector? t))
;; ctype-element : CType -> CType | #f   the element type of a list or interval
(define (ctype-element t) (and (or (list-ctype? t) (interval-ctype? t)) (vector-ref t 1)))
;; choice-members : CType -> (listof CType)   a choice's members; any other type is its own one member
(define (choice-members t) (if (choice-ctype? t) (vector-ref t 1) (list t)))
;; tuple-fields : CType -> (listof (cons symbol CType))
(define (tuple-fields t) (if (tuple-ctype? t) (vector-ref t 1) '()))
;; ctype->string : CType -> string   as a CQL author writes it: a named type by its own name (the
;; model's or System's prefix dropped: FHIR.dateTime -> dateTime), compounds in CQL's syntax
(define (ctype->string t)
  (cond [(string? t) (let ([parts (regexp-split #rx"[.]" t)]) (list-ref parts (sub1 (length parts))))]
        [(list-ctype? t) (format "List<~a>" (ctype->string (ctype-element t)))]
        [(interval-ctype? t) (format "Interval<~a>" (ctype->string (ctype-element t)))]
        [(choice-ctype? t) (format "Choice<~a>" (string-join (map ctype->string (choice-members t)) ", "))]
        [(tuple-ctype? t) (format "Tuple { ~a }" (string-join (for/list ([f (in-list (tuple-fields t))]) (format "~a ~a" (car f) (ctype->string (cdr f)))) ", "))]
        [else (format "~a" t)]))

;; ---- models -------------------------------------------------------------------------------
;;; A Model is (model name url version required patient-class birth-date-path classes conversions contexts
;;;                   representation-settings target-url)
;;;   required  : (listof (cons name version))   the models it builds on (QI-Core on FHIR); a class
;;;               it does not have is looked up in them, so its classes may extend theirs
;;;   classes   : hash qualified-name -> ClassInfo
;;;   conversions : hash from-type -> (cons to-CType function-name)   the implicit conversions to System
;;;   contexts  : hash name -> ContextInfo
;;;   target-url : string | #f   a MAPPING model (QI-Core, US Core) is a view over another model: its
;;;               ELM reads that model's data (QI-Core's: FHIR's, http://hl7.org/fhir) through each
;;;               element's `target` mapping, applied when a library is compiled (compile.rkt)
;;;   representation-settings : (listof (cons key value)) | #f   how its data looks (representation.rkt), from
;;;               a `<model file>.representation.rktd` beside the model file; #f: inherited or default
;;; A ClassInfo is (class-info name base identifier label primary-code-path retrievable? elements
;;;                            relationships targets searches target)
;;;   elements      : hash element-name -> CType
;;;   relationships : (listof (cons context-name related-key-element))   how an instance relates to a
;;;                   context (the Patient compartment of FHIR: Observation by subject and performer);
;;;                   the key element is an element, or names one of the class's searches
;;;   searches      : hash search-name -> path   (FHIR's: `patient` -> `subject.where(resolve() is Patient)`)
;;;   targets       : hash element-name -> mapping expression   where the element's value really is
;;;   target        : the target model's class a mapping model's class reads (QI-Core's BodyHeight:
;;;                   Observation), or #f: the class of the same name
;;; A ContextInfo is (context-info name key-element birth-date-element type)
;;; Models come from a registry: the model files shipped here (`shipped-model-files`: FHIR 4.0.1's),
;;; read when a model is first asked for; any registered by a program
;;; (`register-model!`), any a provider makes on request (`current-model-providers`: a workspace makes
;;; one from logical models), and any ModelInfo file in `current-model-directories` (and the
;;; directories named by CQL_MODEL_PATH): `<anything>.xml`, `.xml.gz` or a ModelForm `.rktd`, each
;;; with its representation, when it has one, in `<the same name>.representation.rktd`.

(provide
 (struct-out model) (struct-out class-info) (struct-out context-info)
 (contract-out
  [find-model          (-> string? (or/c string? #f) (or/c model? #f))]
  [find-model-by-url   (-> string? (or/c model? #f))]
  [register-model!     (->* (model?) (#:versions (listof string?)) void?)]
  [installed-models    (-> (listof model?))]
  [current-model-providers   (parameter/c (listof procedure?))]
  [current-model-directories (parameter/c (listof path-string?))]
  [form->model         (->* (list?) ((or/c list? #f)) model?)]
  [load-model          (->* (path-string?) (#:representation (or/c path-string? #f)) model?)]
  [model-required-models (-> model? (listof model?))]
  [model-class         (-> model? string? (or/c class-info? #f))]
  [model-element-type  (-> model? string? string? (or/c any/c #f))]
  [model-element-target (-> model? string? string? (or/c string? #f))]
  [model-subtype?      (-> model? string? string? boolean?)]
  [model-conversion    (-> model? string? (or/c (cons/c any/c string?) #f))]
  [model-context-type  (-> model? string? (or/c string? #f))]
  [model-context       (-> model? string? (or/c context-info? #f))]
  [model-relationships (-> model? string? string? (listof string?))]
  ;; search-path->paths : FHIRPath-ish path -> (listof dotted-path)   the element paths a search
  ;; parameter's expression walks, its filters and functions left out
  [search-path->paths (-> string? (listof string?))]
  [model-resolve-type  (-> model? string? (or/c string? #f))]
  [find-profile-class  (-> string? (or/c (cons/c model? string?) #f))]
  ;; model-profile-pins : model identifier -> (listof (list element value required?))   what the
  ;; profile a class of the model names fixes at its own elements (model/profile-pins.rkt), from
  ;; the `<same name>.pins.rktd` the model file was loaded with; '() when it fixes nothing
  [model-profile-pins  (-> model? string? list?)]
  [set-model-pins!     (-> model? list? void?)]))

(struct class-info (name base identifier label primary-code-path retrievable? elements relationships targets searches target) #:transparent)
(struct context-info (name key-element birth-date-element type) #:transparent)
;; A model is equal only to itself: models are shared (the registry hands out one per name and
;; version), so identity is equality, and hashing or printing one never walks its classes.
(struct model (name url version required patient-class birth-date-path classes conversions contexts representation-settings target-url)
  #:property prop:equal+hash
  (list (lambda (a b rec) (eq? a b)) (lambda (a rec) (eq-hash-code a)) (lambda (a rec) (eq-hash-code a)))
  #:property prop:custom-write
  (lambda (m port mode) (fprintf port "#<model ~a ~a>" (model-name m) (model-version m))))

;; the models shipped with the engine: models.rktd lists each one's name, version, ModelForm file and
;; representation file (or #f) — data, so the engine's code names no model — and each is read the
;; first time it is asked for. The directory is a runtime path, so a standalone build carries it.
(define-runtime-path shipped-dir ".")

;; spec->ctype : TypeSpec -> CType
(define (spec->ctype s)
  (match s
    [(? string? s) (system-simple s)]
    [(list 'list t) (list-ctype (spec->ctype t))]
    [(list 'interval t) (interval-ctype (spec->ctype t))]
    [(list 'choice ts ...) (choice-ctype (map spec->ctype ts))]
    [_ "Any"]))
;; "System.String" -> "String" ; "Interval<System.DateTime>" -> (vector 'interval "DateTime")
(define (system-simple s)
  (cond [(regexp-match #rx"^Interval<(.*)>$" s) => (lambda (m) (interval-ctype (system-simple (cadr m))))]
        [(regexp-match #rx"^List<(.*)>$" s) => (lambda (m) (list-ctype (system-simple (cadr m))))]
        [(regexp-match #rx"^System[.](.*)$" s) => cadr]
        [else s]))

;; form->model : ModelForm (modelinfo-xml.rkt) [representation settings] -> Model   (a form without
;; its `target` clause, or a type without its target, is read as having none)
(define (form->model f [representation #f])
  (match f
    [(list 'model name url version req pat (list 'target target-url) rest ...) (build-model name url version req pat target-url rest representation)]
    [(list 'model name url version req pat rest ...) (build-model name url version req pat #f rest representation)]
    [_ (error 'form->model "not a ModelForm: ~a" (if (pair? f) (car f) f))]))
(define (build-model name url version req pat target-url rest representation)
  (match* (req pat rest)
    [((list 'required reqs ...) (list 'patient patient birth)
      (list (list 'types types ...) (list 'conversions convs ...) (list 'contexts ctxs ...)))
     (model name url version (for/list ([r (in-list reqs)]) (cons (car r) (cadr r))) patient birth
            (for/hash ([t (in-list types)])
              (match t
                [(list 'type n base id label pcp retr elts rels searches target ...)
                 (values n (class-info n base id label pcp retr
                                       (for/hash ([e (in-list elts)]) (values (car e) (spec->ctype (cadr e))))
                                       (for/list ([r (in-list rels)]) (cons (car r) (cadr r)))
                                       (for/hash ([e (in-list elts)] #:when (caddr e)) (values (car e) (caddr e)))
                                       (for/hash ([x (in-list searches)]) (values (car x) (cadr x)))
                                       (and (pair? target) (car target))))]))
            (for/hash ([c (in-list convs)]) (values (car c) (cons (system-simple (cadr c)) (caddr c))))
            (for/hash ([c (in-list ctxs)]) (values (car c) (apply context-info c)))
            representation target-url)]
    [(_ _ _) (error 'form->model "not a ModelForm: model ~a" name)]))
;; load-model : path [#:representation path] -> Model   a ModelForm (.rktd) or ModelInfo (.xml,
;; .xml.gz) file, with its representation: the file given, else `<same name>.representation.rktd`;
;; and with what its profiles fix, when `<same name>.pins.rktd` is there
(define (load-model path #:representation [rep-file #f])
  (define p (if (path? path) (path->string path) path))
  (define form (if (regexp-match? #rx"[.]rktd$" p)
                   (call-with-input-file p read)
                   ((dynamic-require 'cql/model/modelinfo-xml 'read-modelinfo-xml) p)))
  (define sidecar (or rep-file (string-append (regexp-replace #rx"[.](rktd|xml|xml[.]gz)$" p "") ".representation.rktd")))
  (define pins-file (string-append (regexp-replace #rx"[.](rktd|xml|xml[.]gz)$" p "") ".pins.rktd"))
  (define m (form->model form (and (file-exists? sidecar) (call-with-input-file sidecar read))))
  (when (file-exists? pins-file) (set-model-pins! m (call-with-input-file pins-file read)))
  m)

;; what each model's profiles fix: model -> (hash identifier -> (listof Pin)). Beside the model, not
;; in it: a ModelInfo document says nothing of fixed values; they are read from the guide's package.
(define pins-of (make-weak-hasheq))
(define (set-model-pins! m pins)
  (hash-set! pins-of m (for/hash ([p (in-list pins)]) (values (car p) (cdr p)))))
(define (model-profile-pins m identifier)
  (hash-ref (hash-ref pins-of m (hash)) identifier '()))

;; ---- the registry ---------------------------------------------------------------------------
;; (cons name version) -> model | promise ; models by url
(define registry (make-hash))
(define (register-model! m #:versions [aliases '()])
  (for ([v (in-list (cons (model-version m) aliases))]) (hash-set! registry (cons (model-name m) v) m)))
;; the shipped models, entered (unread) the first time the registry is asked
(define shipped-loaded? #f)
(define (load-shipped!)
  (unless shipped-loaded?
    (set! shipped-loaded? #t)
    (for ([e (in-list (call-with-input-file (build-path shipped-dir "models.rktd") read))])
      (match e
        [(list name version url file rep flags ...)
         (define p (delay (load-model (build-path shipped-dir file) #:representation (and rep (build-path shipped-dir rep)))))
         (hash-set! registry (cons name version) p)
         (when (memq 'default flags) (hash-set! default-versions name version))
         (hash-update! shipped-urls url (lambda (ps) (append ps (list p))) '())]))))
(define shipped-urls (make-hash))   ; url -> (listof promise), the shipped models with that url
;; name -> version   the version a `using` without one means, where models.rktd says (FHIR: 4.0.1,
;; though newer FHIR models are shipped); a name with no entry means its newest version
(define default-versions (make-hash))

(define current-model-providers (make-parameter '()))
(define current-model-directories
  (make-parameter (let ([e (getenv "CQL_MODEL_PATH")]) (if e (filter (lambda (s) (not (string=? s ""))) (regexp-split #rx":" e)) '()))))

(define (entry-model e) (if (promise? e) (force e) e))
;; version-key : version-string -> (listof integer|string)   "4.0.10" sorts after "4.0.9"
(define (version-key v) (map (lambda (p) (or (string->number p) p)) (regexp-split #rx"[.]" (or v ""))))
(define (version<? a b)
  (let loop ([a (version-key a)] [b (version-key b)])
    (cond [(null? a) (pair? b)] [(null? b) #f]
          [(and (number? (car a)) (number? (car b)) (not (= (car a) (car b)))) (< (car a) (car b))]
          [(equal? (car a) (car b)) (loop (cdr a) (cdr b))]
          [else (string<? (format "~a" (car a)) (format "~a" (car b)))])))

;; directory-models : -> (listof model)   every model file in the model directories, read once per file
(define file-models (make-hash))
(define (directory-models)
  (for*/list ([d (in-list (current-model-directories))] #:when (directory-exists? d)
              [f (in-list (directory-list d #:build? #t))]
              #:when (regexp-match? #rx"[.](xml|xml[.]gz|rktd)$" (path->string f))
              #:unless (regexp-match? #rx"[.](representation|pins)[.]rktd$" (path->string f))
              [m (in-value (hash-ref! file-models (path->string (simplify-path (path->complete-path f)))
                                      (lambda () (with-handlers ([exn:fail? (lambda (_) #f)]) (load-model f)))))]
              #:when m)
    m))

;; find-model : name version|#f -> model|#f   registered (version #f: the newest), then a provider,
;; then the model directories
(define (find-model name version)
  (load-shipped!)
  (define (newest ms) (and (pair? ms) (argmax* ms)))
  (define (argmax* ms) (for/fold ([best (car ms)]) ([m (in-list (cdr ms))]) (if (version<? (model-version best) (model-version m)) m best)))
  (or (cond [version (let ([e (hash-ref registry (cons name version) #f)]) (and e (entry-model e)))]
            [(hash-ref default-versions name #f)
             => (lambda (v) (entry-model (hash-ref registry (cons name v))))]
            [else (newest (for/list ([(k e) (in-hash registry)] #:when (equal? (car k) name)) (entry-model e)))])
      (for/or ([p (in-list (current-model-providers))]) (p name version))
      (newest (filter (lambda (m) (and (equal? (model-name m) name) (or (not version) (equal? (model-version m) version))))
                      (directory-models)))))

(define (installed-models)
  (load-shipped!)
  (remove-duplicates (append (for/list ([e (in-hash-values registry)]) (entry-model e)) (directory-models)) eq?))

;; find-model-by-url : url -> model|#f   the model a `{url}Type` name belongs to
(define by-url (make-hash))
(define (find-model-by-url url)
  (load-shipped!)
  (or (hash-ref by-url url #f)
      ;; registered models already made, the shipped ones with that url, then every other source
      (let ([m (or (for/or ([e (in-hash-values registry)]) (and (model? e) (equal? (model-url e) url) e))
                   (for/or ([p (in-list (hash-ref shipped-urls url '()))]) (force p))
                   (for/or ([m (in-list (installed-models))]) (and (equal? (model-url m) url) m)))])
        (when m (hash-set! by-url url m))
        m)))

;; find-profile-class : identifier -> (cons model class-name)|#f   the class of an installed MAPPING
;; model (one with a target url) whose identifier is this (a retrieve's templateId: the profile it
;; reads), the newest model first; remembered
(define by-identifier (make-hash))
(define (find-profile-class id)
  (hash-ref! by-identifier id
             (lambda ()
               (for*/first ([m (in-list (reverse (sort (filter model-target-url (installed-models)) version<? #:key model-version)))]
                            [ci (in-hash-values (model-classes m))]
                            #:when (equal? (class-info-identifier ci) id))
                 (cons m (class-info-name ci))))))

;; model-required-models : model -> (listof model)   the models it builds on, found in the registry
;; (remembered once every one is found: a model registered later may yet answer a missing one)
(define required-models (make-weak-hasheq))
(define (model-required-models m)
  (or (hash-ref required-models m #f)
      (let ([found (for*/list ([r (in-list (model-required m))] [x (in-value (find-model (car r) (cdr r)))] #:when x) x)])
        (when (= (length found) (length (model-required m))) (hash-set! required-models m found))
        found)))

;; ---- questions about a model ----------------------------------------------------------------
;; model-class : model qualified-name -> class-info|#f   its own classes, then those of the models it builds on
(define (model-class m name)
  (or (hash-ref (model-classes m) name #f)
      (for/or ([r (in-list (model-required-models m))]) (model-class r name))))

;; model-element-type : model type-name element-name -> CType|#f   searching the base chain
;; (remembered per model; an answer of none only once the models it builds on are all found)
(define element-types (make-weak-hasheq))   ; model -> (cons type elt) -> CType|#f
(define (model-element-type m type elt)
  (define memo (hash-ref! element-types m make-hash))
  (define key (cons type elt))
  (define v (hash-ref memo key absent))
  (if (eq? v absent)
      (let ([t (element-type m type elt)])
        (when (or t (hash-ref required-models m #f) (null? (model-required m))) (hash-set! memo key t))
        t)
      v))
(define absent (string->uninterned-symbol "absent"))
(define (element-type m type elt)
  (let loop ([t type])
    (define ci (and t (model-class m t)))
    (cond [(not ci) #f]
          [(hash-ref (class-info-elements ci) elt #f)]
          [else (loop (class-info-base ci))])))
;; model-element-target : model type-name element-name -> mapping expression|#f   (#f at once for a
;; model none of whose classes, nor those of the models it builds on, maps an element: FHIR's)
(define has-targets (make-weak-hasheq))
(define (model-has-targets? m)
  (hash-ref! has-targets m (lambda () (or (for/or ([ci (in-hash-values (model-classes m))]) (positive? (hash-count (class-info-targets ci))))
                                          (ormap model-has-targets? (model-required-models m))))))
(define (model-element-target m type elt)
  (and (model-has-targets? m) (model-element-target* m type elt)))
(define (model-element-target* m type elt)
  (let loop ([t type])
    (define ci (and t (model-class m t)))
    (cond [(not ci) #f]
          [(hash-has-key? (class-info-elements ci) elt) (hash-ref (class-info-targets ci) elt #f)]
          [else (loop (class-info-base ci))])))

;; model-subtype? : model a b -> boolean   a = b or b is an ancestor of a
(define (model-subtype? m a b)
  (let loop ([t a])
    (cond [(not t) #f]
          [(equal? t b) #t]
          ;; a mapping model's class may rest on a System type (QICore.UnitsOfTime on System.String)
          [(and (string-prefix? t "System.") (equal? (substring t 7) b)) #t]
          [else (define ci (model-class m t)) (and ci (loop (class-info-base ci)))])))

;; model-conversion : model type-name -> (cons to-CType function-name)|#f   its implicit conversion
;; (FHIR.id has none of its own: it converts as its base FHIR.string does)
(define (model-conversion m type)
  (let loop ([t type])
    (cond [(not t) #f]
          [(model-own-conversion m t)]
          [else (define ci (model-class m t)) (and ci (loop (class-info-base ci)))])))
(define (model-own-conversion m t)
  (or (hash-ref (model-conversions m) t #f)
      (for/or ([r (in-list (model-required-models m))]) (model-own-conversion r t))))

;; model-context : model name -> ContextInfo|#f   declared, else inherited; a ModelInfo older than
;; contextInfo (QDM 5.3) has a Patient context all the same: its patient class, keyed by `id`; and a
;; name that is no declared context but IS a class of the model is the context of that class, keyed
;; by its `id` element when it has one (`context Immunization`: the reference translator's rule, and
;; what measures over events are written with)
(define (model-context m name)
  (or (declared-context m name)
      (and (equal? name "Patient") (model-patient-class m) (zero? (hash-count (model-contexts m)))
           (context-info "Patient" "id" (model-birth-date-path m) (model-patient-class m)))
      (class-context m name)))
(define (declared-context m name)
  (or (hash-ref (model-contexts m) name #f)
      (for/or ([r (in-list (model-required-models m))]) (declared-context r name))))
;; class-context : model name -> ContextInfo|#f   the context a class's own name stands for
(define class-contexts (make-weak-hasheq))   ; model -> name -> ContextInfo|#f
(define (class-context m name)
  (define memo (hash-ref! class-contexts m make-hash))
  (hash-ref! memo name
             (lambda ()
               (define qualified (string-append (model-name m) "." name))
               (and (model-class m qualified)
                    (context-info name (and (model-element-type m qualified "id") "id") #f qualified)))))
(define (model-context-type m name) (let ([c (model-context m name)]) (and c (context-info-type c))))

;; model-relationships : model type-name context -> (listof dotted-path)   the paths by which an
;; instance of the type relates to the context (its compartment), up the base chain. A relationship
;; names an element (`subject`), or a search whose path gives the elements (`patient` ->
;; `subject.where(resolve() is Patient)` -> `subject`; `agent.who|entity.what` -> both); a
;; `where(…)` step only narrows by the referenced type, which matching the reference decides anyway.
(define relationships (make-weak-hasheq))   ; model -> (list type ctx) -> paths   (asked for each record)
(define (model-relationships m type ctx)
  (define memo (hash-ref! relationships m make-hash))
  (define key (list type ctx))
  (or (hash-ref memo key #f)
      (let ([ps (relationships-of m type ctx)])
        (when (or (hash-ref required-models m #f) (null? (model-required m))) (hash-set! memo key ps))
        ps)))
(define (relationships-of m type ctx)
  (let loop ([t type])
    (define ci (and t (model-class m t)))
    (cond [(not ci) '()]
          [else (define here (for/list ([r (in-list (class-info-relationships ci))] #:when (equal? (car r) ctx)) (cdr r)))
                (if (pair? here)
                    (remove-duplicates (append-map (lambda (k) (relationship-paths m t k)) here))
                    (loop (class-info-base ci)))])))
(define (relationship-paths m type key)
  (cond [(model-element-type m type key) (list key)]
        [(search-path m type key) => search-path->paths]
        [else (or (for/or ([p (in-list (all-search-paths m type))])
                    (define ps (search-path->paths p))
                    (define hit (filter (lambda (x) (equal? (last (string-split x ".")) key)) ps))
                    (and (pair? hit) hit))
                  (list key))]))
(define (search-path m type name)
  (let loop ([t type])
    (define ci (and t (model-class m t)))
    (and ci (or (hash-ref (class-info-searches ci) name #f) (loop (class-info-base ci))))))
(define (all-search-paths m type)
  (let loop ([t type])
    (define ci (and t (model-class m t)))
    (if ci (append (hash-values (class-info-searches ci)) (loop (class-info-base ci))) '())))
;; search-path->paths : FHIRPath-ish path -> (listof dotted-path)   the element steps, without filters
(define (search-path->paths p)
  (for*/list ([alt (in-list (string-split p "|"))]
              [clean (in-value (string-join (filter (lambda (step) (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" step))
                                                    (string-split (strip-calls (string-trim alt)) "."))
                                            "."))]
              #:unless (string=? clean ""))
    clean))
;; strip-calls : path -> path   every `.name(…)` step removed, its parentheses balanced
(define (strip-calls s)
  (let loop ([cs (string->list s)] [depth 0] [out '()])
    (cond [(null? cs) (regexp-replace* #px"[.]?[A-Za-z_]+\\(\\)" (list->string (reverse out)) "")]
          [(char=? (car cs) #\() (loop (cdr cs) (add1 depth) (if (= depth 0) (cons #\( out) out))]
          [(char=? (car cs) #\)) (loop (cdr cs) (sub1 depth) (if (= depth 1) (cons #\) out) out))]
          [(> depth 0) (loop (cdr cs) depth out)]
          [else (loop (cdr cs) depth (cons (car cs) out))])))

;; model-resolve-type : model name -> qualified-name|#f   "Encounter" or "FHIR.Encounter" ->
;; "FHIR.Encounter"; else a class by its label (QDM's "Encounter, Performed" ->
;; "QDM.PositiveEncounterPerformed"); a retrievable class first when labels repeat
(define (model-resolve-type m name)
  (define q (if (regexp-match? #rx"^[A-Za-z][A-Za-z0-9_]*[.][A-Za-z]" name) name (string-append (model-name m) "." name)))
  (or (and (model-class m q) q)
      (model-class-by-label m name)))
(define labels (make-weak-hasheq))   ; model -> (hash label -> qualified name)
(define (model-class-by-label m label)
  (define table
    (hash-ref! labels m
               (lambda ()
                 (for/fold ([h (hash)]) ([ci (in-list (sort (hash-values (model-classes m)) string<? #:key class-info-name))]
                                         #:when (class-info-label ci))
                   (define l (class-info-label ci))
                   (if (and (hash-has-key? h l) (not (class-info-retrievable? ci))) h (hash-set h l (class-info-name ci)))))))
  (hash-ref table label #f))

(module+ test
  (require rackunit)
  (define m (find-model "FHIR" "4.0.1"))
  (check-equal? (model-url m) "http://hl7.org/fhir")
  (check-equal? (class-info-primary-code-path (model-class m "FHIR.Encounter")) "type")
  (check-equal? (model-element-type m "FHIR.Encounter" "status") "FHIR.EncounterStatus")
  (check-equal? (model-element-type m "FHIR.Encounter" "id") "FHIR.id")          ; inherited from Resource
  (check-equal? (model-element-type m "FHIR.Patient" "name") (vector 'list "FHIR.HumanName"))
  (check-true (choice-ctype? (model-element-type m "FHIR.Observation" "effective")))
  (check-equal? (ctype-element (list-ctype "Integer")) "Integer")
  (check-false (ctype-element "Integer"))
  (check-equal? (choice-members (choice-ctype '("Integer" "String"))) '("Integer" "String"))
  (check-equal? (choice-members "Integer") '("Integer"))
  (check-equal? (tuple-fields (tuple-ctype (list (cons 'a "Integer")))) (list (cons 'a "Integer")))
  (check-true (compound-ctype? (interval-ctype "Date"))) (check-false (compound-ctype? "Date"))
  (check-equal? (model-conversion m "FHIR.EncounterStatus") (cons "String" "FHIRHelpers.ToString"))
  (check-equal? (model-conversion m "FHIR.Period") (cons (vector 'interval "DateTime") "FHIRHelpers.ToInterval"))
  (check-true (model-subtype? m "FHIR.Encounter" "FHIR.Resource"))
  (check-equal? (model-conversion m "FHIR.id") (cons "String" "FHIRHelpers.ToString"))
  (check-equal? (model-resolve-type m "Encounter") "FHIR.Encounter")
  (check-equal? (model-context-type m "Patient") "FHIR.Patient")
  (check-equal? (context-info-birth-date-element (model-context m "Patient")) "birthDate.value")
  ;; the Patient compartment, from the ModelInfo
  (check-equal? (model-relationships m "FHIR.Observation" "Patient") '("subject" "performer"))
  (check-equal? (model-relationships m "FHIR.Encounter" "Patient") '("subject"))            ; by the search `patient`
  (check-equal? (model-relationships m "FHIR.Coverage" "Patient") '("policyHolder" "subscriber" "beneficiary" "payor"))
  (check-equal? (model-relationships m "FHIR.Patient" "Patient") '("link.other"))            ; `other`, through search `link`
  (check-equal? (search-path->paths "agent.who.where(resolve() is Patient)|entity.what.where(resolve() is Patient)") '("agent.who" "entity.what"))
  (check-equal? (find-model "FHIR" #f) m)
  (check-equal? (find-model-by-url "http://hl7.org/fhir") m)
  (check-false (find-model "Nope" "1"))
  ;; a model built on another: its own classes extend FHIR's, which it finds through `required`
  (define ext (form->model '(model "Ext" "http://example.org/ext" "1.0" (required ("FHIR" "4.0.1")) (patient "FHIR.Patient" "birthDate.value")
                                   (types (type "Ext.Visit" "FHIR.Encounter" #f "Visit" "type" #t (("note" "System.String" "%parent.text")) () ()))
                                   (conversions) (contexts))))
  (check-equal? (model-representation-settings m) '((type-key . resourceType) (choice . suffixed) (scalar-element . "value") (reference . typed) (scalar-sibling . "_")
                                                      (choice-suffixes ("FHIR.SimpleQuantity" "Quantity"))))
  (check-equal? (model-element-type ext "Ext.Visit" "status") "FHIR.EncounterStatus")     ; inherited from FHIR
  (check-equal? (model-element-target ext "Ext.Visit" "note") "%parent.text")
  (check-true (model-subtype? ext "Ext.Visit" "FHIR.Resource"))
  (check-equal? (model-relationships ext "Ext.Visit" "Patient") '("subject"))              ; FHIR.Encounter's
  (check-equal? (model-context-type ext "Patient") "FHIR.Patient")
  (check-equal? (model-conversion ext "FHIR.EncounterStatus") (cons "String" "FHIRHelpers.ToString"))
  ;; a provider makes a model on request
  (parameterize ([current-model-providers (list (lambda (n v) (and (equal? n "Ext") ext)))])
    (check-eq? (find-model "Ext" "1.0") ext))
  (check-false (find-model "Ext" "1.0")))
