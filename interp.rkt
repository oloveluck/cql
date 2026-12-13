#lang racket/base

;;; interp.rkt — the ELM interpreter (ELM node -> CQL value).
;;;
;;; CQL is compiled to ELM and then RUN by walking the ELM tree — never evaluated from CQL directly.
;;; This is the ELM analog of fhirpath/eval.rkt's fp-eval: a `match` over the prefab ELM structs,
;;; dispatching binary/n-ary/unary operators on their ELM type string. It reuses the FHIRPath System
;;; primitives (decimal, quantity, temporal, equality) and adds CQL's three-valued null handling.
;;; This interpreter is what drives the conformance harness (compile a CQL expression -> ELM -> run ->
;;; compare to the expected value). It runs ELM two ways with one semantics: `eval-elm`, the tree
;;; walker and the reference, and `compile-elm`, a closure compiler that turns each node into a Racket
;;; closure once, so a library evaluated for many patients does no dispatch on its nodes
;;; (tests/evaluator-test.rkt holds them to identical results). A third route, the default, lowers a
;;; node to the family's Core IR and compiles that (ir/run.rkt, loaded the first time it is asked
;;; for); `current-elm-evaluator` chooses among the three.
;;;
;;; The algebra the operators rest on lives in interp/, one module per concern, each pure and tested
;;; on its own: base.rkt (the error, the numeric tower, three-valued negation, interval bounds),
;;; temporal.rkt (constructors, components, durations, boundaries, date arithmetic), arith.rkt
;;; (Add … Power over numbers, quantities, uncertainty intervals and moments), compare.rkt (ordering,
;;; equality and equivalence, the null-aware list helpers) and interval.rkt (construction, the
;;; relational operators, membership, set operations, collapse/expand, the timing dispatch). This
;;; module keeps the environment and runtime libraries, the evaluator, the operator CATALOGUE
;;; (`def-op!` entries), the query engine, strings, aggregates, navigation and conversions.

(require racket/match racket/runtime-path (for-syntax racket/base)
         racket/contract
         (only-in racket/list take drop last append-map argmax remove-duplicates)
         (only-in racket/string string-split)
         "elm/ast.rkt"
         "value.rkt"
         (only-in "error.rkt" cql-error cql-error?)
         (only-in fhirpath/decimal
                  fp-decimal? parse-decimal integer->decimal decimal->exact decimal->string
                  decimal-add decimal-mul decimal-div decimal-negate)
         (only-in fhirpath/value fp-long fp-long? fp-long-v fp-quantity fp-quantity? fp-quantity-value fp-quantity-unit)
         (only-in fhirpath/quantity make-quantity quantity-add)
         (only-in fhirpath/temporal-ops moment moment? parse-fp-date parse-fp-datetime parse-fp-time)
         "representation.rkt"
         (only-in "model/modelinfo.rkt" find-model find-model-by-url model-name model-url find-profile-class model-element-target
                  model-classes class-info-identifier model-profile-pins)
         (only-in "mapping.rkt" parse-mapping map-call map-path map-field map-filter)
         (only-in "code-path.rkt" resolve-code-path code-path-codes)
         ;; the interpreter's algebra, each a module of its own: the numeric base and errors, the
         ;; temporal semantics, arithmetic, comparison and equality, intervals
         "interp/base.rkt" "interp/temporal.rkt" "interp/arith.rkt" "interp/compare.rkt" "interp/interval.rkt")

(provide (contract-out
          [eval-elm    (-> elm-expr? ienv? cql-value?)]  ; run one ELM expression node -> a CQL value (the tree walker)
          [eval-elm/compiled (-> elm-expr? ienv? cql-value?)] ; the same, through the node's compiled closure
          [run-elm     (-> elm-expr? ienv? cql-value?)]  ; the same, by the evaluator current-elm-evaluator names
          [compile-elm (-> elm-expr? procedure?)]        ; ELM node -> (Env -> CqlValue), compiled once per node
          [current-elm-evaluator (parameter/c (or/c 'tiered 'compiled 'tree 'ir))]
          ;; the work a node is walked for before the Core IR takes it, in walker nodes
          [current-compile-after (parameter/c exact-nonnegative-integer?)]
          [current-code-index? (parameter/c boolean?)]   ; code-filtered retrieves answered from records grouped by code
          ;; generic-codes : a resource and a code property -> its codes by the generic navigation (the
          ;; reference a retrieve's CodePath is held to, tests/code-path-test.rkt)
          [generic-codes (-> model-node? string? (listof cql-code?))]
          [run-library (-> elm-library? hash?)]     ; def-name(string) -> interpreted CqlValue
          [make-ienv   (->* () (#:defs hash? #:operands hash?) ienv?)]
          ;; coded-data : a Data that also answers a class's records by the codes at a property
          ;; (type property codes [model] -> records | #f: a superset of the matches, or not answered)
          [coded-data  (-> procedure? procedure? coded-data?)]
          [coded-data? (-> any/c boolean?)]
          [current-data-reading (parameter/c (or/c #f procedure?))]
          [make-rlib   (->* (elm-library? hash? (or/c runtime? #f) hash?) (#:included (or/c #f (listof rlib?)) #:fallbacks hash?) rlib?)]
          [rlib-value  (-> rlib? string? cql-value?)]
          ;; rlib-eval : one ELM expression in a library's context (its definitions, functions,
          ;; terms and runtime): what an explanation evaluates a definition's parts with
          [rlib-eval   (-> rlib? elm-expr? cql-value?)]
          ;; rlib-call : a library's function applied to values (a measure observation per episode)
          ;; (#:signature: the overload whose operand types are these, as a call the translator wrote)
          [rlib-call   (->* (rlib? string? (listof cql-value?)) (#:signature (or/c #f list?)) cql-value?)]
          ;; aggregate-values : an aggregate operator ("Sum" "Avg" "Median" "Min" "Max" "Count") of
          ;; values, or "Divide" of two: what a measure's score is made with, by the engine's own algebra
          [aggregate-values (-> string? (listof cql-value?) cql-value?)]
          [runtime     (->* (procedure? procedure? (or/c exact-integer? #f)) (#:vocabularies hash?) runtime?)]
          [runtime?    (-> any/c boolean?)]
          [rlib?       (-> any/c boolean?)]
          [ienv?       (-> any/c boolean?)]
          [test-equal? (-> any/c any/c boolean?)]    ; value comparison for the conformance harness
          ;; current-natives? : whether a library function with a native is answered by it (else its
          ;; body runs); register-native-provider! : a thunk answering (listof (cons def Builder))
          [current-natives? (parameter/c boolean?)]
          [register-native-provider! (-> (-> list?) void?)]))

;; ---- interpreter environment ----------------------------------------------
;; defs: name(string) -> promise-of-value ; operands: name(string) -> value ; funcs: name -> elm-function-def ;
;; now: a single evaluation-time moment shared by Now()/Today()/TimeOfDay() so they're self-consistent
(struct ienv (defs operands funcs now lib rt) #:transparent)
(define (make-ienv #:defs [defs (hash)] #:operands [operands (hash)]) (ienv defs operands (hash) (current-moment) #f #f))

;; experiment-off? : string -> boolean   CQL_EXPERIMENT_OFF names the experiments switched off in this
;; process (comma-separated), so two arms of one build can be timed one after the other
(define experiments-off
  (let ([v (getenv "CQL_EXPERIMENT_OFF")]) (if v (string-split v ",") '())))
(define (experiment-off? name) (and (member name experiments-off) #t))
;; current-code-index? : parameter of boolean   whether a code-filtered retrieve answers from the
;; class's records grouped by code (`code-groups`) or filters every record; read once a retrieve, so
;; a test holds the two to the same answers in one process
(define current-code-index? (make-parameter (not (experiment-off? "CODE_INDEX"))))

;; ---- runtime libraries (execution over data) ---------------------------------
;; A Runtime is what a library runs against: `data` : type-name -> (listof resource jsexpr) (the
;; retrieve source, already scoped to the context patient) and `valueset` : url -> (hash (cons system
;; code) -> #t) | #f (the expansion of a value set; #f = not available, an error when needed).
;; offset: minutes|#f, see current-evaluation-offset. The rest is what depends only on the runtime,
;; whose data and terminology do not change during an evaluation, each computed once:
;;   typed        : type-name -> (listof FhirNode)              a type's resources, typed once
;;   retrieves    : (cons type code-property) -> (hasheq codes-value -> (listof FhirNode))
;;                  a code-filtered retrieve, by the codes value's identity (a ValueSetRef's value is
;;                  the library's term object, shared by every evaluation of it: a missed identity is
;;                  only a recomputation, never a wrong answer)
;;   vocabularies : url -> Vocabulary | #f                       a value set's members (#f: unavailable);
;;                  it depends on the valueset function alone, so runtimes made over the same one
;;                  (one patient after another: run.rkt's library-linker) may share the table
;; A Vocabulary is (vocabulary members codes): members is (hash (cons system code) -> #t); codes is a
;; thunk for the code-only index (code -> #t), built the first time a code without a system is tested.
;; A computation that raises stores nothing, so its error recurs exactly as it would uncached.
(struct runtime (data valueset offset typed retrieves vocabularies now)
  #:constructor-name make-runtime-struct #:omit-define-syntaxes)
(struct vocabulary (members codes))
;; runtime : (type -> resources) (url -> members|#f) offset [#:vocabularies] -> Runtime   with empty
;; caches, but the vocabularies table given (one shared by runtimes over the same valueset function).
;; `now` is the evaluation's Now(): read once, so every library of one evaluation sees the same moment
;; (CQL: Now() is the time the evaluation request started)
(define (runtime data valueset offset #:vocabularies [vocabularies (make-hash)])
  (define reading (current-data-reading))
  (make-runtime-struct (if reading (reading data) data) valueset offset (make-hash) (make-hash) vocabularies (current-moment)))

;; A Data is (type [model] -> records): a class's records. A CodedData is a Data that also answers
;; the records of a class that hold one of some codes at a property, where asking that is cheaper
;; than every record of the class (a store, by its index: one patient may hold tens of thousands
;; of observations and a retrieve name one code):
;;   coded : type-name property (listof code) -> records | #f
;;           every record of the class with one of the codes — in any system — at the property, and
;;           possibly others (the retrieve filters what comes back as it filters a class's
;;           records); #f: not answered, and the class is read. Like a Data it may take the model
;;           as a last argument.
(struct coded-data (all coded) #:property prop:procedure (struct-field-index all))
;; current-data-reading : (parameter (or #f (Data -> Data)))   what a runtime's data is read through
;; when the runtime is made (tests/coded-data-test.rkt reads the corpora's data as CodedData, to
;; hold a retrieve asked by code to the retrieve that reads the class)
(define current-data-reading (make-parameter #f))

;; runtime-resources : Runtime model type-name -> (listof ModelNode)   the data's records of a class,
;; read as the model's nodes. The data is asked for the class's name and the model (a source that
;; scopes a patient's records by the model's relationships needs it); a one-argument source is
;; asked for the name alone.
(define (runtime-resources rt m type [ck (class-key m type)])
  (hash-ref! (runtime-typed rt) ck
             (lambda ()
               (define data (runtime-data rt))
               (define qualified (string-append (model-name m) "." type))
               (for/list ([r (in-list (if (procedure-arity-includes? data 2) (data type m) (data type)))])
                 (record->node m r qualified)))))
;; A Key stands for a model's class, or for a kind of answer about a property of it (the records
;; filtered by codes, by a mapped value set, grouped by code), in a runtime's caches: one object for
;; each, made once and found by identity. The caches were keyed by lists of the model and the texts
;; (200 to 300 ns a look-up to hash them, several look-ups a retrieve, a retrieve some 25 times a
;; patient: a quarter of a patient with a handful of records).
(struct key ())
(define class-keys (make-weak-hasheq))        ; model -> (hash class-name -> Key)
(define (class-key m type) (hash-ref! (hash-ref! class-keys m make-hash) type key))
(define property-keys (make-weak-hasheq))     ; class Key -> (hash (cons kind property) -> Key)
(define (property-key ck kind property) (hash-ref! (hash-ref! property-keys ck make-hash) (cons kind property) key))
;; runtime-vocabulary : Runtime url -> Vocabulary | #f
(define (runtime-vocabulary rt url)
  (hash-ref! (runtime-vocabularies rt) url
             (lambda ()
               (define members ((runtime-valueset rt) url))
               (and members
                    (vocabulary members (delay-value (lambda () (for/hash ([k (in-hash-keys members)]) (values (cdr k) #t)))))))))
;; runtime-retrieve : Runtime Key codes-value (-> (listof FhirNode)) -> (listof FhirNode)   the
;; records the Key's question answers for a codes value, computed once a runtime
(define (runtime-retrieve rt k w compute)
  (hash-ref! (hash-ref! (runtime-retrieves rt) k make-hasheq) w compute))

;; An Rlib is a compiled library ready to run: its definitions (memoised promises), functions (by
;; name, overloads in order), parameters, terminology definitions, and the Rlibs of its includes.
;; first-funcs: name -> the first overload (the function table an expression in the library sees),
;; built once instead of per call; overloads: (cons name signature) -> the overload that signature
;; picks (value-independent, so memoised).
(struct rlib (name defs funcs params terms includes rt first-funcs overloads models include-index include-slots))

;; make-rlib : elm-library (hash alias -> rlib) runtime (hash name -> value) [#:fallbacks (hash name -> value)] -> rlib
;; overrides: the parameter values the evaluation gives; fallbacks: values for a parameter given none that has no default
;; parameter values given by name override the library's defaults (the evaluation's parameters)
;; A LibTables is what make-rlib takes from an ELM library that is the same for every evaluation of
;; it: the functions by name (overloads in declaration order), the first overload of each, the
;; expression definitions, and the static terms (its code systems and value sets, immutable objects
;; in a table make-rlib copies). Built once per library (make-rlib runs per patient; FHIRHelpers alone
;; has dozens of overloads, and rebuilding the table per patient was half of a measure's run time).
;; defs, params, coded: a library's definitions, parameters and codes/concepts by name (a later
;; statement of a name wins, as it did when each was set in order)
;; A library's NAMES are resolved to slots once (indexes: a SlotIndex for its definitions, its
;; parameters and its terms — each a hash name -> slot and the vector of what stands at each slot —
;; and its includes' aliases): a runtime library, made for every patient, holds a vector for each,
;; and a compiled reference finds its slot once a library, not once a patient (it was three
;; look-ups of the name's text for every reference and every patient: a fifth of a measure's run).
;; overloads: (cons name signature) -> the overload the signature picks, the same for every
;; evaluation of the library.
(struct libtables (funcs first-funcs defs static-terms models params coded indexes overloads))
(struct slot-index (slots things))      ; (hash name -> slot), (vector thing)
(struct indexes (defs params terms includes))
;; slot-index-of : (listof (cons name thing)) -> SlotIndex   a later statement of a name takes its slot
(define (slot-index-of pairs)
  (define-values (slots things)
    (for/fold ([slots (hash)] [things '()]) ([p (in-list pairs)])
      (cond [(hash-ref slots (car p) #f)
             => (lambda (i) (values slots (let ([n (- (length things) 1 i)]) (append (take things n) (list (cdr p)) (drop things (add1 n))))))]
            [else (values (hash-set slots (car p) (length things)) (cons (cdr p) things))])))
  (slot-index slots (list->vector (reverse things))))
(define library-tables-cache (make-ephemeron-hasheq))
;; library-tables : elm-library -> LibTables
(define (library-tables lib)
  (hash-ref! library-tables-cache lib
             (lambda ()
               (define statements (elm-library-statements lib))
               (define fs (filter elm-function-def? statements))
               ;; name -> overloads in declaration order
               (define funcs (for/fold ([h (hash)]) ([s (in-list (reverse fs))])
                               (hash-update h (elm-function-def-name s) (lambda (l) (cons s l)) '())))
               (define static-terms (make-hash))   ; never mutated: shared by every runtime library of it
               (for ([c (in-list (elm-library-codesystems lib))])
                 (hash-set! static-terms (elm-codesystem-def-name c)
                            (cql-obj "CodeSystem" (hash 'id (elm-codesystem-def-id c) 'version (or (elm-codesystem-def-version c) cql-null)))))
               (for ([v (in-list (elm-library-valuesets lib))])
                 (hash-set! static-terms (elm-valueset-def-name v)
                            (cql-obj "ValueSet" (hash 'id (elm-valueset-def-id v) 'version (or (elm-valueset-def-version v) cql-null)))))
               (define coded (append (elm-library-codes lib) (elm-library-concepts lib)))
               (define (coded-name c) (if (elm-code-def? c) (elm-code-def-name c) (elm-concept-def-name c)))
               (libtables funcs (for/hash ([(k v) (in-hash funcs)]) (values k (car v)))
                          (for/hash ([s (in-list statements)] #:when (elm-def? s)) (values (elm-def-name s) s))
                          static-terms (library-models lib)
                          (for/hash ([p (in-list (elm-library-parameters lib))]) (values (elm-parameter-def-name p) p))
                          (for/fold ([h (hash)]) ([c (in-list coded)]) (hash-set h (coded-name c) c))
                          (indexes
                           (slot-index-of (for/list ([s (in-list statements)] #:when (elm-def? s)) (cons (elm-def-name s) s)))
                           (slot-index-of (for/list ([p (in-list (elm-library-parameters lib))]) (cons (elm-parameter-def-name p) p)))
                           ;; a code or concept of a name hides the code system or value set of that name
                           (slot-index-of (append (for/list ([(k v) (in-hash static-terms)]) (cons k v))
                                                  (for/list ([c (in-list coded)]) (cons (coded-name c) c))))
                           (for/fold ([h (hash)]) ([i (in-list (elm-library-includes lib))] [k (in-naturals)])
                             (hash-set h (elm-include-local-id i) k)))
                          (make-hash)))))
;; library-models : elm-library -> (hash url -> Model)   the data models the library's `using`s name,
;; by the url a Retrieve's dataType carries (`{url}Type`); a model not installed is left out (its
;; retrieve says so when it runs)
(define (library-models lib)
  (for*/hash ([u (in-list (elm-library-usings lib))]
              [m (in-value (find-model (format "~a" (elm-using-local-id u)) (elm-using-version u)))]
              #:when m)
    (values (model-url m) m)))

(define (make-rlib lib includes rt overrides #:included [included #f] #:fallbacks [fallbacks (hash)])
  (define now (if rt (runtime-now rt) (current-moment)))
  (match-define (libtables funcs first-funcs _defs _static models _params _coded
                           (indexes def-index param-index term-index include-index) overloads)
    (library-tables lib))
  (define run (elm-runner))   ; the evaluator, chosen once for the library
  (define (env) (ienv defs (hash) first-funcs now rl rt))
  ;; each slot's promise is made the first time it is asked for, and is the same after that: a
  ;; measure reaches a few of its libraries' definitions, and these are made for every patient
  (define defs
    (lazy-table def-index (lambda (s) (delay-value (lambda () (run (elm-def-expression s) (env)))))))
  (define params
    (lazy-table param-index
                (lambda (p)
                  (define n (elm-parameter-def-name p))
                  (delay-value (lambda ()
                                 (cond [(hash-has-key? overrides n) (hash-ref overrides n)]
                                       [(elm-parameter-def-default p) (run (elm-parameter-def-default p) (env))]
                                       [(hash-has-key? fallbacks n) (hash-ref fallbacks n)]
                                       [else cql-null]))))))
  (define terms
    (lazy-table term-index
                (lambda (c)
                  (match c
                    [(? elm-code-def?)
                     (delay-value (lambda ()
                                    (define cs (run (elm-code-def-codesystem* c) (env)))
                                    (cql-code (elm-code-def-id c) (obj-field cs 'id) (obj-field cs 'version) (elm-code-def-display c))))]
                    [(? elm-concept-def?)
                     (delay-value (lambda ()
                                    (cql-concept (for/list ([r (in-list (elm-concept-def-codes c))])
                                                   (run (code-ref-node r) (env)))
                                                 (elm-concept-def-display c))))]
                    [static static]))))                    ; a code system, a value set: the object itself
  (define rl (rlib (elm-library-id lib) defs funcs params terms includes rt first-funcs overloads models
                   include-index (and included (list->vector included))))
  rl)

;; A Table is a hash (name -> promise|value), or a LazyTable: (lazy-table* index slots make) — the
;; library's SlotIndex of the names, this runtime library's vector of what was made at each slot, and
;; `make` : thing -> promise|value, which makes a slot's from what the index holds there.
(struct lazy-table* (index slots make))
(define (lazy-table index make) (lazy-table* index (make-vector (vector-length (slot-index-things index)) #f) make))
;; slot-ref : LazyTable slot -> promise|value   made the first time the slot is asked for
(define (slot-ref t i)
  (define slots (lazy-table*-slots t))
  (or (vector-ref slots i)
      (let ([p ((lazy-table*-make t) (vector-ref (slot-index-things (lazy-table*-index t)) i))])
        (vector-set! slots i p)
        p)))
;; table-reader : name (-> string) -> (Table -> promise|value)   a compiled reference's look-up: the
;; name's slot is found in a library's index once and kept with that index (one pair, replaced
;; whole), so the same reference in the next patient's runtime library reads its slot and no name
(define (table-reader name message)
  (define last (cons #f #f))
  (lambda (t)
    (cond [(hash? t) (hash-ref t name (lambda () (fail (message))))]
          [else
           (define index (lazy-table*-index t))
           (define c last)
           (define i (if (eq? (car c) index)
                         (cdr c)
                         (let ([i (hash-ref (slot-index-slots index) name #f)]) (set! last (cons index i)) i)))
           (if i (slot-ref t i) (fail (message)))])))
;; table-ref : Table name (-> any) -> promise|value
(define (table-ref t name fail)
  (if (hash? t)
      (hash-ref t name fail)
      (let ([i (hash-ref (slot-index-slots (lazy-table*-index t)) name #f)])
        (if i (slot-ref t i) (fail)))))
;; elm-code-def-codesystem* : elm-code-def -> ELM   the CodeSystemRef a code reads, one node per code
;; definition (made once: an evaluator keeps what it compiled a node to by the node's identity, and a
;; library's terms are linked for every patient)
(define term-ref-nodes (make-ephemeron-hasheq))
(define (elm-code-def-codesystem* c)
  (hash-ref! term-ref-nodes c
             (lambda () (define r (elm-code-def-codesystem c))
                        (elm-term-ref "CodeSystemRef" (elm-term-ref-name r) (elm-term-ref-library r)))))
;; code-ref-node : elm-term-ref -> ELM   the CodeRef a concept's code reads, one node per reference
(define (code-ref-node r)
  (hash-ref! term-ref-nodes r (lambda () (elm-term-ref "CodeRef" (elm-term-ref-name r) (elm-term-ref-library r)))))
(define (obj-field o k) (let ([v (hash-ref (cql-obj-fields o) k cql-null)]) (if (cql-null? v) #f v)))

;; in-library : rlib (-> value) -> value   evaluate at the library's runtime's timezone offset (the
;; evaluation request's), else the one already in force
(define (in-library rl thunk)
  (parameterize ([current-evaluation-offset (or (and (rlib-rt rl) (runtime-offset (rlib-rt rl))) (current-evaluation-offset))])
    (thunk)))
;; rlib-env : rlib -> Env   a fresh environment in the library: its definitions and functions, no operands
(define (rlib-env rl) (ienv (rlib-defs rl) (hash) (rlib-first-funcs rl) (current-moment) rl (rlib-rt rl)))

;; rlib-value : rlib name -> value   a definition's value
(define (rlib-value rl name)
  (in-library rl (lambda () (force-value (table-ref (rlib-defs rl) name (lambda () (fail (format "unknown definition ~a" name))))))))
;; rlib-eval : rlib ELM -> value   one expression in the library's context
(define (rlib-eval rl expr)
  (in-library rl (lambda () ((elm-runner) expr (rlib-env rl)))))
;; rlib-call : rlib name (listof value) [#:signature] -> value   a function of the library applied to values
(define (rlib-call rl name args #:signature [sig #f])
  (in-library rl (lambda () (call-library-function rl name args sig (rlib-env rl) (elm-runner)))))

;; aggregate-values : operator (listof value) -> value
(define (aggregate-values name vs)
  (define o (hash-ref OPS name (lambda () (fail (format "unsupported operator ~a" name)))))
  ((op-impl o) (if (equal? name "Divide") vs (list vs)) #f))

;; target-lib : env alias|#f -> rlib|#f   the library a qualified reference points into
(define (target-lib env alias)
  (define here (ienv-lib env))
  (cond [(not alias) here]
        [(not here) (fail (format "no library context for ~a" alias))]
        [else (hash-ref (rlib-includes here) alias (lambda () (fail (format "unknown library ~a" alias))))]))
;; target-reader : alias|#f -> (Env -> rlib|#f)   target-lib for a compiled reference: the alias's
;; slot among the library's includes is found once a library (the include index is the library's own)
(define (target-reader alias)
  (cond
    [(not alias) (lambda (env) (ienv-lib env))]
    [else
     (define last (cons #f #f))
     (lambda (env)
       (define here (ienv-lib env))
       (define slots (and here (rlib-include-slots here)))
       (cond
         [slots
          (define index (rlib-include-index here))
          (define c last)
          (define i (if (eq? (car c) index) (cdr c) (let ([i (hash-ref index alias #f)]) (set! last (cons index i)) i)))
          (if i (vector-ref slots i) (fail (format "unknown library ~a" alias)))]
         [else (target-lib env alias)]))]))
(define (lib-env rl env)
  (ienv (rlib-defs rl) (hash) (rlib-first-funcs rl) (ienv-now env) rl (ienv-rt env)))

;; ---- library driver --------------------------------------------------------
;; run-library : elm-library -> (hash name -> CqlValue)   every expression definition of a library
;; that needs no data, includes or parameters (a `#lang cql` module's `results`)
(define (run-library lib)
  (define statements (elm-library-statements lib))
  (define funcs (for/hash ([s (in-list statements)] #:when (elm-function-def? s))
                  (values (elm-function-def-name s) s)))
  ;; a definition is a memoised thunk, so a reference evaluates it once and may come before it
  (define defs (make-hash))
  (define env (ienv defs (hash) funcs (current-moment) #f #f))
  (define run (elm-runner))
  (for ([s (in-list statements)] #:when (elm-def? s))
    (hash-set! defs (elm-def-name s) (delay-value (lambda () (run (elm-def-expression s) env)))))
  (for/hash ([s (in-list statements)] #:when (elm-def? s))
    (values (elm-def-name s) (force-value (hash-ref defs (elm-def-name s))))))

;; a tiny memoizing thunk (avoids racket/promise's contract friction with our value domain)
(define (delay-value th) (let ([done #f] [v #f]) (lambda () (unless done (set! v (th)) (set! done #t)) v)))
(define (force-value p) (if (procedure? p) (p) p))

;; ---- the evaluator ---------------------------------------------------------
;; An ELM-Expr is one of (see cql/elm/ast.rkt): literal | null | quantity | ratio | nary | unary |
;; interval | list | tuple | if | case | property | expression-ref | operand-ref | function-ref |
;; is | as | to. `eval-elm` is the structural-recursion template over that data definition: one match
;; clause per variant, recurring on sub-expressions; operator variants (nary/unary) delegate to the
;; operator registry via apply-op.
;; eval-elm : ELM-Expr Env -> CqlValue
(define (eval-elm node env)
  (set! visits (add1 visits))
  (match node
    [(elm-literal vt v) (eval-literal vt v)]
    [(elm-null _) cql-null]
    [(elm-quantity v unit) (make-quantity (or (parse-decimal v) (integer->decimal 0)) (or unit "1"))]
    [(elm-ratio n d) (cql-ratio (eval-elm n env) (eval-elm d env))]
    [(elm-date y mo d) (build-date (ci y env) (ci mo env) (ci d env))]
    [(elm-time h mi s ms) (build-time (ci h env) (ci mi env) (ci s env) (ci ms env))]
    [(elm-datetime y mo d h mi s ms tz)
     (build-datetime (ci y env) (ci mo env) (ci d env) (ci h env) (ci mi env) (ci s env) (ci ms env)
                     (or (cnum tz env)
                         ;; no offset written: the evaluation's (when the runtime sets one and there is a time)
                         (let ([o (current-evaluation-offset)]) (and o h (/ o 60)))))]
    [(elm-component prec operand) (component-from prec (eval-elm operand env))]
    [(elm-between kind prec a b) (between-op kind prec (eval-elm a env) (eval-elm b env))]
    [(elm-timing op prec a b) (timing-op-eval op prec (eval-elm a env) (eval-elm b env))]
    [(elm-query sources lets rels where ret ret-distinct sort agg)
     (run-query sources lets rels where ret ret-distinct sort agg env)]
    [(elm-instance class-type elems) (build-instance class-type (for/list ([te (in-list elems)])
                                                                  (cons (elm-tuple-elem-name te)
                                                                        (eval-elm (elm-tuple-elem-value te) env))))]
    [(elm-nary op operands _rt) (apply-op op operands env)]
    [(elm-unary op operand _rt) (apply-op op (list operand) env)]
    [(elm-interval low high lc hc)
     ;; a closed flag may be an expression (a promoted interval reads the original's flags)
     (define (flag x) (if (boolean? x) x (let ([v (eval-elm x env)]) (and (boolean? v) v))))
     (make-interval-value (and low (eval-elm low env)) (and high (eval-elm high env)) (flag lc) (flag hc))]
    [(elm-list elems) (map (lambda (e) (eval-elm e env)) elems)]
    [(elm-tuple elems)
     (cql-tuple (for/hash ([te (in-list elems)])
                  (values (elm-tuple-elem-name te) (eval-elm (elm-tuple-elem-value te) env))))]
    [(elm-if c t e) (eval-if c t e env)]
    [(elm-case comparand items els) (eval-case comparand items els env)]
    [(elm-property #f path scope) (eval-property (lookup-operand scope env) path)]
    [(elm-property src path _scope) (eval-property (eval-elm src env) path)]
    [(elm-alias-ref name) (lookup-operand name env)]
    [(elm-minmax _which _vt boundary) (eval-elm boundary env)]
    [(elm-query-let-ref name) (lookup-operand name env)]
    [(elm-identifier-ref "$this") (current-sort-row)]
    [(elm-identifier-ref name) (eval-property (current-sort-row) name)]
    [(elm-expression-ref name #f) (force-value (table-ref (ienv-defs env) name (lambda () (fail (format "unknown reference ~a" name)))))]
    [(elm-expression-ref name lib) (rlib-value (target-lib env lib) name)]
    [(elm-parameter-ref name lib)
     (define rl (target-lib env lib))
     (if rl
         (force-value (table-ref (rlib-params rl) name (lambda () (fail (format "unknown parameter ~a" name)))))
         (fail (format "parameter ~a has no value" name)))]
    [(elm-term-ref kind name lib)
     (define rl (target-lib env lib))
     (if rl
         (force-value (table-ref (rlib-terms rl) name (lambda () (fail (format "unknown ~a ~a" kind name)))))
         (fail (format "~a ~a needs a library" kind name)))]
    [(elm-code code sys display)
     (define cs (eval-elm (elm-term-ref "CodeSystemRef" (elm-term-ref-name sys) (elm-term-ref-library sys)) env))
     (cql-code code (obj-field cs 'id) (obj-field cs 'version) display)]
    [(elm-concept codes display) (cql-concept (for/list ([c (in-list codes)]) (eval-elm c env)) display)]
    [(? elm-retrieve?) (eval-retrieve node env)]
    [(elm-in-valueset kind code vs _)
     (define c (eval-elm code env))
     (define v (eval-elm vs env))
     (in-valueset-apply kind c v env)]
    [(elm-precision-op op prec operands)
     (precision-apply op prec (for/list ([o (in-list operands)]) (eval-elm o env)) env)]
    [(elm-operand-ref name) (hash-ref (ienv-operands env) name (lambda () (fail (format "unbound operand ~a" name))))]
    [(elm-function-ref name lib operands sig)
     (define args (map (lambda (o) (eval-elm o env)) operands))
     (if (ienv-lib env)
         ;; the body by the walker — or, when this walk is the tier's, by the tier (a body that
         ;; holds a query over data is the Core IR's whoever calls it)
         (call-library-function (target-lib env lib) name args sig env
                                (continuation-mark-set-first #f callee-run-key eval-elm))
         (eval-function name args env))]
    [(elm-is operand type) (eval-is (eval-elm operand env) type)]
    [(elm-as operand type strict) (as-value (eval-elm operand env) type strict)]
    [(elm-to operand to-type) (convert-to (eval-elm operand env) to-type)]
    [_ (fail (format "cannot evaluate ELM node: ~s" node))]))
(define (type-name-of t) (cond [(string? t) t] [(elm-named-type? t) (elm-named-type-name t)] [else #f]))

;; in-valueset-apply : kind CqlValue CqlValue Env -> Boolean|Null   InValueSet / AnyInValueSet
(define (in-valueset-apply kind c v env)
  (cond [(or (cql-null? c) (cql-null? v)) (if (equal? kind "AnyInValueSet") #f cql-null)]
        [(regexp-match? #rx"^Any" kind) (and (list? c) (ormap (lambda (x) (in-vocabulary? x v env)) c))]
        [else (in-vocabulary? c v env)]))

;; precision-apply : op precision (Listof CqlValue) Env -> CqlValue   CalculateAge[At] in a precision
(define (precision-apply op prec vals env)
  (define p (string->symbol (string-downcase prec)))
  (match* (op vals)
    [("CalculateAgeAt" (list b at)) (between-op 'duration p b at)]
    [("CalculateAge" (list b)) (between-op 'duration p b (component-from 'date (ienv-now env)))]
    [(_ _) (fail (format "unsupported ~a" op))]))

;; as-value : CqlValue type-spec strict? -> CqlValue
;; As is a pass-through, EXCEPT `null as List<T>` which becomes the LIST-TYPED null: Length sees
;; it as empty (0) and scalar membership is false, while list-list inclusion stays null
(define (as-value v type strict)
  (cond [(and (cql-null? v) (elm-list-type? type)) cql-null-list]
        ;; a model's value is cast by its class: the member it is, else null (strict: an error)
        [(and (model-node? v) (type-name-of type))
         => (lambda (tn) (cond [(node-is? v tn) v]
                               [(not (model-type-ref? tn)) v]
                               [strict (fail (format "cannot cast ~a as ~a" (model-node-type v) tn))]
                               [else cql-null]))]
        [else v]))

;; ---- the closure compiler --------------------------------------------------
;; A Compiled is (Env -> CqlValue): an ELM node translated ONCE into a Racket closure. Running it
;; again (for every patient, every query row, every function call) does no dispatch on the node:
;; the `match` over the variant, the operator-registry lookup, a literal's parse and a property
;; path's split all happened when it was compiled. `compile-node` is the same structural recursion
;; as `eval-elm`, one clause per variant, and each clause computes what that clause of `eval-elm`
;; computes, in the same order. The tree walker stays the reference: tests/evaluator-test.rkt holds
;; the two to identical values and identical errors over the conformance suites.
;;
;; Two rules keep it exactly the tree walker's semantics:
;; - errors stay where they were. Compiling never raises: whatever the tree walker raises when it
;;   reaches a node (an unknown operator, a bad literal) is raised by the node's closure when it
;;   runs, so an untaken branch still raises nothing;
;; - only what reads nothing at run time is computed ahead: literals and quantities (no clock, no
;;   evaluation offset, no data, no parameters). Everything else is computed when the closure runs.
;; Queries, function bodies and the operators' own algebra are shared with the tree walker (the query
;; engine and the library-function calls take the evaluator as an argument).

;; current-elm-evaluator : 'tiered | 'ir | 'compiled | 'tree   which evaluator libraries and run-elm
;; use. The default is 'tiered (below): the walker for a node that holds no query over data, until it has done
;; `current-compile-after` nodes' worth of work, and the route through the Core IR from then on and
;; for every node that holds one (ir/run.rkt: the node lowered, passed, verified and compiled by
;; the back end CQL_IR_BACKEND names, with the passes CQL_IR_PASSES names). The environment variable
;; CQL_ELM_EVALUATOR names another for a whole process: `ir` the Core IR for every node at once,
;; `compiled` the closure compiler of this module, `tree` the tree walker, the reference.
(define current-elm-evaluator
  (make-parameter (case (getenv "CQL_ELM_EVALUATOR")
                    [("tree") 'tree] [("compiled") 'compiled] [("ir") 'ir] [else 'tiered])))

;; elm-runner/ir : -> (ELM Env -> CqlValue)   the IR route's runner in force; ir/run.rkt is loaded the
;; first time one is asked for (this module cannot require it: the IR's modules read this one's
;; internals) and its procedure kept (a `lazy-require`d procedure costs 140 ns a call, and a runner
;; is asked for with every runtime library made); named as a runtime module path, so a standalone
;; build carries it
(define-runtime-module-path-index ir-run-module "ir/run.rkt")
(define (from-ir name)
  (parameterize ([current-namespace (variable-reference->empty-namespace (#%variable-reference))])
    (dynamic-require ir-run-module name)))
(define ir-runner-maker #f)
(define (elm-runner/ir)
  (unless ir-runner-maker (set! ir-runner-maker (from-ir 'elm-runner/ir)))
  (ir-runner-maker))
;; elm-compiler/ir : -> (ELM -> (Env -> CqlValue))   a node's compiled form by the runner in force
(define ir-compiler-maker #f)
(define (elm-compiler/ir)
  (unless ir-compiler-maker (set! ir-compiler-maker (from-ir 'elm-compiler/ir)))
  (ir-compiler-maker))

;; ---- the tier --------------------------------------------------------------------------------
;; Lowering a node, passing and verifying it costs about 28 µs (measured over the HL7 suite, where
;; every expression runs once: 160 ms of a 740 ms run), and the walker is as quick as anything for a
;; node evaluated a few times. What the Core IR's route buys is in queries (a sort's keys, a `with`'s
;; condition: 3.5 times on a patient of 54,427 records). So: a node that holds a query over data is
;; the IR's at once; any other is walked until its walks have visited `current-compile-after` nodes — a count of
;; work, the same from run to run — and is the IR's from then on. A function's body called from a
;; walk of the tier's is asked of the tier too (the mark below), so a query inside a function is
;; never walked because its caller was.
;; visits : the nodes the walker has visited in this process
(define visits 0)
(define current-compile-after
  (make-parameter (let ([n (string->number (or (getenv "CQL_COMPILE_AFTER") ""))])
                    (if (exact-nonnegative-integer? n) n 1000))))
(define callee-run-key (make-continuation-mark-key 'cql-callee-run))
;; query-over-data? : ELM -> Boolean   does the node hold a query, and read anything its own text does
;; not state (a retrieve, a definition, a parameter, a function, an operand)? A query over literals
;; alone is as large as its text, and is walked like any other node.
(define (query-over-data? node)
  ;; 1: a query; 2: something read from outside the text
  (define (scan x)
    (cond [(pair? x) (bitwise-ior (scan (car x)) (scan (cdr x)))]
          [(prefab-struct-key x)
           (for/fold ([m (cond [(elm-query? x) 1]
                               [(or (elm-retrieve? x) (elm-expression-ref? x) (elm-function-ref? x)
                                    (elm-operand-ref? x) (elm-parameter-ref? x))
                                2]
                               [else 0])])
                     ([f (in-vector (struct->vector x) 1)])
             (bitwise-ior m (scan f)))]
          [else 0]))
  (eqv? (scan node) 3))
;; A Spent is a box of the visits a node's walks have cost; or of #t (the node is the IR's); or of
;; (cons Compiler Compiled): the IR's compiled form of the node by that compiler, kept here so that a
;; node the IR has taken costs this one look-up and not the IR's own as well.
(define spent-by (make-ephemeron-hasheq))
(define (spent-of node)
  (or (hash-ref spent-by node #f)
      (let ([b (box (if (query-over-data? node) #t 0))]) (hash-set! spent-by node b) b)))
;; tiered-runner : Natural -> (ELM Env -> CqlValue)   the tier with that budget; the IR's compiler is
;; asked for once, at the first node that is its (it reads the back end and the passes in force)
(define (tiered-runner budget)
  (define ir #f)
  (define (by-ir b node env)
    (unless ir (set! ir (elm-compiler/ir)))
    (define c (ir node))
    (set-box! b (cons ir c))
    (c env))
  (define (run node env)
    (define b (spent-of node))
    (define s (unbox b))
    (cond [(pair? s) (if (eq? (car s) ir) ((cdr s) env) (by-ir b node env))]
          [(or (eq? s #t) (>= s budget)) (by-ir b node env)]
          [else
           (define before visits)
           (set-box! b (+ s 1))                       ; a walk that raises has cost one
           (begin0 (with-continuation-mark callee-run-key run (eval-elm node env))
                   (let ([s (unbox b)]) (when (number? s) (set-box! b (+ s (- visits before) -1)))))]))
  run)

;; elm-runner : -> (ELM Env -> CqlValue)   the evaluator current-elm-evaluator names
(define (elm-runner)
  (case (current-elm-evaluator)
    [(tree) eval-elm] [(compiled) eval-elm/compiled] [(ir) (elm-runner/ir)]
    [else (tiered-runner (current-compile-after))]))

;; run-elm : ELM Env -> CqlValue   one node by the current evaluator
(define (run-elm node env) ((elm-runner) node env))

;; compiled-nodes : node -> Compiled. Ephemeron-keyed: a closure refers to its node, so a weak table
;; would keep every entry alive; with ephemerons an entry goes when its ELM tree does.
(define compiled-nodes (make-ephemeron-hasheq))

;; compile-elm : ELM -> Compiled   memoised per node
(define (compile-elm node)
  (or (hash-ref compiled-nodes node #f)
      (let ([c (compile-node node)])
        (hash-set! compiled-nodes node c)
        c)))

;; eval-elm/compiled : ELM Env -> CqlValue
(define (eval-elm/compiled node env) ((compile-elm node) env))

;; constant : (-> CqlValue) -> Compiled   a value that reads nothing at run time, computed now; when
;; computing it raises (a `fail`, which raises a cql-error value, or any exception), the closure
;; computes it again when it runs, so it raises then, and only if it is reached
(define (constant compute)
  (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (_) (lambda (env) (compute)))])
    (define v (compute))
    (lambda (env) v)))

;; compile-int / compile-num : ELM|#f -> (Env -> integer|real|#f)   `ci` and `cnum`, compiled
(define (compile-int x)
  (if x
      (let ([c (compile-elm x)]) (lambda (env) (let ([v (c env)]) (if (cql-null? v) #f (->int-val v)))))
      (lambda (env) #f)))
(define (compile-num x)
  (if x
      (let ([c (compile-elm x)]) (lambda (env) (let ([v (c env)]) (if (cql-null? v) #f (num->real v)))))
      (lambda (env) #f)))

;; compile-all : (Listof ELM) -> (Env -> (Listof CqlValue))   evaluated left to right, as `map` does
(define (compile-all nodes)
  (define cs (map compile-elm nodes))
  (lambda (env) (for/list ([c (in-list cs)]) (c env))))

;; compile-node : ELM -> Compiled   the template, clause for clause with eval-elm
(define (compile-node node)
  (match node
    [(elm-literal vt v) (constant (lambda () (eval-literal vt v)))]
    [(elm-null _) (lambda (env) cql-null)]
    [(elm-quantity v unit) (constant (lambda () (make-quantity (or (parse-decimal v) (integer->decimal 0)) (or unit "1"))))]
    [(elm-ratio n d)
     (define cn (compile-elm n)) (define cd (compile-elm d))
     (lambda (env) (let* ([a (cn env)] [b (cd env)]) (cql-ratio a b)))]
    [(elm-date y mo d)
     (define cy (compile-int y)) (define cmo (compile-int mo)) (define cd (compile-int d))
     (lambda (env) (build-date (cy env) (cmo env) (cd env)))]
    [(elm-time h mi s ms)
     (define ch (compile-int h)) (define cmi (compile-int mi)) (define cs (compile-int s)) (define cms (compile-int ms))
     (lambda (env) (build-time (ch env) (cmi env) (cs env) (cms env)))]
    [(elm-datetime y mo d h mi s ms tz)
     (define cy (compile-int y)) (define cmo (compile-int mo)) (define cd (compile-int d)) (define ch (compile-int h))
     (define cmi (compile-int mi)) (define cs (compile-int s)) (define cms (compile-int ms)) (define ctz (compile-num tz))
     (define hour? (and h #t))
     (lambda (env)
       (build-datetime (cy env) (cmo env) (cd env) (ch env) (cmi env) (cs env) (cms env)
                       (or (ctz env)
                           ;; no offset written: the evaluation's (read when it runs, never folded)
                           (let ([o (current-evaluation-offset)]) (and o hour? (/ o 60))))))]
    [(elm-component prec operand)
     (define c (compile-elm operand))
     (lambda (env) (component-from prec (c env)))]
    [(elm-between kind prec a b)
     (define ca (compile-elm a)) (define cb (compile-elm b))
     (lambda (env) (let* ([x (ca env)] [y (cb env)]) (between-op kind prec x y)))]
    [(elm-timing op prec a b)
     (define ca (compile-elm a)) (define cb (compile-elm b))
     (lambda (env) (let* ([x (ca env)] [y (cb env)]) (timing-op-eval op prec x y)))]
    [(elm-query sources lets rels where ret ret-distinct sort agg)
     (compile-query sources lets rels where ret ret-distinct sort agg)]
    [(elm-instance class-type elems)
     (define fields (for/list ([te (in-list elems)]) (cons (elm-tuple-elem-name te) (compile-elm (elm-tuple-elem-value te)))))
     (define make (instance-maker class-type))
     (lambda (env) (make (for/list ([f (in-list fields)]) (cons (car f) ((cdr f) env)))))]
    [(elm-nary op operands _rt) (compile-op op operands)]
    [(elm-unary op operand _rt) (compile-op op (list operand))]
    [(elm-interval low high lc hc)
     (define cl (and low (compile-elm low))) (define ch (and high (compile-elm high)))
     ;; a closed flag may be an expression (a promoted interval reads the original's flags)
     (define (flag x) (if (boolean? x) (lambda (env) x)
                          (let ([c (compile-elm x)]) (lambda (env) (let ([v (c env)]) (and (boolean? v) v))))))
     (define fl (flag lc)) (define fh (flag hc))
     (lambda (env)
       (let* ([l (and cl (cl env))] [h (and ch (ch env))] [lcv (fl env)] [hcv (fh env)])
         (make-interval-value l h lcv hcv)))]
    [(elm-list elems) (compile-all elems)]
    [(elm-tuple elems)
     (define fields (for/list ([te (in-list elems)]) (cons (elm-tuple-elem-name te) (compile-elm (elm-tuple-elem-value te)))))
     (lambda (env) (cql-tuple (for/hash ([f (in-list fields)]) (values (car f) ((cdr f) env)))))]
    [(elm-if c t e)
     (define cc (compile-elm c)) (define ct (compile-elm t)) (define ce (compile-elm e))
     (lambda (env) (if (eq? (cc env) #t) (ct env) (ce env)))]   ; false or null -> else
    [(elm-case comparand items els) (compile-case comparand items els)]
    [(elm-property #f path scope)
     (define acc (property-accessor path))
     (lambda (env) (acc (lookup-operand scope env)))]
    [(elm-property src path _scope)
     (define cs (compile-elm src)) (define acc (property-accessor path))
     (lambda (env) (acc (cs env)))]
    [(elm-alias-ref name) (lambda (env) (lookup-operand name env))]
    [(elm-minmax _which _vt boundary) (compile-elm boundary)]
    [(elm-query-let-ref name) (lambda (env) (lookup-operand name env))]
    [(elm-identifier-ref "$this") (lambda (env) (current-sort-row))]
    [(elm-identifier-ref name) (lambda (env) (eval-property (current-sort-row) name))]
    [(elm-expression-ref name #f)
     (define read (table-reader name (lambda () (format "unknown reference ~a" name))))
     (lambda (env) (force-value (read (ienv-defs env))))]
    [(elm-expression-ref name lib)
     (define target (target-reader lib))
     (define read (table-reader name (lambda () (format "unknown definition ~a" name))))
     (lambda (env)
       (define rl (target env))
       (in-library rl (lambda () (force-value (read (rlib-defs rl))))))]
    [(elm-parameter-ref name lib)
     (define target (target-reader lib))
     (define read (table-reader name (lambda () (format "unknown parameter ~a" name))))
     (lambda (env)
       (define rl (target env))
       (if rl
           (force-value (read (rlib-params rl)))
           (fail (format "parameter ~a has no value" name))))]
    [(elm-term-ref kind name lib)
     (define target (target-reader lib))
     (define read (table-reader name (lambda () (format "unknown ~a ~a" kind name))))
     (lambda (env)
       (define rl (target env))
       (if rl
           (force-value (read (rlib-terms rl)))
           (fail (format "~a ~a needs a library" kind name))))]
    [(elm-code code sys display)
     (define ccs (compile-elm (elm-term-ref "CodeSystemRef" (elm-term-ref-name sys) (elm-term-ref-library sys))))
     (lambda (env)
       (define cs (ccs env))
       (cql-code code (obj-field cs 'id) (obj-field cs 'version) display))]
    [(elm-concept codes display)
     (define cc (compile-all codes))
     (lambda (env) (cql-concept (cc env) display))]
    [(? elm-retrieve?)
     (define codes (elm-retrieve-codes node))
     (define cw (and codes (compile-elm codes)))
     (lambda (env) (retrieve node (and cw (lambda () (cw env))) env))]
    [(elm-in-valueset kind code vs _)
     (define cc (compile-elm code)) (define cv (compile-elm vs))
     (lambda (env) (let* ([c (cc env)] [v (cv env)]) (in-valueset-apply kind c v env)))]
    [(elm-precision-op op prec operands)
     (define cs (compile-all operands))
     (lambda (env) (precision-apply op prec (cs env) env))]
    [(elm-operand-ref name)
     (lambda (env) (let ([v (hash-ref (ienv-operands env) name unbound)])
                     (if (eq? v unbound) (fail (format "unbound operand ~a" name)) v)))]
    [(elm-function-ref name lib operands sig)
     (define cs (compile-all operands))
     (define site (and (not (experiment-off? "CALL_SITE_CACHE")) (box #f)))
     (define target (target-reader lib))
     (lambda (env)
       (define args (cs env))
       (if (ienv-lib env)
           (call-library-function (target env) name args sig env eval-elm/compiled site)
           (eval-function name args env eval-elm/compiled)))]
    [(elm-is operand type)
     (define c (compile-elm operand))
     (lambda (env) (eval-is (c env) type))]
    [(elm-as operand type strict)
     (define c (compile-elm operand))
     (lambda (env) (as-value (c env) type strict))]
    [(elm-to operand to-type)
     (define c (compile-elm operand))
     (lambda (env) (convert-to (c env) to-type))]
    ;; anything else: the tree walker, which raises its own error for a node it cannot evaluate
    [_ (lambda (env) (eval-elm node env))]))

;; compile-op : op-name (Listof ELM) -> Compiled   the registry entry looked up once. An eager
;; operator gets its operands' values (left to right); And/Or/Implies get the first value and a thunk
;; for the second, over the same logic as the tree walker's; any other lazy operator gets its raw
;; operands, as in apply-op. An unknown operator fails when it runs, before its operands, as apply-op.
(define (compile-op name operands)
  (define o (hash-ref OPS name #f))
  (cond
    [(not o) (lambda (env) (fail (format "unsupported operator ~a" name)))]
    [(and (op-lazy? o) (= 2 (length operands)) (lazy-logic name))
     => (lambda (logic)
          (define ca (compile-elm (car operands))) (define cb (compile-elm (cadr operands)))
          (lambda (env) (logic (ca env) (lambda () (cb env)))))]
    [(op-lazy? o) (define impl (op-impl o)) (lambda (env) (impl operands env))]
    [else
     (define impl (op-impl o))
     (match (map compile-elm operands)
       ['() (lambda (env) (impl '() env))]
       [(list a) (lambda (env) (impl (list (a env)) env))]
       [(list a b) (lambda (env) (let* ([x (a env)] [y (b env)]) (impl (list x y) env)))]
       [cs (lambda (env) (impl (for/list ([c (in-list cs)]) (c env)) env))])]))

;; lazy-logic : op-name -> (CqlValue (-> CqlValue) -> Boolean|Null) | #f   the lazy operators whose
;; registered implementation is the three-valued logic over two operands
(define (lazy-logic name)
  (case name [("And") and-values] [("Or") or-values] [("Implies") implies-values] [else #f]))

;; compile-case : ELM|#f (Listof elm-case-item) ELM|#f -> Compiled   eval-case, compiled
(define (compile-case comparand items els)
  (define ccmp (and comparand (compile-elm comparand)))
  (define arms (for/list ([it (in-list items)])
                 (cons (compile-elm (elm-case-item-when it)) (compile-elm (elm-case-item-then it)))))
  (define cels (and els (compile-elm els)))
  (lambda (env)
    (define cmp (and ccmp (ccmp env)))
    (let loop ([as arms])
      (cond
        [(null? as) (if cels (cels env) cql-null)]
        [else (define w ((car (car as)) env))
              (define hit (if ccmp (cql-eq? cmp w) (eq? w #t)))
              (if hit ((cdr (car as)) env) (loop (cdr as)))]))))

;; ---- functions with overloads -----------------------------------------------
;; call-library-function : rlib name args signature env -> value   the overload whose operand types
;; are the call's signature, else the first whose types the argument values fit
;; run evaluates the body (the tree walker, or the compiled evaluator). The overload a signature picks
;; does not depend on the argument values, so it is memoised in the rlib.
(define (call-library-function rl name args sig env [run eval-elm] [site #f])
  (define f (or (site-overload site rl args) (chosen-overload rl name args sig site)))
  (define native (and (current-natives?) (native-of rl f)))
  (define v (if native
                (apply native (lambda (n s as) (call-library-function rl n as s env run #f)) args)
                declined))
  (if (eq? v declined) (call-body rl f args env run) v))
;; call-body : rlib def args env run -> CqlValue   the function's body evaluated with its operands bound
(define (call-body rl f args env run)
  (define name (elm-function-def-name f))
  (define body (elm-function-def-expression f))
  (when (eq? body 'external) (fail (format "external function ~a has no implementation" name)))
  (define env* (struct-copy ienv (lib-env rl env)
                            [operands (for/fold ([h (hash)]) ([o (in-list (elm-function-def-operands f))] [a (in-list args)])
                                        (hash-set h (elm-operand-def-name o) a))]))
  (run body env*))

;; chosen-overload : rlib name args signature Site -> elm-function-def   the overload a call takes,
;; remembered at the call site when the choice is the same for the next call that reaches it there
(define (chosen-overload rl name args sig site)
  (define cands (hash-ref (rlib-funcs rl) name (lambda () (fail (format "unknown function ~a" name)))))
  (define (types f) (map elm-operand-def-type (elm-function-def-operands f)))
  (define by-name? (or (null? (cdr cands)) sig))
  (define f (or (and (null? (cdr cands)) (car cands))
                (and sig (hash-ref! (rlib-overloads rl) (cons name sig)
                                    (lambda () (for/first ([c (in-list cands)] #:when (equal? (types c) sig)) c))))
                (fitting-overload cands args types)
                (fail (format "no overload of ~a fits the arguments" name))))
  (when site
    (cond [by-name? (set-box! site (vector (rlib-funcs rl) 'any f))]
          [(andmap model-node? args) (set-box! site (vector (rlib-funcs rl) (map record-class args) f))]))
  f)

;; A Site is #f or a box of #f | (vector funcs classes def): what the call last chose there (a
;; monomorphic inline cache), for the library whose function table is `funcs` — the table is the
;; library's own, the same for every patient's runtime library of it, so the choice made for one
;; patient holds for the next. classes is 'any when the choice did not depend on the arguments (one
;; overload, or the translator's signature), else each argument's (model . class): the choice
;; depends only on those (fitting-overload). A miss chooses again and replaces it.
;; site-overload : Site rlib args -> def|#f
(define (site-overload site rl args)
  (define v (and site (unbox site)))
  (and v (eq? (vector-ref v 0) (rlib-funcs rl))
       (let ([classes (vector-ref v 1)])
         (or (eq? classes 'any)
             (let loop ([cs classes] [as args])
               (cond [(null? cs) (null? as)]
                     [(null? as) #f]
                     [else (define a (car as))
                           (and (model-node? a) (eq? (model-node-model a) (car (car cs)))
                                (equal? (model-node-type a) (cdr (car cs)))
                                (loop (cdr cs) (cdr as)))])))
         (vector-ref v 2))))
(define (record-class a) (cons (model-node-model a) (model-node-type a)))

;; ---- native functions ---------------------------------------------------------------------------
;; A library's function may be answered by a Native: a Racket procedure that computes what its body
;; computes, without binding operands, copying the environment or evaluating the body. Two kinds:
;; - an accessor: a function of one operand whose body reads one property of it (`value.value`), in
;;   any library: answered by the property reader the body's Property node would use;
;; - a reference: a definition registered with a Builder (register-native-provider!; cql/bundled
;;   registers the shipped libraries'), answered when the library's definition is equal? to it, its
;;   body reads nothing of its library but its own functions, and each function it calls resolves in
;;   the calling library to a definition that has a native too: a library's own variant of a callee
;;   is never bypassed.
;; A Native is (Call CqlValue ... -> CqlValue | declined). `declined` hands the call back to the body
;; (an argument of a shape the native does not take: the native need only be exact on what it takes);
;; Call is (name signature args -> CqlValue), a call of the library's own function by the usual route.
;; A Builder is (elm-function-def Callee -> Native | #f), Callee = (name signature -> Native | #f); a
;; builder reads the constants it needs (class names, literals) from the definition, #f when the
;; definition is not of the shape it reads.
;; The decision is made once per definition (by identity); CQL_EXPERIMENT_OFF=NATIVES, or
;; `current-natives?` #f, runs every body (tests/native-test.rkt holds the two to the same answers).
(define declined (string->uninterned-symbol "declined"))
(define current-natives? (make-parameter (not (experiment-off? "NATIVES"))))
(define native-providers '())
(define native-references #f)          ; name -> (listof (cons def Builder)), made at first use
(define (register-native-provider! p)
  (set! native-providers (cons p native-providers))
  (set! native-references #f))
(define natives (make-ephemeron-hasheq)) ; def -> Native | #f
(define undecided (string->uninterned-symbol "undecided"))

;; references : -> (hash name -> (listof (cons def Builder)))
(define (references)
  (or native-references
      (let ([h (for*/fold ([h (hash)]) ([p (in-list native-providers)] [r (in-list (p))])
                 (hash-update h (elm-function-def-name (car r)) (lambda (l) (cons r l)) '()))])
        (set! native-references h)
        h)))

;; native-of : rlib def -> Native | #f
(define (native-of rl f) (native-of* rl f '()))
(define (native-of* rl f seen)
  (define known (hash-ref natives f undecided))
  (cond [(not (eq? known undecided)) known]
        [(memq f seen) #f]
        [else (let ([n (find-native rl f (cons f seen))]) (hash-set! natives f n) n)]))

;; find-native : rlib def (listof def) -> Native | #f
(define (find-native rl f seen)
  (or (accessor-native f)
      (for/or ([r (in-list (hash-ref (references) (elm-function-def-name f) '()))])
        (and (equal? (car r) f)
             (let ([body (elm-function-def-expression f)])
               (and (only-local-calls? body)
                    (let ([callee (lambda (name sig) (callee-native rl name sig seen))])
                      (and (for/and ([c (in-list (local-calls body))]) (callee (car c) (cdr c)))
                           ((cdr r) f callee)))))))))

;; accessor-native : def -> Native | #f
(define (accessor-native f)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _ (elm-property (elm-operand-ref o2) path #f) _)
     #:when (equal? o o2)
     (define read (property-accessor path))
     (lambda (call x) (read x))]
    [_ #f]))

;; callee-native : rlib name signature (listof def) -> Native | #f   the native of the overload a
;; call with this signature takes in the library (as chosen-overload takes it), #f when that is not
;; decided by the signature alone or the overload has none
(define (callee-native rl name sig seen)
  (define cands (hash-ref (rlib-funcs rl) name '()))
  (define (types g) (map elm-operand-def-type (elm-function-def-operands g)))
  (define g (cond [(and (pair? cands) (null? (cdr cands))) (car cands)]
                  [sig (findf (lambda (g) (equal? (types g) sig)) cands)]
                  [else #f]))
  (and g (native-of* rl g seen)))

;; elm-walk : ELM (node -> Void) -> Void   every prefab node inside, outermost first
(define (elm-walk x f)
  (cond [(prefab-struct-key x) (f x) (for ([y (in-vector (struct->vector x) 1)]) (elm-walk y f))]
        [(pair? x) (elm-walk (car x) f) (elm-walk (cdr x) f)]
        [else (void)]))
;; local-calls : ELM -> (listof (cons name signature))   the calls of the library's own functions
(define (local-calls body)
  (define cs '())
  (elm-walk body (lambda (n) (match n [(elm-function-ref name #f _ sig) (set! cs (cons (cons name sig) cs))] [_ (void)])))
  (reverse cs))
;; only-local-calls? : ELM -> Boolean   reads nothing of a library but calls of its own functions
(define (only-local-calls? body)
  (let/ec k
    (elm-walk body (lambda (n) (when (or (elm-expression-ref? n) (elm-parameter-ref? n) (elm-identifier-ref? n)
                                         (elm-term-ref? n) (match n [(elm-function-ref _ lib _ _) (and lib #t)] [_ #f]))
                                 (k #f))))
    #t))

;; fitting-overload : (listof elm-function-def) (listof value) (elm-function-def -> types) -> def|#f
;; the first overload whose operand types the arguments fit. A call the translator wrote without a
;; signature (an implicit conversion: FHIRHelpers.ToString has one overload per string type) tested
;; every overload at every call; when every argument is a record, what fits depends only on their
;; classes, so the answer is remembered by the candidates and the classes (a polymorphic inline cache)
(define overload-caches (make-weak-hasheq))
(define (fitting-overload cands args types)
  (define (scan) (for/first ([c (in-list cands)]
                             #:when (and (= (length (types c)) (length args)) (andmap value-fits? args (types c))))
                   c))
  (if (and (andmap model-node? args) (not (experiment-off? "DISPATCH_CACHE")))
      (let ([cache (hash-ref! overload-caches cands make-hash)]
            [key (map (lambda (a) (cons (model-node-model a) (model-node-type a))) args)])
        (hash-ref cache key (lambda () (let ([f (scan)]) (when f (hash-set! cache key f)) f))))
      (scan)))

;; value-fits? : value type-spec -> boolean   (null fits anything)
(define (value-fits? v t)
  (cond
    [(cql-null? v) #t]
    [(elm-named-type? t)
     (define n (elm-named-type-name t))
     (cond [(model-type-ref? n) (or (and (model-node? v) (node-is? v n))
                                    (and (cql-obj? v) (class-is? (cql-obj-class v) n)))]
           [(member (simple-name n) '("Any")) #t]
           [else (value-is-type? v n)])]
    [(elm-list-type? t) (and (list? v) (andmap (lambda (x) (value-fits? x (elm-list-type-element t))) v))]
    [(elm-interval-type? t) (cql-interval? v)]
    [(elm-choice-type? t) (ormap (lambda (c) (value-fits? v c)) (elm-choice-type-types t))]
    [else #t]))

;; ---- retrieve and terminology ------------------------------------------------
;; eval-retrieve : elm-retrieve env -> (listof FhirNode)   the data source's resources of the type,
;; filtered by the code property against the terminology (a value set: membership; codes: ~)
(define (eval-retrieve r env)
  (retrieve r (and (elm-retrieve-codes r) (lambda () (eval-elm (elm-retrieve-codes r) env))) env))

;; retrieve : elm-retrieve (or #f (-> CqlValue)) Env -> (listof FhirNode)   `want` evaluates the
;; retrieve's codes (#f: none). A type's resources and a code-filtered retrieve are computed once per
;; runtime: the same retrieve in many definitions reads and filters once.
(define (retrieve r want env)
  (define rt (or (ienv-rt env) (fail "a retrieve needs a data source")))
  (define-values (m type) (retrieve-class (elm-retrieve-data-type r) env))
  (define plan (retrieve-plan r m type (ienv-lib env)))
  (define conforms? (rplan-conforms plan))
  (define records (retrieved r want env rt m type plan))
  (if conforms? (filter conforms? records) records))
;; retrieved : … -> (listof Node)   the retrieve's records by type and codes, whatever its profile
(define (retrieved r want env rt m type plan)
  (cond
    [(not want) (runtime-resources rt m type (rplan-class plan))]
    [else
     (define w (want))                                     ; evaluated whatever the data: its error is raised
     (define by-value-set (and (equal? (elm-retrieve-code-comparator r) "~") (cql-obj? w) (obj-field w 'id)
                               (rplan-value-sets plan)))
     (cond
       [(and (not by-value-set) (rplan-codes plan) (asked-by-code rt plan r m type w env)) => values]
       [else
        (define all (runtime-resources rt m type (rplan-class plan)))
        (cond
          [(null? all) '()]                                ; no record of the class: nothing to filter
          [(not (rplan-codes plan)) (fail (format "a retrieve of ~a with codes names no code property" type))]
          [by-value-set
           ;; the profile maps a ValueSet at the code property (QI-Core's NotDone profiles: the value set
           ;; the action was not done for): `~` a ValueSet holds when the mapped value set is that one
           (runtime-retrieve rt (rplan-mapped-key plan) w
                             (lambda () (filter (lambda (n) (member (obj-field w 'id) (by-value-set n))) all)))]
          [else (runtime-retrieve rt (rplan-codes-key plan) w (lambda () (code-filtered rt plan w env all)))])])]))

;; asked-by-code : Runtime RetrievePlan elm-retrieve model type codes-value env -> records | #f
;; the retrieve answered by asking the data for the records that hold its codes, where the data
;; answers so (a CodedData) and the class has not been read yet (once it has, filtering it costs
;; less than asking). What comes back is filtered as a class's records are, so the answer is the
;; one reading the class gives; #f: not asked or not answered, and the class is read.
(define (asked-by-code rt plan r m type w env)
  (define data (runtime-data rt))
  (cond
    [(not (coded-data? data)) #f]
    [(hash-has-key? (runtime-typed rt) (rplan-class plan)) #f]
    [else
     (define cache (hash-ref! (runtime-retrieves rt) (rplan-codes-key plan) make-hasheq))
     (or (hash-ref cache w #f)
         (let* ([codes (asked-codes rt w)]
                [coded (coded-data-coded data)]
                [records (and codes (if (procedure-arity-includes? coded 4)
                                        (coded type (elm-retrieve-code-property r) codes m)
                                        (coded type (elm-retrieve-code-property r) codes)))])
           (and records
                (let* ([qualified (string-append (model-name m) "." type)]
                       [matches? (code-matcher w env)]
                       [read (rplan-codes plan)]
                       [answer (for*/list ([x (in-list records)]
                                           [n (in-value (record->node m x qualified))]
                                           #:when (matches? (read n)))
                                 n)])
                  (hash-set! cache w answer)
                  answer))))]))
;; asked-codes : Runtime codes-value -> (listof String) | #f   the codes a record must hold one of
;; to match: a value set's members' (#f when it is not available — the retrieve says so when it
;; filters — or holds more than a search would take), or the codes given
(define most-asked-codes 500)
(define (asked-codes rt w)
  (cond
    [(cql-obj? w)
     (define url (obj-field w 'id))
     (define v (and (string? url) (runtime-vocabulary rt url)))
     (and v (<= (hash-count (vocabulary-members v)) most-asked-codes)
          (remove-duplicates (for/list ([k (in-hash-keys (vocabulary-members v))]) (cdr k))))]
    [(list? w)
     (define codes (for*/list ([x (in-list w)] [c (in-list (node-codes x))]) (cql-code-code c)))
     (and (pair? codes) (andmap string? codes) (remove-duplicates codes))]
    [else #f]))

;; A RetrievePlan is what a retrieve node asks of a model's class, worked out once per node (and
;; again only if the node meets another model or class): the Keys of its answers in a runtime's
;; caches, how a record's codes at its code property are read (#f: it names no code property), and
;; how the value sets a profile maps there are read (#f: none), and whether a record holds what the
;; retrieve's profile fixes (#f: it fixes nothing, or the retrieve names no profile).
(struct rplan (m type class codes-key mapped-key groups-key codes value-sets conforms))
(define retrieve-plans (make-weak-hasheq))    ; elm-retrieve -> RetrievePlan
(define (retrieve-plan r m type [lib #f])
  (define p (hash-ref retrieve-plans r #f))
  (cond [(and p (eq? (rplan-m p) m) (eq? (rplan-type p) type)) p]
        [else
         (define property (elm-retrieve-code-property r))
         (define ck (class-key m type))
         (define p (rplan m type ck
                          (and property (property-key ck 'codes property))
                          (and property (property-key ck 'mapped property))
                          (and property (property-key ck 'groups property))
                          (and property (code-reader m type property))
                          (and property (mapped-value-set-reader (elm-retrieve-template-id r) property))
                          (profile-conformer (elm-retrieve-template-id r) lib)))
         (hash-set! retrieve-plans r p)
         p]))

;; profile-conformer : template-id rlib|#f -> (Node -> Boolean) | #f   a retrieve by a profile keeps
;; the records that hold what the profile FIXES at its own elements (a Pin: element, value,
;; required? — model/profile-pins.rkt): two profiles of one type are told apart so (QI-Core's
;; request and its request NOT to do). The profile is the class of that identifier in a model the
;; library uses (its version of the guide), else in the newest installed one. A record that has
;; the element holds the value in each of its values; one without it conforms unless the profile
;; requires the element. Nothing else of the profile is held (the manual's Limits).
(define (profile-conformer template-id lib)
  (define pins
    (cond
      [(not template-id) '()]
      [(and lib (for/first ([m (in-hash-values (rlib-models lib))]
                            #:when (for/or ([c (in-hash-values (model-classes m))])
                                     (equal? (class-info-identifier c) template-id)))
                  m))
       => (lambda (m) (model-profile-pins m template-id))]
      [(find-profile-class template-id) => (lambda (found) (model-profile-pins (car found) template-id))]
      [else '()]))
  (and (pair? pins)
       (let ([steps (for/list ([p (in-list pins)]) (list (map-field (car p))))])
         (lambda (n)
           (for/and ([p (in-list pins)] [s (in-list steps)])
             (define vs (map scalar-of (walk-mapped-path (list n) s)))
             (if (null? vs)
                 (not (caddr p))
                 (andmap (lambda (v) (equal? v (cadr p))) vs)))))))

;; code-filtered : Runtime RetrievePlan codes-value env records -> records
;; the records whose codes at the property match: whether one does depends only on the (system, code)
;; pairs it holds, so the class's records are grouped by those pairs once a runtime (`code-groups`)
;; and each retrieve asks each group once, the matching groups' records back in their own order. A
;; patient's 48,554 Observations fall in a few hundred groups.
(define (code-filtered rt plan w env all)
  (define codes (rplan-codes plan))
  (define matches? (code-matcher w env))
  (cond
    [(not (current-code-index?)) (filter (lambda (n) (matches? (codes n))) all)]
    [else
     (define hits (for/list ([g (in-list (code-groups rt plan all))] #:when (matches? (car g))) (cdr g)))
     (cond [(null? hits) '()]
           [(null? (cdr hits)) (map cdr (car hits))]
           [else (map cdr (sort (apply append hits) < #:key car))])]))
;; code-groups : Runtime RetrievePlan records -> (listof (cons codes (listof (cons position node))))
;; the class's records by the (system, code) pairs at the property, each group with one record's
;; codes and its records in order
(define (code-groups rt plan all)
  (define codes (rplan-codes plan))
  (hash-ref! (runtime-retrieves rt) (rplan-groups-key plan)
             (lambda ()
               (define groups (make-hash))      ; pairs -> (mcons codes reversed-records)
               (define order '())
               (for ([n (in-list all)] [i (in-naturals)])
                 (define cs (codes n))
                 (define key (code-key cs))
                 (define g (hash-ref groups key #f))
                 (if g
                     (set-mcdr! g (cons (cons i n) (mcdr g)))
                     (let ([g (mcons cs (list (cons i n)))]) (hash-set! groups key g) (set! order (cons g order)))))
               (for/list ([g (in-list (reverse order))]) (cons (mcar g) (reverse (mcdr g)))))))

;; code-key : (listof cql-code) -> key   the (system, code) pairs, as one string when each is text
(define (code-key cs)
  (match cs
    [(list c) #:when (and (string? (cql-code-code c)) (string? (cql-code-system c)))
     (string-append (cql-code-system c) "|" (cql-code-code c))]
    [_ (for/list ([c (in-list cs)]) (cons (cql-code-system c) (cql-code-code c)))]))

;; mapped-value-set-reader : template-id property -> (ModelNode -> (listof url))|#f   when the profile
;; (a class of an installed mapping model, by identifier) maps a System.ValueSet alternative at the
;; property, the reader of that alternative's path over the target data — the urls it names (the
;; mapping's function, a ValueSet constructor from its url, is the reading of the url)
(define value-set-readers (make-hash))
(define (mapped-value-set-reader template-id property)
  (hash-ref! value-set-readers (cons template-id property)
             (lambda ()
               (define found (and template-id property (find-profile-class template-id)))
               (define target (and found (model-element-target (car found) (cdr found) property)))
               (define term (and target (for/first ([alt (in-list (parse-mapping target))]
                                                    #:when (equal? (car alt) "System.ValueSet"))
                                          (cdr alt))))
               (define path (let unwrap ([t term]) (match t [(map-call _ a) (unwrap a)] [(map-path 'parent steps) steps] [_ #f])))
               (and path (lambda (n) (filter string? (map scalar-of (walk-mapped-path (list n) path))))))))
;; scalar-of : value -> value   a record written as a bare scalar (FHIR's uri, canonical) as its System
;; value, through its model's scalar element
(define (scalar-of v)
  (define s (and (model-node? v) (not (hash? (model-node-data v)))
                 (representation-scalar-element (model-representation (model-node-model v)))))
  (if s (node-property v s) v))
;; walk-mapped-path : (listof value) steps -> (listof value)   a mapping path over data: a field of
;; each item (lists flattened; a System value's own `value` is itself), a filter keeping the items
;; whose condition paths read the given text
(define (walk-mapped-path vs steps)
  (define (field v f)
    (cond [(model-node? v) (let ([r (node-property v f)]) (cond [(list? r) r] [(cql-null? r) '()] [else (list r)]))]
          [(and (string? v) (equal? f "value")) (list v)]
          [else '()]))
  (for/fold ([vs vs]) ([s (in-list steps)])
    (match s
      [(map-field f) (append-map (lambda (v) (field v f)) vs)]
      [(map-filter conds)
       (filter (lambda (v) (for/and ([c (in-list conds)])
                             (member (cdr c) (map scalar-of (walk-mapped-path (list v) (map map-field (car c)))))))
               vs)])))

;; retrieve-class : data-type Env -> (values Model class-name)   `{url}Type`: the model the library's
;; `using` names with that url (version and all), else any installed model with it
(define (retrieve-class data-type env)
  (define lib (ienv-lib env))
  (if lib
      (let ([known (hash-ref! retrieve-classes (rlib-models lib) make-weak-hasheq)])
        (define mc (or (hash-ref known data-type #f)
                       (let-values ([(m c) (find-retrieve-class data-type lib)])
                         (define mc (cons m c)) (hash-set! known data-type mc) mc)))
        (values (car mc) (cdr mc)))
      (find-retrieve-class data-type #f)))
;; the answers of a library's `using`s, by the ELM's own string (each retrieve node's; another string
;; of the same text is only looked up again)
(define retrieve-classes (make-weak-hasheq))       ; rlib-models -> (hasheq data-type -> (cons Model class))
(define (find-retrieve-class data-type lib)
  (define parts (type-reference data-type))
  (define url (car parts))
  (define m (or (and url lib (hash-ref (rlib-models lib) url #f))
                (and url (find-model-by-url url))
                (fail (format "no data model is installed for ~a" data-type))))
  (values m (cdr parts)))
;; type-reference : `{url}Type` -> (cons url|#f class-name)   read once per type-name string (a
;; retrieve's is the ELM's own string, asked again for every patient)
(define type-references (make-weak-hash))
(define (type-reference data-type)
  (hash-ref! type-references data-type
             (lambda () (cons (let ([x (regexp-match #rx"^{([^}]*)}" data-type)]) (and x (cadr x)))
                              (simple-name data-type)))))

;; model-type-ref? : type-name -> boolean   `{url}X` where url is a data model's (not System's)
(define model-urls (make-weak-hash))
(define model-type-refs (make-weak-hash))
(define (model-type-ref? n)
  (hash-ref! model-type-refs n
             (lambda ()
               (define url (let ([x (regexp-match #rx"^{([^}]*)}" n)]) (and x (cadr x))))
               (and url (hash-ref! model-urls url (lambda () (and (find-model-by-url url) #t)))))))

;; code-reader : model type code-property -> (node -> codes)   how a record's codes at the property
;; are read: along the property's CodePath (code-path.rkt: resolved once against the model) when the
;; model fixes its shape, else by the generic navigation
(define (code-reader m type property)
  (define steps (string-split property "."))
  (define path (resolve-code-path m (string-append (model-name m) "." type) property))
  (lambda (n)
    (define c (and path (code-path-codes path (model-node-data n))))
    (if (list? c) c (node-codes (navigate-path n steps)))))
;; code-matcher : codes-value Env -> (codes -> boolean)   whether codes match the codes value: a value
;; set by membership, a list of codes by `~`
(define (code-matcher w env)
  (cond [(cql-obj? w) (lambda (have) (ormap (lambda (c) (in-vocabulary? c w env)) have))]
        [(list? w) (lambda (have) (for*/or ([c (in-list have)] [x (in-list w)]) (code-match? c x)))]
        [else (lambda (_have) #f)]))
(define (code-match? c w)
  (for/or ([x (in-list (node-codes w))])
    (and (equal? (cql-code-code c) (cql-code-code x))
         (or (not (cql-code-system x)) (not (cql-code-system c)) (equal? (cql-code-system c) (cql-code-system x))))))
(define (generic-codes n property) (node-codes (navigate-path n (string-split property "."))))
(define (navigate-path v steps)
  (for/fold ([v v]) ([s (in-list steps)])
    (cond [(list? v) (append-map (lambda (x) (let ([r (navigate-path x (list s))]) (if (list? r) r (list r)))) v)]
          [(model-node? v) (node-property-all v s)]
          [else cql-null])))

;; in-vocabulary? : code-ish ValueSet|CodeSystem-obj env -> boolean   membership by (system, code);
;; a String matches the code in any system. An unavailable value set is an error, never false.
(define (in-vocabulary? c vs env)
  (define rt (or (ienv-rt env) (fail "terminology membership needs a terminology source")))
  (define url (obj-field vs 'id))
  (define v (or (runtime-vocabulary rt url) (fail (format "value set ~a is not available" url))))
  (for/or ([x (in-list (node-codes c))])
    (if (cql-code-system x)
        (hash-ref (vocabulary-members v) (cons (cql-code-system x) (cql-code-code x)) #f)
        ;; a code without a system matches a member with that code in any system
        (hash-ref ((vocabulary-codes v)) (cql-code-code x) #f))))

;; query aliases and lets live in the operand table (OperandRef, AliasRef and QueryLetRef all read it)
(define (lookup-operand name env)
  (let ([v (hash-ref (ienv-operands env) name unbound)])
    (if (eq? v unbound) (fail (format "unbound alias ~a" name)) v)))
;; unbound : what an operand look-up answers for a name with no value (no failure thunk made a call)
(define unbound (string->uninterned-symbol "unbound"))

;; the row a ByExpression/ByColumn sort key is evaluated against (IdentifierRef resolves on it)
(define current-sort-row (make-parameter #f))

;; ---- literals --------------------------------------------------------------
(define (eval-literal vt v)
  (case vt
    [("Integer") (string->number v)]
    [("Long") (fp-long (string->number v))]
    [("Decimal") (or (parse-decimal v) (fail (format "bad decimal ~a" v)))]
    [("String") v]
    [("Boolean") (string=? v "true")]
    [("Date") (or (parse-fp-date v) (fail (format "bad date ~a" v)))]
    [("DateTime") (or (parse-fp-datetime v) (fail (format "bad dateTime ~a" v)))]
    [("Time") (or (parse-fp-time v) (fail (format "bad time ~a" v)))]
    [else (fail (format "unsupported literal type ~a" vt))]))

;; ---- temporal constructors / components ------------------------------------
;; ci : (or ELM #f) Env -> (or exact-integer #f)   evaluate a component operand to an integer, or #f
(define (ci x env) (and x (let ([v (eval-elm x env)]) (if (cql-null? v) #f (->int-val v)))))

;; cnum : (or ELM #f) Env -> (or real #f)   evaluate a numeric operand (e.g. a tz-offset in hours)
(define (cnum x env) (and x (let ([v (eval-elm x env)]) (if (cql-null? v) #f (num->real v)))))

;; build-instance : String (Listof (cons Symbol CqlValue)) -> CqlValue
;; the known System class selectors build their carrier; anything else is a structured tuple
(define (build-instance class-type fields) ((instance-maker class-type) fields))
;; instance-maker : class-type -> ((listof (cons Symbol CqlValue)) -> CqlValue)   the class read once
(define (instance-maker class-type*)
  ;; the System namespace is optional: "{urn:hl7-org:elm-types:r1}Code" = "System.Code" = "Code"
  (define class-type (let ([m (regexp-match #rx"^{urn:hl7-org:elm-types:r1}(.*)$" class-type*)]) (if m (cadr m) class-type*)))
  (define ((field fields) k) (cond [(assq k fields) => cdr] [else cql-null]))
  (define ((string-field fields) k) (let ([v ((field fields) k)]) (if (string? v) v #f)))
  (case class-type
    [("Code" "System.Code")
     (lambda (fields) (define fs (string-field fields)) (cql-code (fs 'code) (fs 'system) (fs 'version) (fs 'display)))]
    [("Concept" "System.Concept")
     (lambda (fields)
       (cql-concept (let ([c ((field fields) 'codes)]) (cond [(list? c) c] [(cql-code? c) (list c)] [else '()]))
                    ((string-field fields) 'display)))]
    [("Quantity" "System.Quantity")
     (lambda (fields)
       (let ([v ((field fields) 'value)]) (if (num? v) (fp-quantity (->dec v) (or ((string-field fields) 'unit) "1") #f) cql-null)))]
    [("Ratio" "System.Ratio")
     (lambda (fields)
       (define n ((field fields) 'numerator))
       (define d ((field fields) 'denominator))
       (if (and (fp-quantity? n) (fp-quantity? d)) (cql-ratio n d) cql-null))]
    [else (lambda (fields) (cql-obj class-type (for/hash ([kv (in-list fields)]) (values (car kv) (cdr kv)))))]))

;; singleton from : the sole element of a list (empty -> null, >1 -> error)
(define (singleton-from x)
  (cond [(cql-null? x) cql-null] [(not (list? x)) cql-null]
        [(null? x) cql-null] [(null? (cdr x)) (car x)] [else (fail "List contains more than one element")]))

;; ---- operator registry -----------------------------------------------------
;; The operator catalogue is DATA (the HTDP move): the interpreter core stays a small structural
;; recursion over ELM nodes, and operator application is one O(1) hash lookup — the CQL analog of
;; fhirpath/functions.rkt's fn registry.
;;
;; An Op is (op Boolean Impl):
;;   - eager (lazy? = #f): Impl is (Listof CqlValue) Env -> CqlValue  (operands pre-evaluated)
;;   - lazy  (lazy? = #t): Impl is (Listof ELM-node) Env -> CqlValue  (Impl evaluates what it needs,
;;                          so And/Or/Implies can short-circuit on a decisive operand)
(struct op (lazy? impl) #:transparent)
(define OPS (make-hash))                                  ; op-name(string) -> op
(define (def-op! name lazy? impl) (hash-set! OPS name (op lazy? impl)))
(define (op-count) (hash-count OPS))                      ; coverage introspection

;; apply-op : String (Listof ELM-node) Env -> CqlValue
(define (apply-op name raw-operands env)
  (define o (hash-ref OPS name (lambda () (fail (format "unsupported operator ~a" name)))))
  (if (op-lazy? o)
      ((op-impl o) raw-operands env)
      ((op-impl o) (map (lambda (x) (eval-elm x env)) raw-operands) env)))

;; registration shorthands: unary (one value), nary (the value list), lazy (raw ELM operands + env)
(define (def-unary! name f) (def-op! name #f (lambda (vals _e) (f (car vals)))))
(define (def-nary!  name f) (def-op! name #f (lambda (vals _e) (f vals))))
(define (def-lazy!  name f) (def-op! name #t f))

;; ---- unary operators -------------------------------------------------------
(def-unary! "Negate"
  (lambda (x) (cond [(cql-null? x) cql-null]
                    [(exact-integer? x) (- x)] [(fp-long? x) (fp-long (- (fp-long-v x)))]
                    [(fp-decimal? x) (decimal-negate x)]
                    [(fp-quantity? x) (fp-quantity (decimal-negate (->dec (fp-quantity-value x))) (fp-quantity-unit x) #f)]
                    [else (fail "cannot negate")])))

(def-unary! "Not"     (lambda (x) (three-not x)))
(def-unary! "ToList"  (lambda (x) (if (cql-null? x) '() (list x))))
(def-unary! "Exists"  (lambda (x) (and (list? x) (pair? (drop-nulls x)))))  ; true iff a non-null element exists
(def-unary! "IsNull"  cql-null?)
(def-unary! "IsTrue"  (lambda (x) (eq? x #t)))
(def-unary! "IsFalse" (lambda (x) (eq? x #f)))
(def-unary! "Abs"     (lambda (x) (cond [(cql-null? x) cql-null]
                                        [(fp-quantity? x) (fp-quantity (dec-abs (->dec (fp-quantity-value x))) (fp-quantity-unit x) #f)]
                                        [else (num-map x abs (lambda (d) (dec-abs d)))])))
(def-unary! "Ceiling" (lambda (x) (nn x (lambda () (int-guard (ceil-int x))))))
(def-unary! "Floor"   (lambda (x) (nn x (lambda () (int-guard (floor-int x))))))
(def-unary! "Truncate" (lambda (x) (nn x (lambda () (int-guard (truncate-int x))))))
(def-unary! "Predecessor" (lambda (x) (step-or-fail x -1)))
(def-unary! "Successor"   (lambda (x) (step-or-fail x 1)))
(def-unary! "ToDate"      (lambda (x) (to-temporal x 'date)))
(def-unary! "ToDateTime"  (lambda (x) (to-temporal x 'datetime)))
(def-unary! "ToTime"      (lambda (x) (to-temporal x 'time)))

;; nullary Now/Today/TimeOfDay read the single evaluation-time moment from the env
(def-unary! "Precision" (lambda (x) (precision-of x)))

(def-nary!  "LowBoundary"  (lambda (vs) (boundary (car vs) (cadr vs) #t)))
(def-nary!  "HighBoundary" (lambda (vs) (boundary (car vs) (cadr vs) #f)))
(def-op! "Now"       #f (lambda (_vs env) (or (ienv-now env) cql-null)))
(def-op! "Today"     #f (lambda (_vs env) (component-from 'date (ienv-now env))))
(def-op! "TimeOfDay" #f (lambda (_vs env) (component-from 'time (ienv-now env))))
(def-unary! "Ln"      (lambda (x) (nn x (lambda () (let ([v (num->real x)])
                                                     (cond [(zero? v) (fail "Ln(0) overflows")]   ; -inf
                                                           [(< v 0) cql-null]                     ; NaN
                                                           [else (safe-float->dec (log (exact->inexact v)))]))))))
(def-unary! "Exp"     (lambda (x) (nn x (lambda () (safe-float->dec (exp (exact->inexact (num->real x))))))))
(def-unary! "ToString" (lambda (x) (cond [(cql-null? x) cql-null]
                                         [(moment? x) (moment->plain-string x)]
                                         [else (render x)])))
(def-unary! "ToInteger" (lambda (x) (to-integer x)))
(def-unary! "ToLong"  (lambda (x) (if (cql-null? x) cql-null (fp-long (->int-val x)))))
(def-unary! "ToDecimal" (lambda (x) (cond [(cql-null? x) cql-null] [(string? x) (or (parse-decimal x) cql-null)]
                                          [(num? x) (->dec x)] [else cql-null])))
(def-unary! "ToBoolean" (lambda (x) (to-boolean x)))
(def-unary! "ToQuantity" (lambda (x) (to-quantity x)))
(def-unary! "Upper"   (lambda (x) (str-map x string-upcase)))
(def-unary! "Lower"   (lambda (x) (str-map x string-downcase)))
(def-unary! "Count"   (lambda (x) (if (list? x) (length (drop-nulls x)) cql-null)))
(def-unary! "Length"  (lambda (x) (cond [(string? x) (string-length x)] [(list? x) (length x)]
                                        [(cql-null-list? x) 0]           ; a list-typed null is empty
                                        [(cql-null? x) cql-null] [else (fail "Length")])))
(def-unary! "First"   (lambda (x) (if (and (list? x) (pair? x)) (car x) cql-null)))
(def-unary! "Last"    (lambda (x) (if (and (list? x) (pair? x)) (last x) cql-null)))
(def-unary! "Distinct" (lambda (x) (if (list? x) (dedup x) cql-null)))
(def-unary! "Sum"     (lambda (x) (aggregate x (lambda (a b) (arith + decimal-add a b)) 0)))
(def-unary! "Min"     (lambda (x) (aggregate-cmp x -1)))
(def-unary! "Max"     (lambda (x) (aggregate-cmp x 1)))
(def-unary! "Avg"     (lambda (x) (avg x)))

;; interval accessors / operators
(def-unary! "Start"   (lambda (x) (iv-start x)))

(def-unary! "End"     (lambda (x) (iv-end x)))
(def-unary! "Width"   (lambda (x) (iv-width x)))
(def-unary! "PointFrom" (lambda (x) (iv-point x)))
(def-unary! "SingletonFrom" (lambda (x) (singleton-from x)))

;; collapse X [per q]: the per-quantity is accepted; intervals merge when they overlap or meet (the
;; per granularity is not applied separately — at the day-level data the measures use, the same)
(def-nary! "Collapse" (lambda (xs) (collapse-intervals (car xs))))

(def-nary!  "Expand"  (lambda (vs) (expand-interval (car vs) (and (pair? (cdr vs)) (cadr vs)))))

;; list operators (Skip, Take and Tail are Slices: the translator writes them so, ELM has no others)
(def-nary!  "Slice"   (lambda (vs) (lst-slice (car vs)
                                              (if (>= (length vs) 2) (cadr vs) cql-null)
                                              (if (>= (length vs) 3) (caddr vs) cql-null))))
(def-unary! "descendents" (lambda (x) cql-null))    ; structural traversal: null/scalars have none
(def-unary! "ToConcept" (lambda (x) (cond [(cql-null? x) cql-null]
                                          [(cql-code? x) (cql-concept (list x) (cql-code-display x))]
                                          [(cql-concept? x) x] [else cql-null])))
(def-unary! "ToCode"    (lambda (x) (if (cql-code? x) x cql-null)))
(def-nary!  "IndexOf" (lambda (vs) (lst-index-of (car vs) (cadr vs))))
(def-unary! "Flatten" (lambda (x) (flatten-list x)))

;; aggregate functions
(def-unary! "AllTrue" (lambda (x) (all-true x)))

(def-unary! "AnyTrue" (lambda (x) (any-true x)))
(def-unary! "Product" (lambda (x) (aggregate x (lambda (a b) (arith * decimal-mul a b)) 1)))
(def-unary! "Mode"    (lambda (x) (mode x)))
(def-unary! "Median"  (lambda (x) (median x)))
(def-unary! "Variance" (lambda (x) (variance x #f)))
(def-unary! "StdDev"  (lambda (x) (stddev x #f)))
(def-unary! "PopulationVariance" (lambda (x) (variance x #t)))
(def-unary! "PopulationStdDev" (lambda (x) (stddev x #t)))
(def-unary! "GeometricMean" (lambda (x) (geometric-mean x)))

;; string functions
(def-nary!  "Split"   (lambda (vs) (str-split (car vs) (cadr vs))))

(def-nary!  "LastPositionOf" (lambda (vs) (last-position-of (car vs) (cadr vs))))
(def-nary!  "Matches" (lambda (vs) (str2 vs (lambda (s p) (regexp-match? (pregexp (string-append "^(?:" p ")$")) s)))))
(def-nary!  "ReplaceMatches"
  (lambda (vs) (if (ormap cql-null? vs) cql-null
                   ;; the CQL replacement string uses \x escapes for literals; unescape, then quote for
                   ;; Racket's replacement syntax (where & and \ are special)
                   (regexp-replace* (pregexp (cadr vs)) (car vs)
                                    (regexp-replace-quote (regexp-replace* #px"\\\\(.)" (caddr vs) "\\1"))))))

;; Message(source, condition, code, severity, message): returns source; an 'Error' severity with a
;; true condition raises (per spec, Error messages halt evaluation).
(def-nary!  "Message"
  (lambda (vs)
    (define cond? (and (>= (length vs) 2) (eq? (cadr vs) #t)))
    (define severity (and (>= (length vs) 4) (list-ref vs 3)))
    (if (and cond? (equal? severity "Error"))
        (fail (format "Message error: ~a" (if (>= (length vs) 5) (list-ref vs 4) "")))
        (car vs))))
(define (nn x th) (if (cql-null? x) cql-null (th)))
(define (num-map x int-f dec-f)
  (cond [(cql-null? x) cql-null] [(int-like? x) (wrap-int (int-f (->int x)) (fp-long? x))]
        [(fp-decimal? x) (dec-f x)] [else (fail "numeric expected")]))
(define (str-map x f) (if (string? x) (f x) cql-null))

;; ---- n-ary / binary operators ----------------------------------------------
;; arithmetic (Add/Subtract also do temporal duration arithmetic when the left operand is a moment)
(def-nary! "Add"      (lambda (vs) (bin vs add-values)))

(def-nary! "Subtract" (lambda (vs) (bin vs sub-values)))
(def-nary! "Multiply" (lambda (vs) (bin vs mul-values)))
(def-nary! "Divide"   (lambda (vs) (bin vs divide)))
(def-nary! "TruncatedDivide" (lambda (vs) (bin vs trunc-div)))
(def-nary! "Modulo"   (lambda (vs) (bin vs modulo-op)))
(def-nary! "Power"    (lambda (vs) (bin vs power)))
(def-nary! "Log"      (lambda (vs) (bin vs (lambda (a b) (let ([av (num->real a)] [bv (num->real b)])
                                                           (if (or (<= av 0) (<= bv 0) (= bv 1)) cql-null
                                                               (safe-float->dec (/ (log (exact->inexact av)) (log (exact->inexact bv))))))))))
(def-nary! "Round"    (lambda (vs) (round-op vs)))
;; ConvertQuantity(q, unit): q expressed in `unit` (UCUM; calendar words read as their UCUM units, as
;; FHIR data write them: 90 'days' -> 90 'd'); null when either is null or the units do not convert
(def-nary! "ConvertQuantity"
  (lambda (vs)
    (match vs
      [(list (? fp-quantity? q) (? string? u))
       (define (ucum x) (let ([d (duration-unit x)]) (if d (hash-ref ucum-of-duration d) x)))
       (define r (quantity-add (make-quantity (parse-decimal "0") (ucum u))
                               (fp-quantity (fp-quantity-value q) (ucum (fp-quantity-unit q)) #f)))
       (if r (fp-quantity (fp-quantity-value r) u #f) cql-null)]
      [_ cql-null])))
(define ucum-of-duration
  (hash "year" "a" "month" "mo" "week" "wk" "day" "d" "hour" "h" "minute" "min" "second" "s" "millisecond" "ms"))

;; string
(def-nary! "Concatenate" (lambda (vs) (concat vs)))

(def-nary! "Combine"  (lambda (vs) (combine vs)))
(def-nary! "Substring" (lambda (vs) (substring-op vs)))
(def-nary! "StartsWith" (lambda (vs) (str2 vs (lambda (s p) (and (>= (string-length s) (string-length p)) (string=? (substring s 0 (string-length p)) p))))))
(def-nary! "EndsWith"   (lambda (vs) (str2 vs (lambda (s p) (and (>= (string-length s) (string-length p)) (string=? (substring s (- (string-length s) (string-length p))) p))))))
(def-nary! "PositionOf" (lambda (vs) (position-of vs)))
(def-nary! "Indexer"  (lambda (vs) (indexer vs)))

;; comparison / equality
(def-nary! "Equal"    (lambda (vs) (equal-op vs)))

(def-nary! "Equivalent" (lambda (vs) (equivalent vs)))
(def-nary! "Less"     (lambda (vs) (compare-op vs (lambda (c) (< c 0)))))
(def-nary! "Greater"  (lambda (vs) (compare-op vs (lambda (c) (> c 0)))))
(def-nary! "LessOrEqual" (lambda (vs) (compare-op vs (lambda (c) (<= c 0)))))
(def-nary! "GreaterOrEqual" (lambda (vs) (compare-op vs (lambda (c) (>= c 0)))))

;; logical (three-valued, short-circuit on a decisive operand — also avoids errors in unreached branches)
(def-lazy! "And"      (lambda (ops env) (and-lazy (car ops) (cadr ops) env)))

(def-lazy! "Or"       (lambda (ops env) (or-lazy (car ops) (cadr ops) env)))
(def-nary! "Xor"      (lambda (vs) (three-xor vs)))
(def-lazy! "Implies"  (lambda (ops env) (implies-lazy (car ops) (cadr ops) env)))

;; membership / set
(def-nary! "In"       (lambda (vs) (in-op (car vs) (cadr vs))))

(def-nary! "Contains" (lambda (vs) (in-op (cadr vs) (car vs))))
(def-nary! "Union"    (lambda (vs) (set-op vs 'union)))
(def-nary! "Intersect" (lambda (vs) (set-op vs 'intersect)))
(def-nary! "Except"   (lambda (vs) (set-op vs 'except)))

;; null
(def-nary! "Coalesce" (lambda (vs) (coalesce vs)))

;; ---- strings ---------------------------------------------------------------
(define (concat vals)
  (if (ormap cql-null? vals) cql-null (apply string-append (map ->str vals))))
(define (combine vals)
  ;; Combine(list) or Combine(list, sep) ; an empty (or all-null) list -> null
  (define lst (car vals))
  (define sep (if (and (pair? (cdr vals)) (string? (cadr vals))) (cadr vals) ""))
  (cond [(not (list? lst)) cql-null]
        [(null? (drop-nulls lst)) cql-null]
        [else (join (map ->str (drop-nulls lst)) sep)]))
;; a model's primitive (FHIR's `given`, a list of FHIR.string where no conversion was written) joins
;; as its System value, not its printed form (`Combine(name.given, ' ')` gave `"Ann" "Marie"`)
(define (->str x) (let ([v (scalar-of x)]) (if (string? v) v (render v))))
(define (join xs sep) (cond [(null? xs) ""] [(null? (cdr xs)) (car xs)] [else (string-append (car xs) sep (join (cdr xs) sep))]))
(define (str2 vals f) (bin vals (lambda (a b) (and (string? a) (string? b) (f a b)))))
(define (substring-op vals)
  (define s (car vals))
  (cond [(cql-null? s) cql-null]
        [(cql-null? (cadr vals)) cql-null]
        [else (define start (->int-val (cadr vals)))
              (define len (and (>= (length vals) 3) (not (cql-null? (caddr vals))) (->int-val (caddr vals))))
              (define n (string-length s))
              (cond [(and (= start 0) (= n 0)) ""]
                    [(or (< start 0) (>= start n)) cql-null]
                    [len (substring s start (min n (+ start (max 0 len))))]
                    [else (substring s start)])]))
(define (position-of vals)
  ;; PositionOf(pattern, string) -> 0-based index or -1
  (define pat (car vals)) (define s (cadr vals))
  (if (or (cql-null? pat) (cql-null? s)) cql-null
      (let ([i (find-substring s pat)]) (or i -1))))
(define (find-substring s pat)
  (define n (string-length s)) (define m (string-length pat))
  (let loop ([i 0]) (cond [(> (+ i m) n) #f] [(string=? (substring s i (+ i m)) pat) i] [else (loop (add1 i))])))
(define (indexer vals)
  (define x (car vals)) (define i (cadr vals))
  (cond [(or (cql-null? x) (cql-null-list? x) (cql-null? i)) cql-null]
        [(string? x) (if (and (>= (->int i) 0) (< (->int i) (string-length x))) (string (string-ref x (->int i))) cql-null)]
        [(list? x) (if (and (>= (->int i) 0) (< (->int i) (length x))) (list-ref x (->int i)) cql-null)]
        [else (fail "Indexer")]))

;; and/or/implies are LAZY: they take the raw ELM operands + env and short-circuit on a decisive
;; operand (false for And, true for Or, false-antecedent for Implies), so an error or expensive
;; computation in the unreached branch never fires. Result is CQL three-valued.
;; and-lazy : ELM ELM Env -> Boolean|Null
(define (and-lazy a b env) (and-values (eval-elm a env) (lambda () (eval-elm b env))))
(define (or-lazy a b env) (or-values (eval-elm a env) (lambda () (eval-elm b env))))
;; implies-lazy : ELM ELM Env -> Boolean|Null   (false antecedent => true, without evaluating b)
(define (implies-lazy a b env) (implies-values (eval-elm a env) (lambda () (eval-elm b env))))

;; and-values / or-values / implies-values : CqlValue (-> CqlValue) -> Boolean|Null   the logic itself,
;; given the first operand's value and a thunk for the second (called only when it can decide);
;; shared by the tree walker above and the compiled evaluator
(define (and-values av next)
  (cond [(eq? av #f) #f]
        [else (define bv (next))
              (cond [(eq? bv #f) #f] [(and (eq? av #t) (eq? bv #t)) #t] [else cql-null])]))
(define (or-values av next)
  (cond [(eq? av #t) #t]
        [else (define bv (next))
              (cond [(eq? bv #t) #t] [(and (eq? av #f) (eq? bv #f)) #f] [else cql-null])]))
(define (implies-values av next)
  (cond [(eq? av #f) #t]
        [else (define bv (next))
              (cond [(eq? bv #t) #t] [(and (eq? av #t) (eq? bv #f)) #f] [else cql-null])]))

;; coalesce : (Listof CqlValue) -> CqlValue   first non-null argument; the single-LIST form
;; coalesces the list's elements (Coalesce({null, 'a'}) = 'a')
(define (coalesce vals)
  (define vs (if (and (= 1 (length vals)) (list? (car vals))) (car vals) vals))
  (let loop ([vs vs]) (cond [(null? vs) cql-null] [(cql-null? (car vs)) (loop (cdr vs))] [else (car vs)])))

;; ---- aggregates ------------------------------------------------------------
;; aggregate : CqlValue (CqlValue CqlValue -> CqlValue) Any -> CqlValue   fold over non-null elements
(define (aggregate x f _seed)
  (cond [(not (list? x)) cql-null]
        [else (define nn (drop-nulls x))
              (if (null? nn) cql-null (foldl (lambda (e acc) (f acc e)) (car nn) (cdr nn)))]))

;; aggregate-cmp : CqlValue (or -1 1) -> CqlValue   min (dir=-1) / max (dir=1) over non-null elements
(define (aggregate-cmp x dir)
  (cond [(not (list? x)) cql-null]
        [else (define nn (drop-nulls x))
              (if (null? nn) cql-null
                  (foldl (lambda (e acc) (if (= (sgn (cql-compare e acc)) dir) e acc)) (car nn) (cdr nn)))]))

;; avg : CqlValue -> CqlValue   arithmetic mean (Decimal) over non-null elements
;; avg : the mean of the values that are there — of Decimals a Decimal, of Quantities a Quantity
;; (CQL defines both: their sum, by `+`, over how many there are)
(define (avg x)
  (cond [(not (list? x)) cql-null]
        [else (define nn (drop-nulls x))
              (cond [(null? nn) cql-null]
                    [(ormap fp-quantity? nn)
                     (divide (foldl (lambda (e acc) (arith + decimal-add acc e)) (car nn) (cdr nn))
                             (integer->decimal (length nn)))]
                    [else (decimal-div (foldl (lambda (e acc) (decimal-add acc (->dec e))) (integer->decimal 0) nn)
                                       (integer->decimal (length nn)))])]))

;; ---- list operators --------------------------------------------------------
(define (lst? x) (and (list? x) #t))
;; lst-slice : CqlValue CqlValue CqlValue -> CqlValue
;; Slice(list [, start [, end]]): null start/end default to the whole extent; a NEGATIVE index counts
;; from the end (-2 -> the last two). Out-of-range windows clamp to the empty list.
(define (lst-slice x s e)
  (cond [(cql-null? x) cql-null] [(not (lst? x)) cql-null]
        [else (define n (length x))
              (define (norm i dflt) (cond [(cql-null? i) dflt]
                                          [else (define v (->int-val i)) (if (< v 0) (max 0 (+ n v)) v)]))
              (define start (min n (norm s 0)))
              (define end (min n (norm e n)))
              (if (> start end) '() (take (drop x start) (- end start)))]))
(define (lst-index-of x el)
  (cond [(cql-null? x) cql-null] [(not (lst? x)) cql-null] [(cql-null? el) cql-null]   ; IndexOf(_, null) = null
        [else (let loop ([i 0] [xs x]) (cond [(null? xs) -1] [(cql-eq? (car xs) el) i] [else (loop (add1 i) (cdr xs))]))]))
(define (flatten-list x)
  (cond [(cql-null? x) cql-null] [(not (lst? x)) cql-null]
        [else (append-map (lambda (e) (if (list? e) e (list e))) x)]))

;; ---- more aggregates -------------------------------------------------------
;; all-true / any-true : CqlValue -> Boolean   null elements are ignored (empty/null list: #t / #f).
;; NOTE: must not use findf to look for #f — the found element IS #f, indistinguishable from not-found.
(define (all-true x) (cond [(cql-null? x) #t] [(not (lst? x)) #t] [else (not (for/or ([e (in-list x)]) (eq? e #f)))]))
(define (any-true x) (cond [(cql-null? x) #f] [(not (lst? x)) #f] [else (for/or ([e (in-list x)]) (eq? e #t))]))
(define (median x)
  (cond [(not (lst? x)) cql-null]
        [else (define nn (sort (drop-nulls x) (lambda (a b) (< (cql-compare a b) 0))))
              (define n (length nn))
              (cond [(zero? n) cql-null]
                    ;; of Quantities a Quantity: the middle one, or the mean of the middle two
                    [(ormap fp-quantity? nn)
                     (if (odd? n)
                         (list-ref nn (quotient n 2))
                         (avg (list (list-ref nn (sub1 (quotient n 2))) (list-ref nn (quotient n 2)))))]
                    [(odd? n) (->dec (list-ref nn (quotient n 2)))]
                    [else (decimal-div (decimal-add (->dec (list-ref nn (sub1 (quotient n 2)))) (->dec (list-ref nn (quotient n 2))))
                                       (integer->decimal 2))])]))
(define (mode x)
  (cond [(not (lst? x)) cql-null]
        [else (define nn (drop-nulls x)) (define counts (make-hash))
              (cond [(null? nn) cql-null]
                    [else (for ([e (in-list nn)]) (hash-update! counts (render e) (lambda (c) (cons (add1 (car c)) e)) (cons 0 e)))
                          (cdr (argmax car (hash-values counts)))])]))
(define (variance x pop?)
  (cond [(not (lst? x)) cql-null]
        [else (define nn (map (lambda (e) (decimal->exact (->dec e))) (drop-nulls x)))
              (define n (length nn))
              (cond [(< n (if pop? 1 2)) cql-null]
                    [else (define mean (/ (apply + nn) n))
                          (define ss (apply + (map (lambda (v) (* (- v mean) (- v mean))) nn)))
                          (rat->dec (/ ss (if pop? n (sub1 n))))])]))
(define (stddev x pop?)
  (define v (variance x pop?))
  (if (cql-null? v) cql-null (dec8 (sqrt (exact->inexact (decimal->exact v))))))
(define (geometric-mean x)
  (cond [(not (lst? x)) cql-null]
        [else (define nn (map (lambda (e) (exact->inexact (decimal->exact (->dec e)))) (drop-nulls x)))
              (if (null? nn) cql-null (rat->dec (expt (apply * nn) (/ 1.0 (length nn)))))]))

;; ---- more string functions -------------------------------------------------
(define (str-split s sep)
  (cond [(cql-null? s) cql-null]
        [(not (string? s)) cql-null]
        [(cql-null? sep) (list s)]                      ; null separator -> the whole string, one element
        [(not (string? sep)) cql-null]
        [else (string-split s sep #:trim? #f)]))
(define (last-position-of pat s)
  (cond [(or (cql-null? pat) (cql-null? s)) cql-null]
        [else (define n (string-length s)) (define m (string-length pat))
              (let loop ([i (- n m)]) (cond [(< i 0) -1] [(string=? (substring s i (+ i m)) pat) i] [else (loop (sub1 i))]))]))

;; ---- query engine ----------------------------------------------------------
;; distinct-return? : ELM|#f (#t|'all|#f) -> Boolean   a query's results are distinct when it has a
;; return that does not say `all`: ELM's ReturnClause is distinct unless it states otherwise (its
;; schema's default), and so is CQL's `return`. A query with no return answers its source's items.
(define (distinct-return? ret ret-distinct) (and ret (not (eq? ret-distinct 'all))))

;; run-query : sources lets where ret ret-distinct sort agg Env -> CqlValue
;; sources/lets are (Listof (cons string elm)); agg is (list name distinct? starting-elm body-elm)|#f.
;; ev : (ELM Env -> CqlValue) evaluates the query's parts: the tree walker by default, the compiled
;; evaluator from a compiled query (one query engine, so both evaluators share its semantics)
(define (run-query sources lets rels where ret ret-distinct sort agg env [ev eval-elm])
  (define srcs (map (lambda (s) (cons (car s) (ev (cdr s) env))) sources))
  (cond
    [(ormap (lambda (s) (cql-null? (cdr s))) srcs) cql-null]
    [else
     (define aliases (map car srcs))
     ;; a query whose sources are all single values answers a single value (the first row's, or null)
     (define scalar-single? (andmap (lambda (s) (not (list? (cdr s)))) srcs))
     (define elem-lists (map (lambda (s) (if (list? (cdr s)) (cdr s) (list (cdr s)))) srcs))
     (define rows (query-cartesian aliases elem-lists))
     (define row-envs (map (lambda (row) (apply-lets (row-env env row) lets ev)) rows))
     (define related (filter (lambda (e) (andmap (lambda (r) (relationship-holds? r e ev)) rels)) row-envs))
     (define kept (if where (filter (lambda (e) (eq? (ev where e) #t)) related) related))
     (cond
       [agg (run-aggregate agg aliases kept env ev)]
       [else
        (define results (map (lambda (e) (row-result ret aliases e ev)) kept))
        (define r1 (if (distinct-return? ret ret-distinct) (dedup results) results))
        (define r2 (if sort (sort-by-items r1 sort env ev) r1))
        (if scalar-single? (if (pair? r2) (car r2) cql-null) r2)])]))

;; compile-query : … -> Compiled   a query whose one source has no let, relationship, sort or
;; aggregate (most of what rules write: `X where …`, `X return …`) runs as one loop over the source
;; with its parts compiled once; any other goes through run-query. The same rows in the same order:
;; a null source is null, a list source a list, a single value the value its row returns or null.
(define (compile-query sources lets rels where ret ret-distinct sort agg)
  (match sources
    [(list (cons alias src))
     #:when (and (null? lets) (null? rels) (not sort) (not agg) (not (experiment-off? "QUERY_LOOP")))
     (define csrc (compile-elm src))
     (define cwhere (and where (compile-elm where)))
     (define cret (and ret (compile-elm ret)))
     (define distinct? (distinct-return? ret ret-distinct))
     (lambda (env)
       (define s (csrc env))
       (cond
         [(cql-null? s) cql-null]
         [else
          (define operands (ienv-operands env))
          (define results
            (for*/list ([v (in-list (if (list? s) s (list s)))]
                        [e (in-value (struct-copy ienv env [operands (hash-set operands alias v)]))]
                        #:when (or (not cwhere) (eq? (cwhere e) #t)))
              (if cret (cret e) v)))
          (define r (if distinct? (dedup results) results))
          (cond [(list? s) r] [(pair? r) (car r)] [else cql-null])]))]
    [_ (lambda (env) (run-query sources lets rels where ret ret-distinct sort agg env eval-elm/compiled))]))

;; relationship-holds? : elm-relationship Env -> boolean   with: some related row satisfies such-that ;
;; without: none does
(define (relationship-holds? r env [ev eval-elm])
  (define src (ev (elm-relationship-expression r) env))
  (define items (cond [(cql-null? src) '()] [(list? src) src] [else (list src)]))
  (define any? (for/or ([v (in-list items)])
                 (eq? #t (ev (elm-relationship-such-that r)
                             (row-env env (hash (elm-relationship-alias r) v))))))
  (if (eq? (elm-relationship-kind r) 'with) any? (not any?)))

;; sort-by-items : (Listof CqlValue) (Listof elm-sort-by) Env -> (Listof CqlValue)
;; a single ByDirection sorts the values themselves; ByColumn/ByExpression sort by a key per row
;; (stable, keys compared in order)
(define (sort-by-items xs items env [ev eval-elm])
  (match items
    [(list (elm-sort-by 'direction dir _)) (sort-values xs (string->symbol dir))]
    [_
     (define (key-of b x)
       (parameterize ([current-sort-row x])
         (match b
           [(elm-sort-by 'column _ path) (eval-property x path)]
           [(elm-sort-by 'expression _ e) (ev e env)]
           [(elm-sort-by 'direction _ _) x])))
     (sort xs (lambda (a b)
                (let loop ([bs items])
                  (cond [(null? bs) #f]
                        [else
                         (define c (total-compare (key-of (car bs) a) (key-of (car bs) b)))
                         (define c* (if (member (elm-sort-by-direction (car bs)) '("desc" "descending")) (- c) c))
                         (cond [(< c* 0) #t] [(> c* 0) #f] [else (loop (cdr bs))])]))))]))
(define (query-cartesian aliases lists)
  (if (null? aliases) (list (hash))
      (append-map (lambda (v) (map (lambda (r) (hash-set r (car aliases) v))
                                   (query-cartesian (cdr aliases) (cdr lists))))
                  (car lists))))
(define (row-env base row)
  (struct-copy ienv base [operands (for/fold ([h (ienv-operands base)]) ([(k v) (in-hash row)]) (hash-set h k v))]))
(define (apply-lets env lets [ev eval-elm])
  (for/fold ([e env]) ([l (in-list lets)])
    (struct-copy ienv e [operands (hash-set (ienv-operands e) (car l) (ev (cdr l) e))])))
(define (row-result ret aliases e [ev eval-elm])
  (cond [ret (ev ret e)]
        [(= 1 (length aliases)) (hash-ref (ienv-operands e) (car aliases))]
        [else (cql-tuple (for/hash ([a (in-list aliases)]) (values (string->symbol a) (hash-ref (ienv-operands e) a))))]))

;; sort-values : (Listof CqlValue) ('asc|'ascending|'desc|'descending) -> (Listof CqlValue)
;; Sorting needs a TOTAL order, so undecidable pairs (mixed-precision moments) fall back to a
;; deterministic tiebreak: component-wise with an absent component sorting FIRST (so @2012-10-05
;; precedes @2012-10-05T10, per the reference implementation).
(define (sort-values xs dir)
  (sort xs (lambda (a b) (define c (total-compare a b)) (if (memq dir '(desc descending)) (> c 0) (< c 0)))))
(define (run-aggregate agg aliases kept env [ev eval-elm])
  (define name (car agg)) (define adist (cadr agg)) (define start-elm (caddr agg)) (define body (cadddr agg))
  (define rows (if adist (dedup-rows kept aliases) kept))
  (define start (if start-elm (ev start-elm env) cql-null))
  (foldl (lambda (e acc) (ev body (struct-copy ienv e [operands (hash-set (ienv-operands e) name acc)])))
         start rows))

;; dedup row-envs by their alias-value tuple (for `aggregate distinct`)
(define (dedup-rows envs aliases)
  (define seen (make-hash)) (define out '())
  (for ([e (in-list envs)])
    (define key (map (lambda (a) (render (hash-ref (ienv-operands e) a))) aliases))
    (unless (hash-ref seen key #f) (hash-set! seen key #t) (set! out (cons e out))))
  (reverse out))

;; ---- control flow ----------------------------------------------------------
(define (eval-if c t e env)
  (define cv (eval-elm c env))
  (if (eq? cv #t) (eval-elm t env) (eval-elm e env)))   ; false or null -> else
(define (eval-case comparand items els env)
  (define cmp (and comparand (eval-elm comparand env)))
  (let loop ([its items])
    (cond
      [(null? its) (if els (eval-elm els env) cql-null)]
      [else (define it (car its))
            (define w (eval-elm (elm-case-item-when it) env))
            (define hit (if comparand (cql-eq? cmp w) (eq? w #t)))
            (if hit (eval-elm (elm-case-item-then it) env) (loop (cdr its)))])))

;; ---- navigation / functions / types ---------------------------------------
(define (eval-property v path) ((property-accessor path) v))

;; property-accessor : path -> (CqlValue -> CqlValue)   a dotted path (`birthDate.value`) navigates
;; step by step; the path is split once, here, not on every access (the compiled evaluator keeps
;; the accessor; eval-property builds it per call)
(define (property-accessor path)
  (if (regexp-match? #rx"[.]" path)
      (let ([steps (map step-reader (string-split path "."))])
        (lambda (v) (for/fold ([x v]) ([s (in-list steps)]) (s x))))
      (step-reader path)))

;; step-reader : step -> (CqlValue -> CqlValue)   property-step with the model's element reader made
;; once for the step (its inline cache lives as long as the accessor: a compiled Property node's)
(define (step-reader path)
  (define read (node-property-reader path))
  (if (experiment-off? "PROPERTY_CACHE")
      (lambda (v) (property-step v path))
      (lambda (v) (if (model-node? v) (read v) (property-step v path)))))

;; property-step : CqlValue step -> CqlValue   one step of a property path
(define (property-step v path)
  (cond [(cql-null? v) cql-null]
        [(model-node? v) (node-property v path)]
        [(cql-tuple? v) (hash-ref (cql-tuple-fields v) (string->symbol path) cql-null)]
        ;; an instance of a model's class written in the library (`FHIR.Coding { system: … }`)
        [(cql-obj? v) (hash-ref (cql-obj-fields v) (string->symbol path) cql-null)]
        [(cql-code? v) (or (case path [("code") (cql-code-code v)] [("system") (cql-code-system v)]
                                      [("version") (cql-code-version v)] [("display") (cql-code-display v)] [else #f])
                           cql-null)]
        [(cql-concept? v) (case path [("codes") (cql-concept-codes v)] [("display") (or (cql-concept-display v) cql-null)] [else cql-null])]
        [(cql-interval? v) (case path [("low") (or (cql-interval-low v) cql-null)] [("high") (or (cql-interval-high v) cql-null)]
                             [("lowClosed") (cql-interval-low-closed? v)] [("highClosed") (cql-interval-high-closed? v)] [else cql-null])]
        ;; System.Quantity's value and unit, System.Ratio's numerator and denominator
        [(fp-quantity? v) (case path [("value") (->dec (fp-quantity-value v))] [("unit") (fp-quantity-unit v)] [else cql-null])]
        [(cql-ratio? v) (case path [("numerator") (cql-ratio-numerator v)] [("denominator") (cql-ratio-denominator v)] [else cql-null])]
        [else cql-null]))          ; slice-1: property on non-tuples is undecidable -> null
(define (eval-function name args env [run eval-elm])
  (define f (hash-ref (ienv-funcs env) name (lambda () (fail (format "unknown function ~a" name)))))
  (define ops (elm-function-def-operands f))
  (define env* (struct-copy ienv env
                            [operands (for/fold ([h (hash)]) ([o (in-list ops)] [a (in-list args)])
                                        (hash-set h (elm-operand-def-name o) a))]))
  (define body (elm-function-def-expression f))
  (when (eq? body (quote external)) (fail (format "external function ~a has no implementation" name)))
  (run body env*))
;; eval-is : value type -> boolean   `is`: a named type by the value's class; Interval<T> when the
;; value is an interval whose bounds (those not null) are T; List<T> when every element is T; a
;; choice when any member is
(define (eval-is v type*)
  (define type (if (string? type*) (elm-named-type type*) type*))
  (cond [(cql-null? v) #f]
        [(and (model-node? v) (elm-named-type? type)) (node-is? v (elm-named-type-name type))]
        [(and (cql-obj? v) (elm-named-type? type) (model-type-ref? (elm-named-type-name type)))
         (class-is? (cql-obj-class v) (elm-named-type-name type))]
        [(elm-named-type? type) (value-is-type? v (elm-named-type-name type))]
        [(elm-interval-type? type)
         (and (cql-interval? v)
              (for/and ([b (list (cql-interval-low v) (cql-interval-high v))] #:unless (or (not b) (cql-null? b)))
                (eval-is b (elm-interval-type-point type))))]
        [(elm-list-type? type) (and (list? v) (andmap (lambda (x) (or (cql-null? x) (eval-is x (elm-list-type-element type)))) v))]
        [(elm-choice-type? type) (ormap (lambda (c) (eval-is v c)) (elm-choice-type-types type))]
        [else #f]))
(define simple-names (make-weak-hash))   ; qualified name -> simple name (a pure function, memoised)
(define (simple-name qn)
  (hash-ref! simple-names qn (lambda () (let ([m (regexp-match #rx"}([^}]+)$" qn)]) (if m (cadr m) qn)))))
(define (value-is-type? v qn)
  (define t (simple-name qn))
  (case t
    [("Integer") (exact-integer? v)] [("Long") (fp-long? v)] [("Decimal") (fp-decimal? v)]
    [("String") (string? v)] [("Boolean") (boolean? v)] [("Quantity") (fp-quantity? v)]
    [("Date" "DateTime" "Time") (moment? v)]
    [("Code") (cql-code? v)] [("Concept") (cql-concept? v)]
    ;; class hierarchy: ValueSet and CodeSystem are Vocabularies
    [("Vocabulary") (and (cql-obj? v) (member (obj-class-simple v) '("ValueSet" "CodeSystem" "Vocabulary")) #t)]
    [("ValueSet" "CodeSystem") (and (cql-obj? v) (string=? (obj-class-simple v) t))]
    [else #f]))
(define (obj-class-simple o) (simple-name (regexp-replace #px"^System\\." (cql-obj-class o) "")))
(define (convert-to v to-type)
  (if (cql-null? v) cql-null
      (case to-type
        [("String") (if (moment? v) (moment->plain-string v) (render v))] [("Integer") (to-integer v)] [("Long") (fp-long (->int-val v))]
        [("Decimal") (->dec v)] [("Boolean") (to-boolean v)] [("Quantity") (to-quantity v)]
        [("Date") (to-temporal (if (moment? v) v (render v)) 'date)]
        [("DateTime") (to-temporal (if (moment? v) v (render v)) 'datetime)]
        [("Time") (to-temporal (if (moment? v) v (render v)) 'time)]
        [else cql-null])))
(define (to-integer x)
  (cond [(cql-null? x) cql-null] [(exact-integer? x) x] [(fp-long? x) (fp-long-v x)]
        [(string? x) (or (string->number x) cql-null)] [(fp-decimal? x) (truncate-int x)] [else cql-null]))
(define (to-boolean x)
  (cond [(cql-null? x) cql-null] [(boolean? x) x]
        [(string? x) (cond [(member (string-downcase x) '("true" "t" "yes" "y" "1")) #t]
                           [(member (string-downcase x) '("false" "f" "no" "n" "0")) #f] [else cql-null])]
        [else cql-null]))
(define (to-quantity x)
  (cond [(cql-null? x) cql-null] [(fp-quantity? x) x] [(num? x) (make-quantity (->dec x) "1")]
        [(string? x) (let ([m (regexp-match #px"^([0-9.]+)\\s*'([^']*)'$" x)])
                       (if m (make-quantity (or (parse-decimal (cadr m)) (integer->decimal 0)) (caddr m)) cql-null))]
        [else cql-null]))
;; ---- what the Core IR route reads (cql/ir/*) -------------------------------------------------
;; The IR's lowering and back ends (cql/ir) are a third evaluator over THIS module's algebra and
;; runtime: they call the same procedures the two evaluators here call, so each operation means one
;; thing. Provided without contracts, as the engine's own modules call one another.
(module+ native
  (provide declined property-accessor instance-maker as-value record-class fail callee-native))

(module+ ir
  (provide (struct-out ienv) (struct-out op) OPS
           eval-literal build-instance as-value eval-is convert-to retrieve in-valueset-apply
           precision-apply call-library-function eval-function property-accessor eval-property
           current-sort-row table-reader target-reader in-library force-value target-lib rlib-value rlib-params rlib-terms
           rlib-defs obj-field and-values or-values implies-values unbound dedup-rows lazy-logic distinct-return?
           simple-name experiment-off?))

(module+ test
  (require rackunit
           (only-in "parser/parse.rkt" parse-cql-expr)
           (only-in "compile.rkt" compile-expr)
           (only-in fhir/result/result ok-value))
  ;; end-to-end: parse -> compile -> eval a bare expression
  (define (E s) (eval-elm (ok-value (compile-expr (ok-value (parse-cql-expr s)))) (make-ienv)))
  (check-equal? (E "1 + 2") 3)
  (check-equal? (E "2 * 3 + 1") 7)
  (check-equal? (E "10 - 4 * 2") 2)
  (check-equal? (decimal->string (E "3.0 + 0.14")) "3.14")
  (check-equal? (E "7 div 2") 3)
  (check-equal? (E "7 mod 3") 1)
  (check-equal? (E "2 ^ 10") 1024)
  (check-equal? (E "'a' + 'b'") "ab")
  (check-equal? (E "'a' & 'b'") "ab")
  (check-true (cql-null? (E "'a' + null")))     ; + is null-propagating
  (check-equal? (E "'x' & null") "x")            ; & treats null as ''
  (check-equal? (E "1 = 1") #t)
  (check-equal? (E "1 = 2") #f)
  (check-equal? (E "1 != 2") #t)
  (check-equal? (E "3 > 2") #t)
  (check-equal? (E "2 >= 2") #t)
  (check-equal? (E "'abc' < 'abd'") #t)
  (check-equal? (E "true and false") #f)
  (check-true (cql-null? (E "true and null")))
  (check-equal? (E "true or null") #t)
  (check-equal? (E "not true") #f)
  (check-equal? (E "-5") -5)
  (check-equal? (E "Abs(-3)") 3)
  (check-equal? (E "if 1 < 2 then 'yes' else 'no'") "yes")
  (check-equal? (E "case when false then 1 when true then 2 else 3 end") 2)
  (check-equal? (E "{1, 2, 3}") (list 1 2 3))
  (check-equal? (E "Count({1, 2, 3})") 3)
  (check-equal? (E "First({4, 5, 6})") 4)
  (check-equal? (E "5 in {1, 5, 9}") #t)
  (check-equal? (E "5 in Interval[1, 10]") #t)
  (check-equal? (E "10 in Interval[1, 10)") #f)
  (check-equal? (E "{1, 2} union {2, 3}") (list 1 2 3))
  (check-equal? (E "{1, 2, 3} intersect {2, 3, 4}") (list 2 3))
  (check-equal? (E "Coalesce(null, null, 7)") 7)
  (check-equal? (E "ToString(42)") "42")
  (check-equal? (E "ToInteger('15')") 15)
  (check-equal? (E "Upper('abc')") "ABC")
  (check-equal? (E "5 is Integer") #t)
  (check-equal? (E "convert 5 to String") "5")
  ;; library run with cross references
  (require (only-in "parser/parse.rkt" parse-cql) (only-in "compile.rkt" compile-library))
  (define results (run-library (ok-value (compile-library (ok-value (parse-cql "define A: 3 + 4\ndefine B: A * 2"))))))
  (check-equal? (hash-ref results "A") 7)
  (check-equal? (hash-ref results "B") 14)
  ;; in `sort by`, a fluent function without a target applies to the row ($this)
  (define sorted (run-library (ok-value (compile-library (ok-value (parse-cql "define fluent function Neg(x Integer): -x\ndefine S: ({3, 1, 2}) v sort by Neg() asc"))))))
  (check-equal? (hash-ref sorted "S") '(3 2 1))

  ;; ---- the closure compiler ----
  ;; the compiled evaluator gives the tree walker's value (tests/evaluator-test.rkt does this for
  ;; every expression of the HL7 suite and every definition of the two library corpora)
  (define (node s) (ok-value (compile-expr (ok-value (parse-cql-expr s)))))
  (for ([s (in-list '("1 + 2" "3.0 + 0.14" "'a' & null" "true and null" "false and (1 / 0 = 1)" "null or true"
                      "if 1 < 2 then 'yes' else 'no'" "case 2 when 1 then 'a' when 2 then 'b' else 'c' end"
                      "{1, 2} union {2, 3}" "5 in Interval[1, 10]" "Tuple { a: 1, b: 'x' }.b"
                      "(from ({1, 2, 3}) X where X > 1 return X * 10)" "({3, 1, 2}) v sort desc"
                      "@2012-01-01T10:00 + 1 day" "Interval[@2012-01-01, @2012-12-31] overlaps Interval[@2012-06-01, @2013-01-01]"))])
    (define n (node s)) (define env (make-ienv))
    (check-equal? (eval-elm/compiled n env) (eval-elm n env) s))
  ;; compiling never raises: an error is raised when (and only if) the node runs, as the tree walker
  ;; does — an untaken branch with a bad literal or an unknown operator evaluates fine
  (define bad-literal (elm-literal "Decimal" "not-a-number"))
  (define unknown-op (elm-unary "NoSuchOperator" (elm-literal "Integer" "1") #f))
  (check-equal? (eval-elm/compiled (elm-if (elm-literal "Boolean" "true") (elm-literal "Integer" "1") bad-literal) (make-ienv)) 1)
  (check-equal? (eval-elm/compiled (elm-if (elm-literal "Boolean" "false") unknown-op (elm-literal "Integer" "2")) (make-ienv)) 2)
  (check-exn cql-error? (lambda () (eval-elm/compiled bad-literal (make-ienv))))
  (check-exn cql-error? (lambda () (eval-elm/compiled unknown-op (make-ienv))))
  ;; a node is compiled once
  (define n1 (node "1 + 2"))
  (check-eq? (compile-elm n1) (compile-elm n1))
  ;; run-library and libraries take the evaluator current-elm-evaluator names; both agree
  (define lib2 (ok-value (compile-library (ok-value (parse-cql "define A: 3 + 4\ndefine B: A * 2\ndefine C: (from ({1,2}) X return X + B)")))))
  (check-equal? (parameterize ([current-elm-evaluator 'tree]) (run-library lib2))
                (parameterize ([current-elm-evaluator 'compiled]) (run-library lib2)))

  ;; ---- per-runtime memo ----
  ;; a retrieve reads its type's resources once per runtime, however many definitions retrieve it
  (define reads 0)
  (define rt (runtime (lambda (type) (set! reads (add1 reads)) (list (hasheq 'resourceType type 'id "1"))) (lambda (u) #f) #f))
  (define lib3 (ok-value (compile-library (ok-value (parse-cql "using FHIR version '4.0.1'\ncontext Patient\ndefine A: [Condition]\ndefine B: [Condition]")))))
  (define rl3 (make-rlib lib3 (hash) rt (hash)))
  (check-equal? (length (rlib-value rl3 "A")) 1)
  (check-equal? (length (rlib-value rl3 "B")) 1)
  (check-equal? reads 1 "Condition is read once for the two definitions")
  ;; value set membership: a system-less code matches by code alone, through the memoised index
  (define vs-members (hash (cons "http://s" "a") #t (cons "http://s" "b") #t))
  (define rt2 (runtime (lambda (_t) '()) (lambda (u) (and (equal? u "http://vs") vs-members)) #f))
  (define env2 (struct-copy ienv (make-ienv) [rt rt2]))
  (define vs (cql-obj "ValueSet" (hash 'id "http://vs" 'version cql-null)))
  (check-true (in-vocabulary? (cql-code "a" #f #f #f) vs env2))
  (check-false (in-vocabulary? (cql-code "z" #f #f #f) vs env2))
  (check-true (in-vocabulary? (cql-code "b" "http://s" #f #f) vs env2))
  (check-false (in-vocabulary? (cql-code "b" "http://other" #f #f) vs env2)))

