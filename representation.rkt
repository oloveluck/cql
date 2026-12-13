#lang racket/base

;;; representation.rkt — any model's data as CQL values, navigated through the model.
;;;
;;; A model (model/modelinfo.rkt) says what its classes and elements ARE; a representation says how its
;;; data LOOKS, so the same engine reads FHIR, a model built on FHIR, or a model designed tomorrow. Data
;;; is JSON-shaped — objects, arrays and scalars, which is how FHIR JSON, NDJSON, a SQL row or a CSV
;;; record arrive — and a representation is a declaration about that shape, data rather than code:
;;;
;;; A Representation is (representation type-key choice scalar-element reference shapes choice-suffixes
;;;                                     type-prefix element-keys code-system-prefix profiles)
;;;   type-key       : symbol | #f        the key a record names its own class under (FHIR: resourceType);
;;;                                       #f: a record has the type it is declared or retrieved as
;;;   type-prefix    : string | #f        what precedes the class name under the type key (cqm-models'
;;;                                       QDM: "QDM::Diagnosis"); a name that is a System type rather than a
;;;                                       class (QDM::Code, QDM::Quantity) is a System value of that type
;;;   element-keys   : hash element -> (listof key)   the keys an element may be written under, the
;;;                                       first a record has wins, else the element's name (QDM's `code`
;;;                                       under `dataElementCodes`, a component's under `code`; `id`, else
;;;                                       mongoose's `_id`); a single-valued element written as a list
;;;                                       is its first item, while a retrieve's code filter sees them all
;;;   code-system-prefix : string | #f    what a code's system is read with when written bare (QDM's
;;;                                       OIDs, which the libraries declare as urn:oid: urls)
;;;   profiles       : (listof (list prefix 'present|'absent element))   a record of class B is the
;;;                                       model's class <prefix>B when the element is present (absent) —
;;;                                       QDM's PositiveX/NegativeX by negationRationale, as cqm-models
;;;                                       serves them; the first rule whose class exists and holds
;;;   choice         : 'suffixed | 'plain how a choice element is written: under name+Type
;;;                                       (FHIR: valueQuantity) or under its own name
;;;   choice-suffixes : hash CType -> (listof suffix)   for 'suffixed: the suffixes a member type is
;;;                                       written with, when not its own class name — a logical model's
;;;                                       Interval<DateTime> member is written whenPeriod, its String
;;;                                       member whenString, whenCode or whenUri
;;;   scalar-element : string | #f        the element through which a class may be written as a bare
;;;                                       scalar (FHIR's primitives: a JSON string is a FHIR.string's
;;;                                       `value`); #f: classes are always objects
;;;   scalar-sibling : string | #f        the prefix of the key BESIDE such a scalar under which the
;;;                                       record writes the class's other elements (FHIR: `_`, so
;;;                                       `_birthDate` holds birthDate's id and extensions); #f: a
;;;                                       scalar has nothing beside it
;;;;   reference      : 'typed | 'key      how a value names another record: 'typed — an object whose
;;;                                       `reference` is "Type/id" (any prefix) or a string of that
;;;                                       form; 'key — the value (or its `id`) is the other record's key
;;;   shapes         : Shapes             how System values that are not scalars are written
;;; A Shapes is (shapes interval-low interval-high concept-codes concept-display quantity-units):
;;;   the keys of an interval's bounds (CQL's: low, high; FHIR's Period: start, end), of a Concept's
;;;   codes and display (CQL's: codes, display; FHIR's CodeableConcept: coding, text), and the keys a
;;;   Quantity's unit is read from, first present wins (CQL's: unit; FHIR's Quantity: code, unit). A
;;;   Code is written with CQL's own names: code, system, version, display.
;;; A model's representation is declared beside its model file (`<model>.representation.rktd`, the
;;; settings below as data; FHIR's is model/fhir-4.0.1.representation.rktd) or registered for its name
;;; by a program; else it is the representation of a model it builds on; else `default-representation`.
;;;
;;; A ModelNode (value.rkt) is (model-node model type data): a value of the model's class `type` (a
;;; qualified name: "FHIR.Observation") and its data at that point. Property access follows the model:
;;; the element's declared type wraps the child; a choice reads whichever member is present and takes
;;; that member's type; a list-typed element is a list (absent = empty); the scalar element of a class
;;; written as a scalar is that scalar as a System value. An element the model maps elsewhere (a
;;; `target`) is an error: mapping expressions are not implemented, and reading nothing would be wrong.
;;;
;;; Codes are read the model's way too: a class with an implicit conversion to System.Code holds a
;;; code in its `code`, `system`, `version` and `display` elements (System.Code's own fields); a class
;;; converting to System.Concept holds its codes in its element that is a list of such a class.

(require racket/contract racket/match racket/string racket/list racket/promise
         "model/modelinfo.rkt"
         "value.rkt"
         (only-in fhirpath/decimal parse-decimal)
         (only-in fhirpath/quantity make-quantity)
         (only-in fhirpath/temporal-ops parse-fp-date parse-fp-datetime parse-fp-time
                  moment moment-kind moment-year moment-month moment-day moment-hour moment-minute moment-second
                  moment-frac moment-tzmin moment-prec))

;; node-property-reader : one element's reader, with an inline cache of its type by class. Not under a
;; contract: the interpreter calls the reader on every read, and an arrow contract on the procedure
;; it returns would check each call (the reader's argument is a model-node, checked by the caller)
(provide node-property-reader)
(provide
 (struct-out representation) (struct-out shapes)
 (contract-out
  [default-representation representation?]
  [register-representation! (-> string? representation? void?)]
  [model-representation (-> model? representation?)]
  [settings->representation (-> list? representation?)]
  [cql-shapes shapes?]
  [record->node   (->* (model? any/c) ((or/c string? #f)) model-node?)]
  [node-property  (-> model-node? string? any/c)]

  [node-property-all (-> model-node? string? any/c)]
  [node-is?       (-> model-node? string? boolean?)]
  [class-is?      (-> string? string? boolean?)]
  [node-codes     (-> any/c (listof cql-code?))]
  [qualified-type (-> model? string? string?)]
  [model-type-name? (-> string? boolean?)]
  [choice-key     (-> representation? string? any/c (or/c symbol? #f))]
  [choice-keys    (-> representation? string? any/c (listof symbol?))]
  [code-class?    (-> model? string? boolean?)]
  [concept-codings-element (-> model? string? (or/c string? #f))]
  [reference-key  (-> representation? any/c (or/c (cons/c (or/c string? #f) string?) #f))]
  [record-type-name (-> model? hash? (or/c string? #f))]
  ;; json-path-reader : model class (listof step) -> (json -> (listof json) | 'unshaped) | #f
  [json-path-reader (-> model? string? (listof string?) (or/c procedure? #f))]))

(struct representation (type-key choice scalar-element reference shapes choice-suffixes
                        type-prefix element-keys code-system-prefix profiles scalar-sibling) #:transparent)
(struct shapes (interval-low interval-high concept-codes concept-display quantity-units) #:transparent)
(define cql-shapes (shapes 'low 'high 'codes 'display '(unit)))
(define default-representation (representation #f 'plain #f 'key cql-shapes (hash) #f (hash) #f '() #f))

;; settings->representation : (listof (cons key value)) -> Representation   the declaration as data
;; (a model directory's `<model>.representation.rktd`): type-key, choice, scalar-element, reference,
;; shapes, choice-suffixes, type-prefix, element-keys, code-system-prefix, profiles
(define (settings->representation s)
  (define (get k d) (let ([p (assq k s)]) (if p (cdr p) d)))
  (define tk (get 'type-key #f))
  (define sh (get 'shapes '()))
  (define (sget k d) (let ([p (assq k sh)]) (if p (cdr p) d)))
  (representation (and tk (if (symbol? tk) tk (string->symbol tk)))
                  (get 'choice 'plain) (get 'scalar-element #f) (get 'reference 'key)
                  (shapes (sget 'interval-low 'low) (sget 'interval-high 'high) (sget 'concept-codes 'codes)
                          (sget 'concept-display 'display) (sget 'quantity-units '(unit)))
                  (for/hash ([e (in-list (get 'choice-suffixes '()))]) (values (settings-ctype (car e)) (cdr e)))
                  (get 'type-prefix #f)
                  (for/hash ([e (in-list (get 'element-keys '()))]) (values (car e) (map string->symbol (cdr e))))
                  (get 'code-system-prefix #f)
                  (get 'profiles '())
                  (get 'scalar-sibling #f)))
;; settings-ctype : datum -> CType   "DateTime" | (interval "DateTime") | (list "String") in a settings file
(define (settings-ctype d)
  (match d
    [(list 'interval x) (interval-ctype (settings-ctype x))]
    [(list 'list x) (list-ctype (settings-ctype x))]
    [(? string? x) x]))

(define representations (make-hash))   ; model name -> Representation
(define (register-representation! name r) (hash-set! representations name r))
(define by-model (make-weak-hasheq))
;; model-representation : model -> Representation   registered, else inherited, else the default
(define (model-representation m)
  (hash-ref! by-model m (lambda () (or (own-representation m) default-representation))))
(define (own-representation m)
  (or (let ([s (model-representation-settings m)]) (and s (settings->representation s)))
      (hash-ref representations (model-name m) #f)
      (for/or ([r (in-list (model-required-models m))]) (own-representation r))))

;; ---- types ------------------------------------------------------------------------------------
;; model-type-name? : CType-string -> boolean   a model class name ("FHIR.Period"), not a System one
(define (model-type-name? t) (regexp-match? #rx"[.]" t))
(define (local t) (let ([m (regexp-match #rx"[.]([^.]+)$" t)]) (if m (cadr m) t)))

;; qualified-type : model name -> qualified name   "{url}X" | "Ns.X" | "X" (the model's own X)
(define qualified-names (make-weak-hasheq))   ; model -> (hash name -> qualified name)
(define (qualified-type m qn)
  (hash-ref! (hash-ref! qualified-names m make-hash) qn (lambda () (qualified-type* m qn))))
(define (qualified-type* m qn)
  (cond [(regexp-match #rx"^{([^}]*)}(.*)$" qn)
         => (lambda (x)
              (define target (if (equal? (cadr x) (model-url m)) m (or (find-model-by-url (cadr x)) m)))
              (string-append (model-name target) "." (caddr x)))]
        [(regexp-match? #rx"[.]" qn) qn]
        [else (or (model-resolve-type m qn) (string-append (model-name m) "." qn))]))

;; record-type-name : model json -> qualified name|#f   the class a record names under the type key
;; (after the type prefix), refined by the first profile rule that holds
(define (record-type-name m j)
  (define r (model-representation m))
  (define n (named-type r j))
  (and n
       (if (null? (representation-profiles r))
           ;; no profile rules: the class depends on the name alone, so it is worked out once a name
           (let ([memo (hash-ref! record-classes m make-hash)])
             (or (hash-ref memo n #f)
                 (let ([c (or (model-resolve-type m n) (string-append (model-name m) "." n))]) (hash-set! memo n c) c)))
           (record-type-name/profiles m r j n))))
(define record-classes (make-weak-hasheq))   ; model -> (hash type-name -> qualified name)
(define (record-type-name/profiles m r j n)
  (and n
       (let ([base (or (model-resolve-type m n) (string-append (model-name m) "." n))])
         (or (for/first ([p (in-list (representation-profiles r))]
                         #:when (let ([present? (present? (hash-ref j (string->symbol (caddr p)) #f))])
                                  (if (eq? (cadr p) 'present) present? (not present?)))
                         [c (in-value (string-append (model-name m) "." (car p) (local base)))]
                         #:when (model-class m c))
               c)
             base))))
;; named-type : rep json -> string|#f   the name under the type key, its prefix removed
(define (named-type r j)
  (define tk (representation-type-key r))
  (define v (and tk (hash? j) (hash-ref j tk #f)))
  (define px (representation-type-prefix r))
  (and (string? v) (if (and px (string-prefix? v px)) (substring v (string-length px)) v)))
(define (present? v) (and v (not (eq? v 'null)) (not (equal? v '()))))
;; the System types a record may name instead of a class
(define system-type-names '("Code" "Concept" "Quantity" "Ratio" "Interval" "DateTime" "Date" "Time"))

;; record->node : model json [declared] -> ModelNode   a record, typed by its own type key, else as declared
(define (record->node m j [declared #f])
  (model-node m (or (and (hash? j) (record-type-name m j)) declared (string-append (model-name m) ".Any")) j))

;; choice-keys : rep element member-type -> (listof symbol)   the keys a choice member may be written
;; under: name + each suffix the representation gives the type, else name + the class's own name
(define (cap s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))
(define (choice-keys r name member)
  (define memo (hash-ref! choice-keys-memo r make-hash))
  (define k (cons name member))
  (or (hash-ref memo k #f)
      (let ([ks (choice-keys* r name member)]) (hash-set! memo k ks) ks)))
(define choice-keys-memo (make-weak-hasheq))       ; rep -> (cons element member) -> keys (asked for every read)
(define (choice-keys* r name member)
  (cond [(not (eq? (representation-choice r) 'suffixed)) (list (string->symbol name))]
        [(hash-ref (representation-choice-suffixes r) member #f)
         => (lambda (sfx) (for/list ([x (in-list sfx)]) (string->symbol (string-append name x))))]
        [(string? member) (list (string->symbol (string-append name (cap (local member)))))]
        [else '()]))
;; choice-key : rep element member-type -> symbol|#f   the one key, when the member has exactly one
(define (choice-key r name member)
  (define ks (choice-keys r name member))
  (and (= 1 (length ks)) (car ks)))

;; ---- properties ---------------------------------------------------------------------------------
;; node-property : ModelNode string -> CqlValue
(define (node-property n name)
  (read-property n name element-of))

;; node-property-reader : string -> (ModelNode -> CqlValue)   node-property for one element name, with
;; an inline cache: for the last (model, class) it read, the element's reader resolved once (what the
;; model says of the element, the JSON keys it is written under, how each value is wrapped or
;; converted), so a property in a query (one class, row after row) asks the model nothing.
;; read-property is the reference; tests/property-reader-test.rkt holds the two to the same values.
(define (node-property-reader name)
  (define last #f)                                     ; ClassReader of the last class read, replaced whole
  (define (element m type name)                        ; the reference route's cache, when switched off
    (element-of m type name))
  (if (getenv-off? "ELEMENT_READER")
      (lambda (n) (read-property n name element))
      (lambda (n)
        (define m (model-node-model n))
        (define type (model-node-type n))
        (define c (let ([c last])
                    (if (and c (eq? (class-reader-model c) m) (equal? (class-reader-type c) type))
                        c
                        (let ([c (make-class-reader m type name)]) (set! last c) c))))
        (define j (model-node-data n))
        (cond [(hash? j) ((force-reader (class-reader-object c)) j)]
              [(class-reader-scalar? c) ((force-reader (class-reader-scalar c)) j)]
              ;; an element other than the scalar's own, of a class written as a scalar: what the
              ;; record wrote beside it, if anything
              [else (let ([s (sibling-of n)]) (if s ((force-reader (class-reader-object c)) s) cql-null))]))))
(define (getenv-off? name)
  (let ([v (getenv "CQL_EXPERIMENT_OFF")]) (and v (member name (string-split v ",")) #t)))

;; A ClassReader is (class-reader model type object scalar): how one element is read from a record of
;; the class written as an object, and from one written as a scalar; each a promise of (json ->
;; CqlValue), made when first needed (asking the model for the element raises for an element the
;; model maps, and only when an object is read, as read-property does)
(struct class-reader (model type object scalar scalar?))   ; scalar? : the element is the scalar's own
(define (force-reader p) (force p))
(define (make-class-reader m type name)
  (define r (model-representation m))
  (class-reader m type
                (delay (element-reader m r name (element-of m type name)))
                (delay (if (equal? name (representation-scalar-element r))
                           (let ([st (model-element-type m type (representation-scalar-element r))])
                             (system-reader (if (string? st) st "String") r))
                           (lambda (j) cql-null)))
                (equal? name (representation-scalar-element r))))

;; element-reader : model rep element CType|#f -> (json-object -> CqlValue)   read-property's cases,
;; decided once for the element's type
(define (element-reader m r name t)
  (define key0 (string->symbol name))
  (define declared (hash-ref (representation-element-keys r) name '()))
  (define (key j) (if (null? declared) key0 (element-key r j name)))
  (match t
    [#f (define w (wrapper m r "Any"))
        (lambda (j) (let ([v (hash-ref j (key j) #f)]) (if v (w v) cql-null)))]
    [(? choice-ctype?)
     (cond
       [(eq? (representation-choice r) 'suffixed)
        ;; an Alternative is (vector key wrapper sibling-key|#f)
        (define alternatives (for*/list ([c (in-list (choice-members t))] [k (in-list (choice-keys r name c))])
                               (vector k (wrapper m r c) (sibling-key m r c k))))
        (lambda (j) (or (for/or ([a (in-list alternatives)])
                          (define v (hash-ref j (vector-ref a 0) #f))
                          (and v (beside ((vector-ref a 1) v) j (vector-ref a 2))))
                        cql-null))]
       [else (lambda (j) (let ([v (hash-ref j (key j) #f)]) (if v (wrap m r (plain-member m r t v) v) cql-null)))])]
    [(? list-ctype?)
     (define w (wrapper m r (ctype-element t)))
     (define sib (sibling-key m r (ctype-element t) key0))
     (lambda (j) (let ([v (hash-ref j (key j) #f)])
                   (cond [(list? v) (beside-each (for/list ([x (in-list v)]) (w x)) j sib)]
                         [v (list (w v))]
                         [else '()])))]
    [_ (define w (wrapper m r t))
       (define sib (sibling-key m r t key0))
       (if (null? declared)
           (lambda (j) (let ([v (hash-ref j key0 #f)]) (if v (beside (w v) j sib) cql-null)))
           (lambda (j) (let* ([k (key j)] [v (hash-ref j k #f)])
                         (cond [(and (pair? v) (memq k declared)) (w (car v))]
                               [(and (null? v) (memq k declared)) cql-null]
                               [v (w v)]
                               [else cql-null]))))]))

;; ---- what a record writes beside a scalar -------------------------------------------------------
;; A class written as a bare scalar (a FHIR primitive: `"birthDate": "1974-12-25"`) has nowhere to
;; hold its other elements, so a representation may write them in a SIBLING of the scalar's key
;; (`scalar-sibling`: FHIR's `_birthDate`, an object holding `id` and `extension`; for a list, a
;; list beside the list, a null where an item has none). The scalar's node is what it was (its data
;; the scalar, equal to any node of the same scalar); the sibling is kept beside it, by the node's
;; identity, and read when an element other than the scalar's own is asked of the node.
(define siblings (make-weak-hasheq))
;; sibling-of : model-node -> json-object|#f
(define (sibling-of n) (hash-ref siblings n #f))
;; sibling-key : model rep CType key -> symbol|#f   the key beside `key` for an element of a class
;; that may be written as a scalar (it has the scalar element), under a representation that has
;; siblings; #f for any other element (nothing more is asked of the record then)
(define (sibling-key m r t key)
  (define prefix (representation-scalar-sibling r))
  (define scalar (representation-scalar-element r))
  (and prefix scalar (string? t) (model-type-name? t) (model-element-type m t scalar)
       (string->symbol (string-append prefix (symbol->string key)))))
;; beside : CqlValue json-object symbol|#f -> CqlValue   the value, its sibling remembered when the
;; record writes one
(define (beside v j sib)
  (when (and sib (model-node? v))
    (define s (hash-ref j sib #f))
    (when (hash? s) (hash-set! siblings v s)))
  v)
;; beside-each : (listof CqlValue) json-object symbol|#f -> (listof CqlValue)   item by item
(define (beside-each vs j sib)
  (define ss (and sib (hash-ref j sib #f)))
  (when (list? ss)
    (for ([v (in-list vs)] [s (in-list ss)])
      (when (and (hash? s) (model-node? v)) (hash-set! siblings v s))))
  vs)

;; wrapper : model rep CType -> (json -> CqlValue)   wrap for one declared type, what depends only on
;; the type (a model class or a System type: a regular expression over its name) decided once; a
;; value naming its own class is read by wrap itself
(define (wrapper m r t)
  (define tk (representation-type-key r))
  (define model-typed? (and (string? t) (model-type-name? t)))
  (define convert (and (string? t) (not model-typed?) (system-reader t r)))
  (define any (string-append (model-name m) ".Any"))
  (lambda (v)
    (cond [(eq? v 'null) cql-null]
          [(and tk (hash? v) (hash-ref v tk #f)) (wrap m r t v)]
          [model-typed? (model-node m t v)]
          [convert (convert v)]
          [(and (interval-ctype? t) (hash? v)) (interval-value m r t v)]
          [else (model-node m any v)])))

;; system-reader : System type rep -> (json -> CqlValue)   system-value for one type; a type it has no
;; case for (String) reads a scalar as itself, decided here rather than after its ten cases
(define system-cases '("Boolean" "Integer" "Decimal" "Date" "DateTime" "Time" "Code" "Concept" "Quantity" "Ratio"))
(define (system-reader st r)
  (if (member st system-cases)
      (lambda (v) (system-value st v r))
      (lambda (v) (cond [(string? v) v] [(number? v) v] [(boolean? v) v] [else cql-null]))))

;; element-of : model class name -> CType|#f   the element's type, refusing an element the model maps
(define (element-of m type name)
  (define t (model-element-type m type name))
  (define target (and t (model-element-target m type name)))
  (when target
    (error 'cql (format "~a.~a maps to `~a`: element mappings are not supported" type name target)))
  t)

;; read-property : ModelNode string (model class name -> CType|#f) -> CqlValue
(define (read-property n name element)
  (define m (model-node-model n))
  (define r (model-representation m))
  (define j (model-node-data n))
  (define type (model-node-type n))
  (cond
    [(not (hash? j))                                   ; a class written as a scalar: its scalar element,
     (cond [(equal? name (representation-scalar-element r)) (scalar-value m type j)]
           ;; and what the record wrote beside the scalar (FHIR's `_name`), read as the class's object
           [(sibling-of n) => (lambda (s) (read-property (model-node m type s) name element))]
           [else cql-null])]
    [else
     (define t (element m type name))
     (define key (element-key r j name))
     (match t
       [#f (let ([v (hash-ref j key #f)]) (if v (wrap m r "Any" v) cql-null))]
       [(? choice-ctype?)
        (if (eq? (representation-choice r) 'suffixed)
            (or (for*/or ([c (in-list (choice-members t))] [k (in-list (choice-keys r name c))])
                  (define v (hash-ref j k #f))
                  (and v (beside (wrap m r c v) j (sibling-key m r c k))))
                cql-null)
            (let ([v (hash-ref j key #f)])
              (if v (wrap m r (plain-member m r t v) v) cql-null)))]
       [(? list-ctype?)
        (define el (ctype-element t))
        (define v (hash-ref j key #f))
        (cond [(list? v) (beside-each (for/list ([x (in-list v)]) (wrap m r el x)) j (sibling-key m r el key))]
              [v (list (wrap m r el v))]
              [else '()])]
       ;; a single-valued element the representation declares under a list key is its first item
       ;; (cqm-models' `code`); any other value is read as it is written
       [_ (let ([v (hash-ref j key #f)])
            (cond [(and (pair? v) (declared-key? r name key)) (wrap m r t (car v))]
                  [(and (null? v) (declared-key? r name key)) cql-null]
                  [v (beside (wrap m r t v) j (sibling-key m r t key))]
                  [else cql-null]))])]))
;; declared-key? : rep element key -> boolean   the record writes the element under a key the
;; representation declares for it
(define (declared-key? r name key) (and (memq key (hash-ref (representation-element-keys r) name '())) #t))

;; element-key : rep json element -> symbol   the key the record writes the element under
(define (element-key r j name)
  (or (for/first ([k (in-list (hash-ref (representation-element-keys r) name '()))] #:when (hash-has-key? j k)) k)
      (string->symbol name)))

;; json-path-reader : model class (listof step) -> (json -> (listof json) | 'unshaped) | #f
;; The values a path of elements reaches from a record of `class`, read from its JSON: what
;; `node-property` step after step reads (lists fanned out, absent and null values nothing), as the
;; JSON each value is written as, for a path whose shape the model fixes — each step an element the
;; model knows (no choice, no mapping, no representation-specific key, not the scalar element), every
;; step but the last of a model class, the last a model class too. #f for any other path. A record whose
;; JSON departs from that shape where `wrap` would read it otherwise — an object naming its own class
;; below the record, a list where one value is declared, a list in a list — answers 'unshaped, and is
;; read the generic way. (A patient's records are scoped by their references this way: the generic
;; reading was most of scoping a 54,427-record patient.)
(define (json-path-reader m class steps)
  (define r (model-representation m))
  ;; Step is (vector key many?)
  (define plan
    (let loop ([t class] [steps steps] [acc '()])
      (cond
        [(null? steps) (reverse acc)]
        [else
         (define name (car steps))
         (define et (model-element-type m t name))
         (define many? (and et (list-ctype? et)))
         (define next (if many? (ctype-element et) et))
         (and et (string? next) (model-type-name? next)
              (not (model-element-target m t name))
              (not (hash-has-key? (representation-element-keys r) name))
              (not (equal? name (representation-scalar-element r)))
              (loop next (cdr steps) (cons (vector (string->symbol name) many?) acc)))])))
  (and plan (pair? plan)
       (lambda (j)
         (let/ec escape
           (for/fold ([vs (list j)] [root? #t] #:result vs) ([step (in-list plan)])
             (define key (vector-ref step 0))
             (define many? (vector-ref step 1))
             (values
              (for*/list ([v (in-list vs)]
                          #:when (hash? v)
                          #:unless (and (not root?) (named-type r v) (escape 'unshaped))
                          [x (in-list (let ([x (hash-ref v key #f)])
                                        (cond [(or (not x) (eq? x 'null)) '()]
                                              [(list? x) (if many? x (escape 'unshaped))]
                                              [else (list x)])))]
                          #:unless (and (list? x) (escape 'unshaped))
                          #:unless (eq? x 'null))
                x)
              #f))))))

;; node-property-all : ModelNode string -> CqlValue   as node-property, but a single-valued element
;; written under a declared list key is every item (what a retrieve's code filter matches: cqm-models' getCode)
(define (node-property-all n name)
  (define j (model-node-data n))
  (define r (model-representation (model-node-model n)))
  (define t (and (hash? j) (model-element-type (model-node-model n) (model-node-type n) name)))
  (define key (and t (element-key r j name)))
  (define v (and t (string? t) (hash-ref j key #f)))
  (if (and (pair? v) (declared-key? r name key))
      (for/list ([x (in-list v)]) (wrap (model-node-model n) r t x))
      (node-property n name)))

;; plain-member : model rep choice-ctype json -> member CType   which member a plain choice's value is:
;; a record naming its class, else the first member whose shape the value has
(define (plain-member m r t v)
  (define members (choice-members t))
  (or (and (hash? v) (record-type-name m v))
      (for/first ([c (in-list members)] #:when (fits? c v)) c)
      (car members)))
(define (fits? c v)
  (match c
    [(? string? s) #:when (model-type-name? s) (hash? v)]
    ["Boolean" (boolean? v)]
    [(or "Integer" "Long") (exact-integer? v)]
    ["Decimal" (number? v)]
    [(or "String" "Date" "DateTime" "Time") (string? v)]
    ["Code" (and (hash? v) (hash-has-key? v 'code))]
    ["Quantity" (and (hash? v) (hash-has-key? v 'value) (not (hash-has-key? v 'code)))]
    ["Ratio" (and (hash? v) (hash-has-key? v 'numerator))]
    [(? interval-ctype?) (hash? v)]
    [_ #f]))

;; wrap : model rep CType json -> CqlValue   a System-typed element is converted, a model-typed one
;; wrapped; a record naming its own class takes that class
(define (wrap m r t v)
  (cond
    [(eq? v 'null) cql-null]
    [(and (hash? v) (named-type r v))
     => (lambda (n)
          (cond [(and (member n system-type-names) (not (model-resolve-type m n)))
                 (if (and (equal? n "Interval") (interval-ctype? t)) (interval-value m r t v) (system-value n v r))]
                ;; a record of a class this model (version) lacks, where a System type is declared, is
                ;; read as that type (QDM 5.5's DiagnosisComponent where 5.3 declares a Code)
                [(and (string? t) (not (model-type-name? t)) (not (equal? t "Any")) (not (model-resolve-type m n)))
                 (system-value t v r)]
                [else (record->node m v)]))]
    [(and (string? t) (model-type-name? t)) (model-node m t v)]
    [(string? t) (system-value t v r)]
    [(and (interval-ctype? t) (hash? v)) (interval-value m r t v)]
    [else (model-node m (string-append (model-name m) ".Any") v)]))

;; interval-value : model rep interval-ctype json -> Interval   a System interval written as {low, high}
(define (interval-value m r t v)
  (define pt (ctype-element t))
  (define sh (representation-shapes r))
  (define (bound k) (let ([x (hash-ref v k #f)]) (if x (wrap m r pt x) cql-null)))
  (cql-interval (bound (shapes-interval-low sh)) (bound (shapes-interval-high sh)) (hash-ref v 'lowClosed #t) (hash-ref v 'highClosed #t)))

;; scalar-value : model type json -> System value   by the type's scalar element
(define (scalar-value m type j)
  (define st (model-element-type m type (representation-scalar-element (model-representation m))))
  (system-value (if (string? st) st "String") j (model-representation m)))

;; with-offset : moment -> moment   a time without an offset takes the evaluation's
(define (with-offset mo)
  (define o (current-evaluation-offset))
  (if (and o (moment-hour mo) (not (moment-tzmin mo)))
      (moment (moment-kind mo) (moment-year mo) (moment-month mo) (moment-day mo) (moment-hour mo) (moment-minute mo)
              (moment-second mo) (moment-frac mo) o (moment-prec mo))
      mo))
(define (system-value st v r)
  (define sh (representation-shapes r))
  (define (code-value v) (code-value* v (representation-code-system-prefix r)))
  (match st
    ["Boolean" (if (boolean? v) v cql-null)]
    ["Integer" (if (exact-integer? v) v cql-null)]
    ["Decimal" (cond [(number? v) (or (parse-decimal (number->string (if (and (inexact? v) (integer? v)) (inexact->exact v) v))) cql-null)]
                     [(string? v) (or (parse-decimal v) cql-null)]
                     [else cql-null])]
    ["Date" (or (and (string? v) (parsed-date v)) cql-null)]
    ["DateTime" (or (and (string? v) (let ([mo (parsed-datetime v)]) (and mo (with-offset mo))))
                    cql-null)]
    ["Time" (or (and (string? v) (parse-fp-time v)) cql-null)]
    ;; (a Code written as an object holding its code object: a component's `code`)
    ["Code" (cond [(and (hash? v) (hash? (hash-ref v 'code #f))) (code-value (hash-ref v 'code))]
                  [(hash? v) (code-value v)]
                  [else cql-null])]
    ["Concept" (if (hash? v)
                   (let ([cs (hash-ref v (shapes-concept-codes sh) '())])
                     (cql-concept (for/list ([c (in-list (if (list? cs) cs (list cs)))] #:when (hash? c)) (code-value c))
                                  (let ([d (hash-ref v (shapes-concept-display sh) #f)]) (and (string? d) d))))
                   cql-null)]
    ["Quantity" (if (hash? v) (quantity-value v sh) cql-null)]
    ["Ratio" (let ([n (and (hash? v) (hash-ref v 'numerator #f))] [d (and (hash? v) (hash-ref v 'denominator #f))])
               (if (and (hash? n) (hash? d))
                   (let ([qn (quantity-value n sh)] [qd (quantity-value d sh)])
                     (if (or (cql-null? qn) (cql-null? qd)) cql-null (cql-ratio qn qd)))
                   cql-null))]
    [_ (cond [(string? v) v] [(number? v) v] [(boolean? v) v] [else cql-null])]))
;; offset-with-colon : string -> string   ISO 8601's basic offset (+0000, as cqm-models writes some
;; DateTimes) in the extended form the DateTime grammar reads (+00:00)
;; parsed-date, parsed-datetime : String -> Moment|#f   a record's date text read as a moment, once:
;; parsing is a pure function of the text (3.5 µs a dateTime, a measure reads a record's dates many
;; times), so the moment is remembered by the text for as long as the text lives; the evaluation's
;; offset (with-offset) is applied after, at every read
(define parsed-dates (make-weak-hash))
(define parsed-datetimes (make-weak-hash))
(define (parsed-date v) (hash-ref! parsed-dates v (lambda () (parse-fp-date v))))
(define (parsed-datetime v)
  (hash-ref! parsed-datetimes v (lambda () (or (parse-fp-datetime v) (parse-fp-date v) (parse-fp-datetime (offset-with-colon v))))))
(define (offset-with-colon s) (regexp-replace #px"([+-][0-9]{2})([0-9]{2})$" s "\\1:\\2"))
;; quantity-value : json Shapes -> Quantity|null   {value, unit}: the unit from the first key present
(define (quantity-value v sh)
  (define n (let ([x (hash-ref v 'value #f)]) (cond [(number? x) (parse-decimal (number->string (if (and (inexact? x) (integer? x)) (inexact->exact x) x)))]
                                                    [(string? x) (parse-decimal x)] [else #f])))
  (define unit (for/or ([k (in-list (shapes-quantity-units sh))]) (let ([u (hash-ref v k #f)]) (and (string? u) u))))
  (if n (make-quantity n (or unit "1")) cql-null))
;; code-value* : json prefix|#f -> Code   a System.Code written as an object of its own fields; a bare
;; system (no `:`) takes the representation's prefix
(define (code-value* v prefix)
  (define (s k) (let ([x (hash-ref v k #f)]) (and (string? x) x)))
  (define system (let ([x (s 'system)]) (if (and x prefix (not (regexp-match? #rx":" x))) (string-append prefix x) x)))
  (cql-code (s 'code) system (s 'version) (s 'display)))

;; node-is? : ModelNode name -> boolean   "{url}Period" / "FHIR.Period" / "Period"
(define (node-is? n qn)
  (define m (model-node-model n))
  (model-subtype? m (model-node-type n) (qualified-type m qn)))

;; class-is? : class-name type-name -> boolean   an instance a selector built, known by its class
;; (`{url}canonical`), is of the type or of one built on it; a class of no model at hand is not
(define (class-is? class qn)
  (define m (match (regexp-match #rx"^{([^}]*)}" class) [(list _ url) (find-model-by-url url)] [_ #f]))
  (and m (model-subtype? m (qualified-type m class) (qualified-type m qn))))

;; ---- codes --------------------------------------------------------------------------------------
;; code-class? : model type -> boolean   converts implicitly to System.Code
(define (code-class? m type) (let ([c (model-conversion m type)]) (and c (equal? (car c) "Code"))))
(define (concept-class? m type) (let ([c (model-conversion m type)]) (and c (equal? (car c) "Concept"))))
;; concept-codings-element : model type -> element|#f   a Concept class's element that lists its codes
(define concept-elements (make-hash))
(define (concept-codings-element m type)
  (hash-ref! concept-elements (cons m type)
             (lambda ()
               (and (concept-class? m type)
                    (let loop ([t type])
                      (define ci (and t (model-class m t)))
                      (and ci
                           (or (for/first ([(e et) (in-hash (class-info-elements ci))]
                                           #:when (and (list-ctype? et) (string? (ctype-element et)) (code-class? m (ctype-element et))))
                                 e)
                               (loop (class-info-base ci)))))))))

;; node-codes : value -> (listof Code)   a Concept class -> its codes; a Code class -> one code; a
;; class written as a bare scalar -> a code with no system; System Codes and Concepts as they are
(define (node-codes v)
  (cond
    [(list? v) (append-map node-codes v)]
    [(cql-code? v) (list v)]
    [(cql-concept? v) (cql-concept-codes v)]
    [(model-node? v)
     (define m (model-node-model v))
     (define t (model-node-type v))
     (define codings (concept-codings-element m t))
     (cond [codings (node-codes (node-property v codings))]
           [(code-class? m t)
            (define (s k) (string-of (node-property v k)))
            (list (cql-code (s "code") (s "system") (s "version") (s "display")))]
           [(string? (model-node-data v)) (list (cql-code (model-node-data v) #f #f #f))]
           [else '()])]
    [(string? v) (list (cql-code v #f #f #f))]
    [else '()]))
;; string-of : value -> string|#f   a String, or a class written as a scalar whose scalar is one
(define (string-of x)
  (cond [(string? x) x]
        [(model-node? x)
         (define se (representation-scalar-element (model-representation (model-node-model x))))
         (define y (and se (node-property x se)))
         (and (string? y) y)]
        [else #f]))

;; ---- references ---------------------------------------------------------------------------------
;; typed-reference : string -> (cons type id)|#f   `…/Type/id` read by its last two segments: what
;; #px"(?:^|/)([A-Za-z][A-Za-z0-9]*)/([^/]+)$" matches (scanned, not matched: every record scoped to a
;; patient reads its references, and the expression was most of that)
(define (typed-reference ref)
  (define n (string-length ref))
  (define j (let loop ([k (sub1 n)]) (cond [(< k 0) #f] [(char=? (string-ref ref k) #\/) k] [else (loop (sub1 k))])))
  (define i (and j (let loop ([k (sub1 j)]) (cond [(< k 0) -1] [(char=? (string-ref ref k) #\/) k] [else (loop (sub1 k))]))))
  (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
  (define (digit? c) (char<=? #\0 c #\9))
  (and j (< (add1 j) n) (< (add1 i) j)
       (letter? (string-ref ref (add1 i)))
       (for/and ([k (in-range (+ i 2) j)]) (let ([c (string-ref ref k)]) (or (letter? c) (digit? c))))
       (cons (substring ref (add1 i) j) (substring ref (add1 j)))))
;; reference-key : rep json -> (cons type|#f key) | #f   the record a value names
(define (reference-key r v)
  (match (representation-reference r)
    ['typed
     (define ref (cond [(string? v) v] [(hash? v) (let ([x (hash-ref v 'reference #f)]) (and (string? x) x))] [else #f]))
     (and ref (or (typed-reference ref) (cons #f ref)))]
    [_ (cond [(string? v) (cons #f v)]
             [(and (hash? v) (string? (hash-ref v 'id #f))) (cons #f (hash-ref v 'id))]
             [(exact-integer? v) (cons #f (number->string v))]
             [else #f])]))

(module+ test
  (require rackunit (only-in fhirpath/temporal-ops moment?))
  ;; a model designed here and now: a Person and a Visit, data in its own JSON shape
  (define clinic
    (form->model
     '(model "Clinic" "http://example.org/clinic" "1.0" (required) (patient "Clinic.Person" "born")
             (types (type "Clinic.Person" #f #f "Person" #f #t (("id" "System.String" #f) ("born" "System.Date" #f)) () ())
                    (type "Clinic.Visit" #f #f "Visit" "reason" #t
                          (("reason" "System.Code" #f) ("when" (choice "System.DateTime" (interval "System.DateTime")) #f)
                           ("tags" (list "System.String") #f) ("person" "System.String" #f) ("note" "System.String" "%parent.text"))
                          (("Patient" "person")) ()))
             (conversions) (contexts ("Patient" "id" "born" "Clinic.Person")))))
  (check-eq? (model-representation clinic) default-representation)
  (define visit (record->node clinic (hasheq 'reason (hasheq 'code "A1" 'system "http://x") 'when (hasheq 'low "2025-01-01T09:00:00Z" 'high "2025-01-01T10:00:00Z")
                                             'tags '("a" "b") 'person "p1")
                              "Clinic.Visit"))
  (check-equal? (model-node-type visit) "Clinic.Visit")
  (check-equal? (node-codes (node-property visit "reason")) (list (cql-code "A1" "http://x" #f #f)))
  (check-true (cql-interval? (node-property visit "when")))                 ; a plain choice: the interval member
  (check-true (moment? (node-property (record->node clinic (hasheq 'when "2025-01-01") "Clinic.Visit") "when")))
  (check-equal? (node-property visit "tags") '("a" "b"))
  (check-equal? (node-property visit "nothing") cql-null)
  (check-exn #rx"maps to `%parent.text`" (lambda () (node-property visit "note")))
  (check-equal? (reference-key default-representation "p1") (cons #f "p1"))
  ;; typed-reference is the expression it replaced, over references of every shape
  (let ([rx #px"(?:^|/)([A-Za-z][A-Za-z0-9]*)/([^/]+)$"])
    (for ([ref (in-list '("Patient/p1" "http://s/fhir/Patient/p1" "Patient/" "/p1" "p1" "" "/" "//" "Patient//p1"
                          "1Patient/p1" "Pat-ient/p1" "a/Patient/p1/" "urn:uuid:123" "Patient/p1/_history/2"
                          "Patient2/x" "Ä/x" "x/Ä/y" "Patient/ p1" "a b/Patient/p"))])
      (check-equal? (typed-reference ref) (match (regexp-match rx ref) [(list _ t id) (cons t id)] [_ #f]) ref)))
  (check-equal? (reference-key (struct-copy representation default-representation [reference 'typed]) (hasheq 'reference "http://s/fhir/Patient/p1")) (cons "Patient" "p1"))
  (check-true (node-is? visit "Visit"))
  (check-true (node-is? visit "{http://example.org/clinic}Visit"))
  ;; FHIR, through the same machinery: its representation is the declaration beside its model
  (define fhir (find-model "FHIR" "4.0.1"))
  (check-equal? (model-representation fhir) (representation 'resourceType 'suffixed "value" 'typed cql-shapes
                                                            (hash "FHIR.SimpleQuantity" '("Quantity")) #f (hash) #f '() "_"))
  (define obs (record->node fhir (hasheq 'resourceType "Observation" 'status "final"
                                         'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "1-1")))
                                         'valueQuantity (hasheq 'value 7.5 'unit "%")
                                         'effectiveDateTime "2021-03-04T10:00:00-07:00")))
  (check-equal? (model-node-type (node-property obs "status")) "FHIR.ObservationStatus")
  (check-equal? (node-property (node-property obs "status") "value") "final")
  (check-equal? (model-node-type (node-property obs "value")) "FHIR.Quantity")         ; choice by key
  (check-true (moment? (node-property (node-property obs "effective") "value")))
  (check-equal? (node-property obs "category") '())                                  ; absent list
  (check-true (node-is? (node-property obs "value") "{http://hl7.org/fhir}Quantity"))
  (check-false (node-is? (node-property obs "value") "{http://hl7.org/fhir}Period"))
  (check-equal? (node-codes (node-property obs "code")) (list (cql-code "1-1" "http://loinc.org" #f #f)))
  (check-equal? (concept-codings-element fhir "FHIR.CodeableConcept") "coding")
  (check-true (code-class? fhir "FHIR.Coding")))
