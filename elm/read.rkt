#lang racket/base

;;; read.rkt — canonical ELM JSON -> the ELM structs (ast.rkt): the inverse of json.rkt.
;;;
;;; A FHIR Library published by someone else often carries `application/elm+json`, written by the
;;; reference cql-to-elm translator (cqframework). This module reads that JSON, and the JSON json.rkt
;;; writes, into the structs the interpreter (../interp.rkt) runs, so a library runs from its ELM with
;;; no CQL text and no translator loaded (this module requires neither).
;;;
;;; It is json.rkt read backwards, clause for clause: every emitter clause there says the JSON shape of
;;; one struct, and the reader of that `type` here builds the struct. Three rules:
;;;
;;; 1. NOTHING IS DROPPED IN SILENCE. A node whose `type` the reader does not know, and an attribute a
;;;    known node carries that no struct field holds, raise `exn:fail:elm-read` naming the type (and
;;;    the attribute). What IS passed over is named here, all of it annotation that changes no value:
;;;      localId, locator, annotation            where a node stood in the CQL, and its text
;;;      resultTypeSpecifier                     the translator's inferred type (FunctionDef keeps its own)
;;;      resultTypeName                          the same, kept on an operator when it names a System type
;;;      signature                               on an operator (a FunctionRef's is read)
;;;      type                                    on a structural element whose place says what it is
;;;                                              ("ExpressionDef", "AliasedQuerySource", "CaseItem" …)
;;;      preserve                                on a ValueSetRef (the engine keeps every value set whole)
;;;      typeSpecifier                           on a List
;;;      identifier.system, schemaIdentifier     the library's namespace; the ELM schema's own name
;;;      include/codeFilter/dateFilter/otherFilter of a Retrieve WHEN EMPTY (newer translators write
;;;                                              `[]`); with content they are refused
;;;      valueType                               on a Null, when it names no System type (the engine's
;;;                                              null is untyped); on a Literal that is refused
;;;
;;; 2. A NODE IS READ AS THE STRUCT THE ENGINE RUNS. Where json.rkt writes two structs as one JSON
;;;    shape, the reading is fixed, and tests/elm-read-test.rkt counts each case:
;;;      To<T> (ToString … ToTime)    -> (elm-unary "To<T>" …), the registered operator; an `elm-to` is
;;;                                      written the same way and is read back as that operator.
;;;                                      `Convert` to a System type is read as `elm-to`.
;;;      In, Contains                 -> `elm-timing` (interval or list, by the values) unless the node
;;;                                      carries a System resultTypeName and no precision, which is how
;;;                                      json.rkt writes the n-ary membership operator (elm-nary)
;;;      TimezoneOffsetFrom           -> precision 'timezoneoffset ('timezone is written the same way);
;;;                                      ELM r1's older TimezoneFrom -> 'timezone
;;;      a Quantity's value           -> the decimal as its JSON number says it (`1.50` was written 1.5)
;;;      an attribute-named operator  -> elm-unary when it has ONE such attribute (First.source),
;;;                                      elm-nary of its attributes in order otherwise; an absent
;;;                                      attribute before a present one is a Null operand
;;;      `signature: []` on a FunctionRef with operands -> no signature (the reference translator writes
;;;                                      `[]` on every node); with no operand it is the empty signature
;;;      MinValue/MaxValue            -> the boundary value is made here from the type, as the
;;;                                      translator makes it (`minmax-boundary`)
;;;
;;; 3. THE REFERENCE TRANSLATOR'S FORMS ARE READ AS WELL AS OURS: the QName shorthands (`asType`,
;;;    `isType`, `toType`, `operandType`, `parameterType`), a value set named without a `type`
;;;    (InValueSet.valueset), `codesystem` for InCodeSystem, a ChoiceTypeSpecifier's `choice` or `type`,
;;;    a tuple element's `elementType` or `type`, closed flags left out (true), a String Literal with no
;;;    `value` (""), a unary operator's operand as an object and CalculateAge's as one.
;;;
;;; Data definitions
;;;   A Json is a jsexpr. An Obj is a Json that is a hash (symbol -> Json).
;;;   An ElmJson is an Obj with a `type` string: one expression node. A TypeJson likewise, for a type
;;;   specifier. A LibraryJson is an Obj {library: Obj} or that inner Obj.
;;;   An Operands is 'operand — the operands stand under `operand` (an object: one, unary; a list:
;;;   n-ary; absent: none) — or a (listof symbol): the attributes that hold them, in argument order.

(require racket/contract racket/match racket/list racket/string
         json
         "ast.rkt")

(provide (struct-out exn:fail:elm-read)
         (contract-out
          ;; jsexpr->elm : a library, as {"library": {…}} or the inner object
          [jsexpr->elm            (-> jsexpr? elm-library?)]
          ;; jsexpr->elm-expression : one expression node
          [jsexpr->elm-expression (-> jsexpr? elm-expr?)]
          ;; json->elm : the text of a library's ELM JSON
          [json->elm              (-> string? elm-library?)]))

;; ---- errors ------------------------------------------------------------------
;; exn:fail:elm-read : what the reader refuses. kind is 'type (a node type it does not know),
;; 'attribute (an attribute of a known node that no struct holds) or 'shape (a known node that is not
;; made as its type says); type is the node's `type` (or the place, for an untyped object);
;; attribute is the attribute's name, else #f.
(struct exn:fail:elm-read exn:fail (kind type attribute))

;; refuse : kind type attribute format-string arg … -> raises
(define (refuse kind type attribute fmt . args)
  (raise (exn:fail:elm-read (string-append "ELM: " (apply format fmt args))
                            (current-continuation-marks) kind type attribute)))

;; ---- reading an object's attributes --------------------------------------------
;; annotation-keys : what any node may carry that no struct holds and no value depends on
(define annotation-keys '(type localId locator annotation resultTypeName resultTypeSpecifier signature))

;; absent? : Json|#f -> boolean   no value: the key is not there, or holds JSON null
(define (absent? v) (or (not v) (eq? v (json-null))))

;; ref : Obj symbol -> Json|#f   an attribute's value, #f when absent
(define (ref j k) (let ([v (hash-ref j k #f)]) (if (absent? v) #f v)))

;; need : Obj symbol type -> Json   an attribute the node cannot be read without
(define (need j k type)
  (or (ref j k) (refuse 'shape type (symbol->string k) "~a has no `~a`" type k)))

;; object : Json place -> Obj   the value, which must be an object
(define (object j place)
  (if (hash? j) j (refuse 'shape place #f "~a is not an object: ~a" place (abbreviated j))))

;; items : Json|#f place -> (listof Json)   a list attribute; absent is the empty list
(define (items v place)
  (cond [(absent? v) '()]
        [(list? v) v]
        [else (refuse 'shape place #f "~a is not a list: ~a" place (abbreviated v))]))

;; text : Json|#f place -> string|#f   a string attribute, #f when absent
(define (text v place)
  (cond [(absent? v) #f]
        [(string? v) v]
        [else (refuse 'shape place #f "~a is not a string: ~a" place (abbreviated v))]))

;; abbreviated : Json -> string   a value in an error message, cut short
(define (abbreviated j)
  (define s (format "~s" j))
  (if (> (string-length s) 80) (string-append (substring s 0 80) "…") s))

;; only! : Obj type (listof symbol) -> void   every attribute of the node is one the reader reads
;; (`read`) or an annotation; any other is refused by name
(define (only! j type read)
  (for ([k (in-hash-keys j)])
    (unless (or (memq k read) (memq k annotation-keys))
      (refuse 'attribute type (symbol->string k)
              "~a carries `~a`, which is not read: ~a" type k (abbreviated (hash-ref j k))))))

;; ---- names -------------------------------------------------------------------
(define system-prefix "{urn:hl7-org:elm-types:r1}")

;; system-simple : string -> string|#f   "{urn:hl7-org:elm-types:r1}Integer" -> "Integer"; #f for a
;; name of another namespace
(define (system-simple qname)
  (and (string? qname)
       (> (string-length qname) (string-length system-prefix))
       (string=? (substring qname 0 (string-length system-prefix)) system-prefix)
       (substring qname (string-length system-prefix))))

;; result-type : Obj -> string|#f   the System simple name of the node's resultTypeName, when it has one
(define (result-type j) (system-simple (ref j 'resultTypeName)))

;; access : Obj -> 'public|'private|#f   accessLevel; #f when the definition states none
(define (access j)
  (match (ref j 'accessLevel)
    [#f #f] ["Private" 'private] ["Public" 'public]
    [other (refuse 'shape "accessLevel" #f "accessLevel is ~a" (abbreviated other))]))

;; precision-symbol : string -> symbol   "Year" -> 'year, "week" -> 'week
(define (precision-symbol s) (string->symbol (string-downcase s)))

;; ---- the library ---------------------------------------------------------------
;; jsexpr->elm : LibraryJson -> elm-library
(define (jsexpr->elm j)
  (define outer (object j "the ELM document"))
  (define lib (if (hash-has-key? outer 'library) (object (hash-ref outer 'library) "library") outer))
  (unless (hash-has-key? lib 'identifier)
    (refuse 'shape "library" "identifier" "the document is no ELM library (it has no `identifier`)"))
  (only! lib "Library" '(identifier schemaIdentifier usings includes parameters codeSystems valueSets
                                    codes concepts contexts statements))
  (define id (object (hash-ref lib 'identifier) "library identifier"))
  (only! id "VersionedIdentifier" '(id version system))
  (elm-library (text (ref id 'id) "library id") (text (ref id 'version) "library version")
               (section lib 'usings read-using)
               (section lib 'includes read-include)
               (section lib 'parameters read-parameter)
               (section lib 'codeSystems read-codesystem)
               (section lib 'valueSets read-valueset)
               (section lib 'codes read-code-def)
               (section lib 'concepts read-concept-def)
               (section lib 'contexts read-context)
               (section lib 'statements read-statement)))

;; json->elm : string -> elm-library
(define (json->elm s) (jsexpr->elm (string->jsexpr s)))

;; section : Obj symbol (Obj -> X) -> (listof X)   an ELM {def: […]} section; absent is empty
(define (section lib key read)
  (define s (ref lib key))
  (cond [(not s) '()]
        [else (define o (object s (symbol->string key)))
              (only! o (symbol->string key) '(def))
              (for/list ([d (in-list (items (ref o 'def) (symbol->string key)))])
                (read (object d (format "a definition of ~a" key))))]))

;; read-using : Obj -> elm-using
(define (read-using j)
  (only! j "UsingDef" '(localIdentifier uri version))
  (elm-using (ref j 'localIdentifier) (ref j 'uri) (ref j 'version)))

;; read-include : Obj -> elm-include
(define (read-include j)
  (only! j "IncludeDef" '(localIdentifier path version))
  (elm-include (ref j 'localIdentifier) (ref j 'path) (ref j 'version)))

;; read-parameter : Obj -> elm-parameter-def   its type as a specifier or the `parameterType` name
(define (read-parameter j)
  (only! j "ParameterDef" '(name accessLevel default parameterTypeSpecifier parameterType))
  (elm-parameter-def (need j 'name "ParameterDef") (or (access j) 'public)
                     (optional j 'default)
                     (specifier-or-name j 'parameterTypeSpecifier 'parameterType)))

;; read-codesystem : Obj -> elm-codesystem-def
(define (read-codesystem j)
  (only! j "CodeSystemDef" '(name id version accessLevel))
  (elm-codesystem-def (need j 'name "CodeSystemDef") (ref j 'id) (ref j 'version) (or (access j) 'public)))

;; read-valueset : Obj -> elm-valueset-def   its code systems are references by name
(define (read-valueset j)
  (only! j "ValueSetDef" '(name id version accessLevel codeSystem))
  (elm-valueset-def (need j 'name "ValueSetDef") (ref j 'id) (ref j 'version) (or (access j) 'public)
                    (for/list ([r (in-list (items (ref j 'codeSystem) "ValueSetDef.codeSystem"))])
                      (named-term "CodeSystemRef" r))))

;; read-code-def : Obj -> elm-code-def
(define (read-code-def j)
  (only! j "CodeDef" '(name id display accessLevel codeSystem))
  (elm-code-def (need j 'name "CodeDef") (ref j 'id) (ref j 'display) (or (access j) 'public)
                (named-term "CodeSystemRef" (need j 'codeSystem "CodeDef"))))

;; read-concept-def : Obj -> elm-concept-def
(define (read-concept-def j)
  (only! j "ConceptDef" '(name display accessLevel code))
  (elm-concept-def (need j 'name "ConceptDef") (ref j 'display) (or (access j) 'public)
                   (for/list ([r (in-list (items (ref j 'code) "ConceptDef.code"))])
                     (named-term "CodeRef" r))))

;; read-context : Obj -> elm-context-def
(define (read-context j)
  (only! j "ContextDef" '(name))
  (elm-context-def (need j 'name "ContextDef")))

;; named-term : kind Json -> elm-term-ref   a reference inside a definition or an operator, which
;; names what it refers to (name, libraryName) and carries no `type`: its place says the kind
(define (named-term kind r)
  (define o (object r kind))
  (only! o kind '(name libraryName preserve))
  (elm-term-ref kind (need o 'name kind) (ref o 'libraryName)))

;; read-statement : Obj -> elm-def | elm-function-def   an ExpressionDef (the `type` is left out or
;; says so) or a FunctionDef
(define (read-statement j)
  (match (ref j 'type)
    ["FunctionDef"
     (only! j "FunctionDef" '(name context accessLevel operand expression external fluent))
     (define external? (eq? (ref j 'external) #t))
     (elm-function-def (need j 'name "FunctionDef") (ref j 'context) (or (access j) 'public)
                       (for/list ([o (in-list (items (ref j 'operand) "FunctionDef.operand"))])
                         (read-operand-def (object o "OperandDef")))
                       (function-result-type j)
                       (if external? 'external (read-expr (need j 'expression "FunctionDef")))
                       (eq? (ref j 'fluent) #t))]
    [(or #f "ExpressionDef")
     (only! j "ExpressionDef" '(name context accessLevel expression))
     (elm-def (need j 'name "ExpressionDef") (ref j 'context) (access j)
              (read-expr (need j 'expression "ExpressionDef")))]
    [other (refuse 'type other #f "a statement of type ~a is not read (ExpressionDef, FunctionDef)" other)]))

;; function-result-type : Obj -> TypeSpec|#f   a FunctionDef's declared result type: the specifier,
;; else the name
(define (function-result-type j)
  (cond [(ref j 'resultTypeSpecifier) => read-type]
        [(ref j 'resultTypeName) => elm-named-type]
        [else #f]))

;; read-operand-def : Obj -> elm-operand-def
(define (read-operand-def j)
  (only! j "OperandDef" '(name operandTypeSpecifier operandType))
  (elm-operand-def (need j 'name "OperandDef") (specifier-or-name j 'operandTypeSpecifier 'operandType)))

;; ---- type specifiers -------------------------------------------------------------
;; read-type : TypeJson -> TypeSpec   one clause per specifier json.rkt's `type->jsexpr` writes
(define (read-type j)
  (define o (object j "a type specifier"))
  (match (ref o 'type)
    ["NamedTypeSpecifier"
     (only! o "NamedTypeSpecifier" '(name))
     (elm-named-type (need o 'name "NamedTypeSpecifier"))]
    ["IntervalTypeSpecifier"
     (only! o "IntervalTypeSpecifier" '(pointType))
     (elm-interval-type (read-type (need o 'pointType "IntervalTypeSpecifier")))]
    ["ListTypeSpecifier"
     (only! o "ListTypeSpecifier" '(elementType))
     (elm-list-type (read-type (need o 'elementType "ListTypeSpecifier")))]
    ["ChoiceTypeSpecifier"
     (only! o "ChoiceTypeSpecifier" '(choice))
     (elm-choice-type (map read-type (items (ref o 'choice) "ChoiceTypeSpecifier.choice")))]
    ["TupleTypeSpecifier"
     (only! o "TupleTypeSpecifier" '(element))
     (elm-tuple-type (for/list ([e (in-list (items (ref o 'element) "TupleTypeSpecifier.element"))])
                       (define el (object e "TupleElementDefinition"))
                       (only! el "TupleElementDefinition" '(name elementType))
                       (cons (need el 'name "TupleElementDefinition")
                             (read-type (or (ref el 'elementType)
                                            ;; ELM before r1 wrote the element's type under `type`
                                            (let ([t (hash-ref el 'type #f)]) (and (hash? t) t))
                                            (refuse 'shape "TupleElementDefinition" "elementType"
                                                    "a tuple element ~a has no elementType" (ref el 'name)))))))]
    ;; a ChoiceTypeSpecifier of older translators: its alternatives stand under `type`, which in JSON
    ;; is the key of the node's own name, so the object reads {type: [specifier …]}
    [(? list? alternatives) (elm-choice-type (map read-type alternatives))]
    [#f (refuse 'shape "a type specifier" "type" "a type specifier has no `type`: ~a" (abbreviated o))]
    [other (refuse 'type other #f "unknown type specifier ~a" other)]))

;; specifier-or-name : Obj symbol symbol -> TypeSpec|#f   a type given as a specifier under `spec-key`
;; or as a qualified name under `name-key` (the schema's shorthand for a NamedTypeSpecifier)
(define (specifier-or-name j spec-key name-key)
  (cond [(ref j spec-key) => read-type]
        [(ref j name-key) => elm-named-type]
        [else #f]))

;; ---- expressions -----------------------------------------------------------------
;; jsexpr->elm-expression : ElmJson -> ELM
(define (jsexpr->elm-expression j) (read-expr j))

;; optional : Obj symbol -> ELM|#f   an operand that may be left out
(define (optional j k) (let ([v (ref j k)]) (and v (read-expr v))))

;; read-expr : ElmJson -> ELM   one clause per `type`, in the order of json.rkt's `expr->jsexpr`; the
;; operators that are an operator name and operands, and nothing else, are data (`operators`)
(define (read-expr j*)
  (define j (object j* "an ELM expression"))
  (define type (hash-ref j 'type #f))
  (match type
    ["Literal"
     (only! j type '(valueType value))
     (define value (hash-ref j 'value ""))               ; an empty String is written with no `value`
     (unless (string? value) (refuse 'shape type "value" "a Literal's value is not a string: ~a" (abbreviated value)))
     (elm-literal (or (system-simple (need j 'valueType type))
                      (refuse 'shape type "valueType" "a Literal of ~a (not a System type)" (ref j 'valueType)))
                  value)]
    ["Null"
     (only! j type '(valueType))
     (elm-null (system-simple (ref j 'valueType)))]
    ["Quantity" (read-quantity j)]
    ["Ratio"
     (only! j type '(numerator denominator))
     (elm-ratio (read-quantity (object (need j 'numerator type) "Ratio.numerator"))
                (read-quantity (object (need j 'denominator type) "Ratio.denominator")))]
    ["Date"
     (only! j type '(year month day))
     (elm-date (optional j 'year) (optional j 'month) (optional j 'day))]
    ["Time"
     (only! j type '(hour minute second millisecond))
     (elm-time (optional j 'hour) (optional j 'minute) (optional j 'second) (optional j 'millisecond))]
    ["DateTime"
     (only! j type '(year month day hour minute second millisecond timezoneOffset))
     (elm-datetime (optional j 'year) (optional j 'month) (optional j 'day) (optional j 'hour)
                   (optional j 'minute) (optional j 'second) (optional j 'millisecond)
                   (optional j 'timezoneOffset))]
    ;; component extraction: only DateTimeComponentFrom names its precision, the others are one
    ["DateTimeComponentFrom"
     (only! j type '(operand precision))
     (elm-component (precision-symbol (need j 'precision type)) (read-expr (need j 'operand type)))]
    [(or "DateFrom" "TimeFrom" "TimezoneOffsetFrom" "TimezoneFrom")
     (only! j type '(operand))
     (elm-component (case type [("DateFrom") 'date] [("TimeFrom") 'time]
                      [("TimezoneOffsetFrom") 'timezoneoffset] [else 'timezone])
                    (read-expr (need j 'operand type)))]
    [(or "DurationBetween" "DifferenceBetween")
     (only! j type '(operand precision))
     (match-define (list a b) (operands-of j type 2))
     (elm-between (if (equal? type "DifferenceBetween") 'difference 'duration)
                  (precision-symbol (need j 'precision type)) a b)]
    ["Instance"
     (only! j type '(classType element))
     (elm-instance (need j 'classType type) (named-elements j type))]
    ["Query" (read-query j)]
    ["Retrieve" (read-retrieve j)]
    ["AliasRef" (only! j type '(name)) (elm-alias-ref (need j 'name type))]
    ["QueryLetRef" (only! j type '(name)) (elm-query-let-ref (need j 'name type))]
    ["IdentifierRef" (only! j type '(name)) (elm-identifier-ref (need j 'name type))]
    [(or "ValueSetRef" "CodeSystemRef" "CodeRef" "ConceptRef") (named-term type j)]
    ["Code"
     (only! j type '(code system display))
     (elm-code (need j 'code type) (named-term "CodeSystemRef" (need j 'system type)) (ref j 'display))]
    ["Concept"
     (only! j type '(code display))
     (elm-concept (map read-expr (items (ref j 'code) "Concept.code")) (ref j 'display))]
    [(or "InValueSet" "AnyInValueSet" "InCodeSystem" "AnyInCodeSystem") (read-in-terminology j type)]
    [(or "MinValue" "MaxValue")
     (only! j type '(valueType))
     (define which (if (equal? type "MinValue") 'min 'max))
     (define value-type (need j 'valueType type))
     (elm-minmax which value-type (minmax-boundary which value-type))]
    [(or "CalculateAge" "CalculateAgeAt")
     (only! j type '(precision operand))
     ;; CalculateAge is unary in the schema (one operand object); json.rkt writes a list either way
     (define operand (need j 'operand type))
     (elm-precision-op type (need j 'precision type)
                       (map read-expr (if (list? operand) operand (list operand))))]
    ["Interval"
     (only! j type '(low high lowClosed highClosed lowClosedExpression highClosedExpression))
     ;; a closed flag is a boolean (true when left out: the schema's default) or an expression
     (define (closed flag expression)
       (cond [(ref j expression) => read-expr]
             [else (let ([v (hash-ref j flag #t)])
                     (if (boolean? v) v (refuse 'shape type (symbol->string flag) "~a is ~a" flag (abbreviated v))))]))
     (elm-interval (optional j 'low) (optional j 'high)
                   (closed 'lowClosed 'lowClosedExpression) (closed 'highClosed 'highClosedExpression))]
    ["List"
     (only! j type '(element typeSpecifier))
     (elm-list (map read-expr (items (ref j 'element) "List.element")))]
    ["Tuple" (only! j type '(element)) (elm-tuple (named-elements j type))]
    ["If"
     (only! j type '(condition then else))
     (elm-if (read-expr (need j 'condition type)) (read-expr (need j 'then type)) (read-expr (need j 'else type)))]
    ["Case"
     (only! j type '(comparand caseItem else))
     (elm-case (optional j 'comparand)
               (for/list ([i (in-list (items (ref j 'caseItem) "Case.caseItem"))])
                 (define item (object i "CaseItem"))
                 (only! item "CaseItem" '(when then))
                 (elm-case-item (read-expr (need item 'when "CaseItem")) (read-expr (need item 'then "CaseItem"))))
               (optional j 'else))]
    ["Property"
     (only! j type '(source path scope))
     (elm-property (optional j 'source) (need j 'path type) (ref j 'scope))]
    ["ExpressionRef"
     (only! j type '(name libraryName))
     (elm-expression-ref (need j 'name type) (ref j 'libraryName))]
    ["FunctionRef"
     (only! j type '(name libraryName operand signature))
     (define operands (map read-expr (items (ref j 'operand) "FunctionRef.operand")))
     (define signature (hash-ref j 'signature #f))
     (elm-function-ref (need j 'name type) (ref j 'libraryName) operands
                       ;; `[]` beside operands says nothing (the reference translator writes it on
                       ;; every node); beside none it is the signature of a function of no operand
                       (cond [(absent? signature) #f]
                             [(and (null? signature) (pair? operands)) #f]
                             [else (map read-type (items signature "FunctionRef.signature"))]))]
    ["OperandRef" (only! j type '(name)) (elm-operand-ref (need j 'name type))]
    ["ParameterRef"
     (only! j type '(name libraryName))
     (elm-parameter-ref (need j 'name type) (ref j 'libraryName))]
    ["Is"
     (only! j type '(operand isType isTypeSpecifier))
     (elm-is (read-expr (need j 'operand type)) (type-or-name j 'isTypeSpecifier 'isType type))]
    ["As"
     (only! j type '(operand asType asTypeSpecifier strict))
     (elm-as (read-expr (need j 'operand type)) (type-or-name j 'asTypeSpecifier 'asType type)
             (eq? (ref j 'strict) #t))]
    ["Convert"
     ;; a conversion to a System type the engine converts to; `To<T>` is the operator (below)
     (only! j type '(operand toType toTypeSpecifier))
     (define to (type-or-name j 'toTypeSpecifier 'toType type))
     (define simple (system-simple (cond [(string? to) to] [(elm-named-type? to) (elm-named-type-name to)] [else #f])))
     (unless (member simple convertible-types)
       (refuse 'shape type "toType" "Convert to ~a is not read (a System type among ~a)"
               (or simple (abbreviated (or (ref j 'toType) (ref j 'toTypeSpecifier)))) (string-join convertible-types ", ")))
     (elm-to (read-expr (need j 'operand type)) simple)]
    [(? string?)
     (cond [(hash-ref timing-ops type #f) => (lambda (op) (read-timing j type op))]
           [(hash-ref operators type #f) => (lambda (operands) (read-operator j type operands))]
           [else (refuse 'type type #f "unknown node type ~a: ~a" type (abbreviated j))])]
    [_ (refuse 'shape "an ELM expression" "type" "an expression has no `type`: ~a" (abbreviated j))]))

;; convertible-types : the System types `elm-to` converts to (interp.rkt `convert-to`)
(define convertible-types '("String" "Integer" "Long" "Decimal" "Quantity" "Boolean" "Date" "DateTime" "Time"))

;; type-or-name : Obj symbol symbol type -> TypeSpec|string   an Is/As/Convert type: the specifier
;; when there is one, else the qualified name as the string it is (how an implicit cast names it)
(define (type-or-name j spec-key name-key type)
  (cond [(ref j spec-key) => read-type]
        [(ref j name-key) => (lambda (n) (text n (format "~a.~a" type name-key)))]
        [else (refuse 'shape type (symbol->string spec-key) "~a has neither ~a nor ~a" type name-key spec-key)]))

;; named-elements : Obj type -> (listof elm-tuple-elem)   a Tuple's or an Instance's {name, value} elements
(define (named-elements j type)
  (for/list ([e (in-list (items (ref j 'element) (string-append type ".element")))])
    (define el (object e (string-append type ".element")))
    (only! el (string-append type ".element") '(name value))
    (elm-tuple-elem (string->symbol (need el 'name type)) (read-expr (need el 'value type)))))

;; operands-of : Obj type n -> (listof ELM)   exactly n operands under `operand`
(define (operands-of j type n)
  (define os (items (ref j 'operand) (string-append type ".operand")))
  (unless (= (length os) n)
    (refuse 'shape type "operand" "~a takes ~a operands, not ~a" type n (length os)))
  (map read-expr os))

;; ---- quantities ------------------------------------------------------------------
;; read-quantity : Obj -> elm-quantity   {value, unit}: a Quantity node, or a Ratio's part
(define (read-quantity j)
  (only! j "Quantity" '(value unit))
  (elm-quantity (let ([v (ref j 'value)]) (and v (decimal-lexeme v))) (ref j 'unit)))

;; decimal-lexeme : number|string -> string   a decimal as CQL writes it: json.rkt writes the lexeme as
;; a JSON number (an integer as one, another as the double that prints back as it) or, when no double
;; holds it, as the lexeme itself
(define (decimal-lexeme v)
  (cond [(string? v) v]
        [(exact-integer? v) (number->string v)]
        [(and (real? v) (exact? v)) (plain-decimal (number->string (exact->inexact v)))]
        [(real? v) (plain-decimal (number->string v))]
        [else (refuse 'shape "Quantity" "value" "a Quantity's value is ~a" (abbreviated v))]))

;; plain-decimal : string -> string   a double's text without an exponent: "1e-07" -> "0.0000001",
;; "1e+21" -> "1000000000000000000000.0"
(define (plain-decimal s)
  (match (regexp-match #rx"^(-?)([0-9]+)(?:[.]([0-9]+))?e([-+]?[0-9]+)$" s)
    [#f s]
    [(list _ sign whole fraction exponent)
     (define digits (string-append whole (or fraction "")))
     (define point (+ (string-length whole) (string->number exponent)))   ; where the point stands in digits
     (cond [(<= point 0) (string-append sign "0." (make-string (- point) #\0) digits)]
           [(>= point (string-length digits))
            (string-append sign digits (make-string (- point (string-length digits)) #\0) ".0")]
           [else (string-append sign (substring digits 0 point) "." (substring digits point))])]))

;; ---- minimum and maximum -----------------------------------------------------------
;; minmax-boundary : 'min|'max qualified-type-name -> ELM   the boundary value of a System type as the
;; node the engine evaluates (json.rkt writes the type alone; compile.rkt's `minmax-elm` is this table,
;; and tests/elm-read-test.rkt holds the two to the same nodes)
(define (minmax-boundary which value-type)
  (define (int n) (elm-literal "Integer" (number->string n)))
  (define (pick low high) (if (eq? which 'min) low high))
  (define decimal (pick "-99999999999999999999.99999999" "99999999999999999999.99999999"))
  (match (system-simple value-type)
    ["Integer" (elm-literal "Integer" (pick "-2147483648" "2147483647"))]
    ["Long" (elm-literal "Long" (pick "-9223372036854775808" "9223372036854775807"))]
    ["Decimal" (elm-literal "Decimal" decimal)]
    ["Quantity" (elm-quantity decimal "1")]
    ["DateTime" (apply elm-datetime (append (map int (pick '(1 1 1 0 0 0 0) '(9999 12 31 23 59 59 999)))
                                            (list (elm-literal "Decimal" "0.0"))))]   ; UTC
    ["Date" (apply elm-date (map int (pick '(1 1 1) '(9999 12 31))))]
    ["Time" (apply elm-time (map int (pick '(0 0 0 0) '(23 59 59 999))))]
    [_ (refuse 'shape (if (eq? which 'min) "MinValue" "MaxValue") "valueType"
               "~a of ~a is not read (Integer, Long, Decimal, Quantity, DateTime, Date, Time)"
               (if (eq? which 'min) "MinValue" "MaxValue") value-type)]))

;; ---- terminology membership --------------------------------------------------------
;; read-in-terminology : Obj type -> elm-in-valueset   InValueSet/AnyInValueSet name what is tested as
;; `code`/`codes` and the value set as `valueset` (a reference: a name, with or without its `type`)
;; and/or `valuesetExpression` (any expression); InCodeSystem likewise with `codesystem` (json.rkt
;; wrote its code system under `valueset` until 2026-12-12: both are read)
(define (read-in-terminology j type)
  (define any? (regexp-match? #rx"^Any" type))
  (define code-key (if any? 'codes 'code))
  (define codesystem? (regexp-match? #rx"CodeSystem$" type))
  (only! j type (list* code-key 'valueset 'valuesetExpression
                       (if codesystem? '(codesystem codesystemExpression) '())))
  (define kind (if codesystem? "CodeSystemRef" "ValueSetRef"))
  ;; reference : Json -> ELM   a named reference (no `type`), else an expression
  (define (reference v) (if (and (hash? v) (not (hash-has-key? v 'type))) (named-term kind v) (read-expr v)))
  (define named (cond [(or (ref j 'valueset) (ref j 'codesystem)) => reference] [else #f]))
  (define expression (cond [(or (ref j 'valuesetExpression) (ref j 'codesystemExpression)) => reference] [else #f]))
  (unless (or named expression) (refuse 'shape type "valueset" "~a names no value set" type))
  (when (and named expression (not (equal? named expression)))
    (refuse 'shape type "valuesetExpression" "~a names one value set and gives another as its expression" type))
  (elm-in-valueset type (read-expr (need j code-key type)) (or named expression) (and expression #t)))

;; ---- queries and retrieves -----------------------------------------------------------
;; read-query : Obj -> elm-query
(define (read-query j)
  (only! j "Query" '(source let relationship where return sort aggregate))
  (define (aliased s)
    (define o (object s "Query.source"))
    (only! o "AliasedQuerySource" '(alias expression))
    (cons (need o 'alias "AliasedQuerySource") (read-expr (need o 'expression "AliasedQuerySource"))))
  (define (let-clause l)
    (define o (object l "Query.let"))
    (only! o "LetClause" '(identifier expression))
    (cons (need o 'identifier "LetClause") (read-expr (need o 'expression "LetClause"))))
  (define (relationship r)
    (define o (object r "Query.relationship"))
    (only! o "RelationshipClause" '(alias expression suchThat))
    (elm-relationship (match (ref o 'type)
                        ["With" 'with] ["Without" 'without]
                        [other (refuse 'type (or other "RelationshipClause") #f "a relationship of type ~a (With, Without)" other)])
                      (need o 'alias "With") (read-expr (need o 'expression "With")) (read-expr (need o 'suchThat "With"))))
  (define return (let ([r (ref j 'return)]) (and r (object r "Query.return"))))
  (when return (only! return "ReturnClause" '(expression distinct)))
  (define sort (let ([s (ref j 'sort)]) (and s (object s "Query.sort"))))
  (when sort (only! sort "SortClause" '(by)))
  (define aggregate (let ([a (ref j 'aggregate)]) (and a (object a "Query.aggregate"))))
  (when aggregate (only! aggregate "AggregateClause" '(identifier distinct starting expression)))
  (elm-query (map aliased (items (ref j 'source) "Query.source"))
             (map let-clause (items (ref j 'let) "Query.let"))
             (map relationship (items (ref j 'relationship) "Query.relationship"))
             (optional j 'where)
             (and return (read-expr (need return 'expression "ReturnClause")))
             ;; distinct: true is #t, false (`return all`) is 'all, left out is #f
             (and return (match (hash-ref return 'distinct 'unstated) [#t #t] [#f 'all] [_ #f]))
             (and sort (map read-sort-item (items (ref sort 'by) "SortClause.by")))
             (and aggregate
                  (list (need aggregate 'identifier "AggregateClause") (eq? (ref aggregate 'distinct) #t)
                        (optional aggregate 'starting) (read-expr (need aggregate 'expression "AggregateClause"))))))

;; read-sort-item : Json -> elm-sort-by   ByDirection | ByColumn | ByExpression
(define (read-sort-item b)
  (define o (object b "a sort item"))
  (match (ref o 'type)
    ["ByDirection" (only! o "ByDirection" '(direction)) (elm-sort-by 'direction (need o 'direction "ByDirection") #f)]
    ["ByColumn"
     (only! o "ByColumn" '(direction path))
     (elm-sort-by 'column (need o 'direction "ByColumn") (need o 'path "ByColumn"))]
    ["ByExpression"
     (only! o "ByExpression" '(direction expression))
     (elm-sort-by 'expression (need o 'direction "ByExpression") (read-expr (need o 'expression "ByExpression")))]
    [other (refuse 'type (or other "a sort item") #f "a sort item of type ~a (ByDirection, ByColumn, ByExpression)" other)]))

;; read-retrieve : Obj -> elm-retrieve   the type, its profile and its code filter; the filters newer
;; translators list (`include`, `codeFilter`, `dateFilter`, `otherFilter`) are read only when empty,
;; and a date range or an id filter not at all: the engine filters by type and code
(define (read-retrieve j)
  (define empty-when-there '(include codeFilter dateFilter otherFilter))
  (only! j "Retrieve" (append '(dataType templateId codeProperty codeComparator codes) empty-when-there))
  (for ([k (in-list empty-when-there)])
    (unless (null? (items (ref j k) (format "Retrieve.~a" k)))
      (refuse 'attribute "Retrieve" (symbol->string k) "a Retrieve with ~a is not read: ~a" k (abbreviated (ref j k)))))
  (elm-retrieve (need j 'dataType "Retrieve") (ref j 'templateId) (ref j 'codeProperty) (ref j 'codeComparator)
                (optional j 'codes)))

;; ---- operators -----------------------------------------------------------------------
;; timing-ops : type -> symbol   the operators that relate two points or intervals, with an optional
;; precision: `elm-timing` (json.rkt's `timing-elm-types`, inverted; 'during is written IncludedIn)
(define timing-ops
  (hash "Before" 'before "After" 'after "SameAs" 'same-as "SameOrBefore" 'same-or-before
        "SameOrAfter" 'same-or-after "Meets" 'meets "MeetsBefore" 'meets-before "MeetsAfter" 'meets-after
        "Overlaps" 'overlaps "OverlapsBefore" 'overlaps-before "OverlapsAfter" 'overlaps-after
        "Starts" 'starts "Ends" 'ends "Includes" 'includes "ProperIncludes" 'properly-includes
        "IncludedIn" 'included-in "ProperIncludedIn" 'properly-included-in
        "In" 'in "Contains" 'contains "ProperIn" 'proper-in "ProperContains" 'proper-contains))

;; read-timing : Obj type symbol -> elm-timing | elm-nary   In and Contains are also the membership
;; operators of a list, which json.rkt writes with their result type and no precision
(define (read-timing j type op)
  (only! j type '(operand precision))
  (match-define (list a b) (operands-of j type 2))
  (define precision (ref j 'precision))
  (if (and (member type '("In" "Contains")) (not precision) (result-type j))
      (elm-nary type (list a b) (result-type j))
      (elm-timing op (and precision (precision-symbol precision)) a b)))

;; operators : (hash type -> Operands)   every other operator: its name and its operands, read as
;; elm-unary / elm-nary and run (or refused, by name, when it is evaluated) by the engine's registry.
;; The attribute-named ones are json.rkt's `operator-attributes`.
(define operators
  (let ([positional
         '("Add" "Subtract" "Multiply" "Divide" "TruncatedDivide" "Modulo" "Power" "Log" "Ln" "Exp" "Abs"
           "Negate" "Ceiling" "Floor" "Truncate" "Successor" "Predecessor" "Precision" "LowBoundary" "HighBoundary"
           "And" "Or" "Xor" "Implies" "Not" "IsNull" "IsTrue" "IsFalse" "Coalesce"
           "Equal" "Equivalent" "NotEqual" "Less" "Greater" "LessOrEqual" "GreaterOrEqual"
           "Concatenate" "Length" "Upper" "Lower" "Indexer" "StartsWith" "EndsWith" "Matches" "ReplaceMatches"
           "Now" "Today" "TimeOfDay"
           "Start" "End" "Width" "Size" "PointFrom" "Union" "Intersect" "Except" "Collapse" "Expand"
           "Exists" "Times" "Flatten" "Distinct" "SingletonFrom" "ToList"
           "ToBoolean" "ToChars" "ToCode" "ToConcept" "ToDate" "ToDateTime" "ToDecimal" "ToInteger" "ToLong"
           "ToQuantity" "ToRatio" "ToString" "ToTime"
           "ConvertsToBoolean" "ConvertsToDate" "ConvertsToDateTime" "ConvertsToDecimal" "ConvertsToInteger"
           "ConvertsToLong" "ConvertsToQuantity" "ConvertsToRatio" "ConvertsToString" "ConvertsToTime"
           "ConvertQuantity" "CanConvertQuantity" "ExpandValueSet" "Subsumes" "SubsumedBy"
           "descendents")]                              ; the engine's own (compile.rkt `system-ops`)
        [named
         '(("First" source) ("Last" source) ("Count" source) ("Sum" source) ("Min" source) ("Max" source)
           ("Avg" source) ("Median" source) ("Mode" source) ("StdDev" source) ("Variance" source)
           ("PopulationStdDev" source) ("PopulationVariance" source) ("AllTrue" source) ("AnyTrue" source)
           ("Product" source) ("GeometricMean" source)
           ("Split" stringToSplit separator) ("SplitOnMatches" stringToSplit separatorPattern)
           ("Combine" source separator) ("Substring" stringToSub startIndex length)
           ("PositionOf" pattern string) ("LastPositionOf" pattern string) ("IndexOf" source element)
           ("Slice" source startIndex endIndex) ("Round" operand precision)
           ("Message" source condition code severity message))])
    (for/fold ([h (for/hash ([p (in-list positional)]) (values p 'operand))]) ([n (in-list named)])
      (hash-set h (car n) (cdr n)))))

;; read-operator : Obj type Operands -> elm-unary | elm-nary
(define (read-operator j type operands)
  (match operands
    ['operand
     (only! j type '(operand))
     (define v (ref j 'operand))
     (cond [(not v) (elm-nary type '() (result-type j))]                 ; Today, Now, TimeOfDay
           [(list? v) (elm-nary type (map read-expr v) (result-type j))]
           [else (elm-unary type (read-expr v) (result-type j))])]
    [(list one)                                                         ; First.source, Count.source …
     (only! j type operands)
     (elm-unary type (read-expr (need j one type)) (result-type j))]
    [names
     (only! j type names)
     ;; the attributes in order, up to the last one there; one left out before it is a Null
     (define present (for/list ([n (in-list names)]) (ref j n)))
     (define given (reverse (dropf (reverse present) not)))
     (elm-nary type (for/list ([v (in-list given)]) (if v (read-expr v) (elm-null #f))) (result-type j))]))

(module+ test
  (require rackunit (only-in "json.rkt" elm->jsexpr))
  ;; round : ELM -> ELM   through json.rkt and back
  (define (round e) (jsexpr->elm-expression (elm->jsexpr e)))
  (define one (elm-literal "Integer" "1"))
  (define two (elm-literal "Integer" "2"))

  ;; literals, operators, the two shapes of an operand
  (check-equal? (round one) one)
  (check-equal? (round (elm-nary "Add" (list one two) "Integer")) (elm-nary "Add" (list one two) "Integer"))
  (check-equal? (round (elm-unary "Negate" one #f)) (elm-unary "Negate" one #f))
  (check-equal? (round (elm-nary "Today" '() "Date")) (elm-nary "Today" '() "Date"))
  (check-equal? (round (elm-unary "First" (elm-list (list one)) #f)) (elm-unary "First" (elm-list (list one)) #f))
  (check-equal? (round (elm-nary "Substring" (list (elm-literal "String" "abc") one) "String"))
                (elm-nary "Substring" (list (elm-literal "String" "abc") one) "String"))
  ;; the reference translator's JSON: annotations passed over, a unary operand as an object
  (check-equal? (jsexpr->elm-expression
                 (hasheq 'type "Not" 'localId "7" 'locator "1:1-1:9" 'signature '()
                         'operand (hasheq 'type "IsNull" 'operand (hasheq 'type "Null"))))
                (elm-unary "Not" (elm-unary "IsNull" (elm-null #f) #f) #f))
  ;; an attribute before a present one is a Null operand
  (check-equal? (jsexpr->elm-expression (hasheq 'type "Slice" 'source (elm->jsexpr (elm-list '())) 'endIndex (elm->jsexpr one)))
                (elm-nary "Slice" (list (elm-list '()) (elm-null #f) one) #f))

  ;; membership and timing share In/Contains: the n-ary operator is written with its result type
  (define iv (elm-interval one two #t #f))
  (check-equal? (round (elm-nary "In" (list one (elm-list (list one))) "Boolean"))
                (elm-nary "In" (list one (elm-list (list one))) "Boolean"))
  (check-equal? (round (elm-timing 'in #f one iv)) (elm-timing 'in #f one iv))
  (check-equal? (round (elm-timing 'in 'day one iv)) (elm-timing 'in 'day one iv))
  (check-equal? (round (elm-timing 'same-or-before 'month one two)) (elm-timing 'same-or-before 'month one two))

  ;; intervals: closed flags as booleans, left out (true), as expressions
  (check-equal? (round iv) iv)
  (check-equal? (jsexpr->elm-expression (hasheq 'type "Interval" 'low (elm->jsexpr one)))
                (elm-interval one #f #t #t))
  (let ([promoted (elm-interval one two (elm-property (elm-operand-ref "X") "lowClosed" #f)
                                (elm-property (elm-operand-ref "X") "highClosed" #f))])
    (check-equal? (round promoted) promoted))

  ;; quantities: the decimal as its JSON number says it
  (check-equal? (round (elm-quantity "5" "mg")) (elm-quantity "5" "mg"))
  (check-equal? (round (elm-quantity "1.0" "mg")) (elm-quantity "1.0" "mg"))
  (check-equal? (round (elm-quantity "1.50" "mg")) (elm-quantity "1.5" "mg"))     ; json.rkt wrote 1.5
  (check-equal? (round (elm-quantity "0.0000001" "g")) (elm-quantity "0.0000001" "g"))
  (check-equal? (round (elm-quantity "99999999999999999999.99999999" "1")) (elm-quantity "99999999999999999999.99999999" "1"))
  (check-equal? (plain-decimal "1e+21") "1000000000000000000000.0")
  (check-equal? (plain-decimal "1.5e-07") "0.00000015")
  (check-equal? (plain-decimal "-2.5e+03") "-2500.0")
  (check-equal? (round (elm-ratio (elm-quantity "1" "mg") (elm-quantity "2" "mL")))
                (elm-ratio (elm-quantity "1" "mg") (elm-quantity "2" "mL")))

  ;; temporal nodes
  (check-equal? (round (elm-date one two #f)) (elm-date one two #f))
  (check-equal? (round (elm-component 'year one)) (elm-component 'year one))
  (check-equal? (round (elm-component 'date one)) (elm-component 'date one))
  (check-equal? (round (elm-component 'timezone one)) (elm-component 'timezoneoffset one))   ; written alike
  (check-equal? (jsexpr->elm-expression (hasheq 'type "TimezoneFrom" 'operand (elm->jsexpr one)))
                (elm-component 'timezone one))
  (check-equal? (round (elm-between 'difference 'week one two)) (elm-between 'difference 'week one two))
  (check-equal? (round (elm-precision-op "CalculateAgeAt" "Year" (list one two)))
                (elm-precision-op "CalculateAgeAt" "Year" (list one two)))
  (check-equal? (jsexpr->elm-expression (hasheq 'type "CalculateAge" 'precision "Year" 'operand (elm->jsexpr one)))
                (elm-precision-op "CalculateAge" "Year" (list one)))
  (check-equal? (round (elm-minmax 'max (system-type-name "Integer") (elm-literal "Integer" "2147483647")))
                (elm-minmax 'max (system-type-name "Integer") (elm-literal "Integer" "2147483647")))

  ;; types: specifiers and the QName shorthand; To<T> is the operator, Convert the conversion
  (define int-type (elm-named-type (system-type-name "Integer")))
  (check-equal? (round (elm-is one (elm-list-type int-type))) (elm-is one (elm-list-type int-type)))
  (check-equal? (round (elm-as one (system-type-name "Integer") #f)) (elm-as one (system-type-name "Integer") #f))
  (check-equal? (round (elm-as one (elm-choice-type (list int-type (elm-interval-type int-type))) #t))
                (elm-as one (elm-choice-type (list int-type (elm-interval-type int-type))) #t))
  (check-equal? (round (elm-as one (elm-tuple-type (list (cons "a" int-type))) #f))
                (elm-as one (elm-tuple-type (list (cons "a" int-type))) #f))
  (check-equal? (jsexpr->elm-expression
                 (hasheq 'type "As" 'operand (elm->jsexpr one)
                         'asTypeSpecifier (hasheq 'type "ChoiceTypeSpecifier"
                                                  'type (list (hasheq 'type "NamedTypeSpecifier" 'name "{urn:hl7-org:elm-types:r1}Integer")))))
                (elm-as one (elm-choice-type (list int-type)) #f))
  (check-equal? (round (elm-to one "String")) (elm-unary "ToString" one "String"))             ; written alike
  (check-equal? (jsexpr->elm-expression (hasheq 'type "Convert" 'operand (elm->jsexpr one) 'toType (system-type-name "String")))
                (elm-to one "String"))

  ;; references, terminology, selectors
  (check-equal? (round (elm-function-ref "F" "Lib" (list one) (list int-type))) (elm-function-ref "F" "Lib" (list one) (list int-type)))
  (check-equal? (round (elm-function-ref "F" #f '() '())) (elm-function-ref "F" #f '() '()))
  (check-equal? (round (elm-function-ref "F" #f '() #f)) (elm-function-ref "F" #f '() #f))
  (check-equal? (jsexpr->elm-expression (hasheq 'type "FunctionRef" 'name "F" 'signature '() 'operand (list (elm->jsexpr one))))
                (elm-function-ref "F" #f (list one) #f))
  (define vs (elm-term-ref "ValueSetRef" "VS" #f))
  (check-equal? (round (elm-in-valueset "InValueSet" one vs #f)) (elm-in-valueset "InValueSet" one vs #f))
  (check-equal? (round (elm-in-valueset "AnyInValueSet" (elm-list (list one)) vs #t))
                (elm-in-valueset "AnyInValueSet" (elm-list (list one)) vs #t))
  (check-equal? (jsexpr->elm-expression (hasheq 'type "InValueSet" 'code (elm->jsexpr one)
                                                'valueset (hasheq 'name "VS" 'preserve #t)))
                (elm-in-valueset "InValueSet" one vs #f))
  (check-equal? (round (elm-code "c" (elm-term-ref "CodeSystemRef" "CS" "L") "d")) (elm-code "c" (elm-term-ref "CodeSystemRef" "CS" "L") "d"))
  (check-equal? (round (elm-instance "{urn:hl7-org:elm-types:r1}Code" (list (elm-tuple-elem 'code one))))
                (elm-instance "{urn:hl7-org:elm-types:r1}Code" (list (elm-tuple-elem 'code one))))

  ;; a query with every clause; a return's distinct is #t, 'all or unstated
  (define (query distinct)
    (elm-query (list (cons "X" (elm-retrieve "{http://hl7.org/fhir}Observation" "http://p" "code" "in" vs)))
               (list (cons "L" one))
               (list (elm-relationship 'without "Y" (elm-list '()) (elm-literal "Boolean" "true")))
               (elm-literal "Boolean" "true") (elm-alias-ref "X") distinct
               (list (elm-sort-by 'direction "desc" #f) (elm-sort-by 'column "asc" "a")
                     (elm-sort-by 'expression "asc" (elm-identifier-ref "b")))
               #f))
  (for ([d (in-list '(#t all #f))]) (check-equal? (round (query d)) (query d)))
  (let ([aggregating (elm-query (list (cons "X" (elm-list '()))) '() '() #f #f #f #f
                                (list "R" #t one (elm-query-let-ref "R")))])
    (check-equal? (round aggregating) aggregating))
  ;; a Retrieve's filter lists are read only when empty
  (check-equal? (jsexpr->elm-expression (hasheq 'type "Retrieve" 'dataType "{u}T" 'codeFilter '() 'include '()))
                (elm-retrieve "{u}T" #f #f #f #f))

  ;; a library, both ways it is wrapped, and from text
  (define lib
    (elm-library "Demo" "1.0" (list (elm-using "System" "urn:hl7-org:elm-types:r1" #f))
                 (list (elm-include "H" "Helpers" "1")) (list (elm-parameter-def "P" 'public one int-type))
                 (list (elm-codesystem-def "CS" "http://cs" #f 'public))
                 (list (elm-valueset-def "VS" "http://vs" "2" 'private (list (elm-term-ref "CodeSystemRef" "CS" #f))))
                 (list (elm-code-def "C" "c" "display" 'public (elm-term-ref "CodeSystemRef" "CS" #f)))
                 (list (elm-concept-def "K" #f 'public (list (elm-term-ref "CodeRef" "C" #f))))
                 (list (elm-context-def "Patient"))
                 (list (elm-def "Patient" "Patient" #f (elm-null #f))
                       (elm-def "X" "Patient" 'private one)
                       (elm-function-def "F" "Unfiltered" 'public (list (elm-operand-def "a" int-type)) int-type
                                         (elm-operand-ref "a") #t)
                       (elm-function-def "G" "Unfiltered" 'public '() #f 'external #f))))
  (check-equal? (jsexpr->elm (elm->jsexpr lib)) lib)
  (check-equal? (jsexpr->elm (hash-ref (elm->jsexpr lib) 'library)) lib)
  (check-equal? (json->elm (jsexpr->string (elm->jsexpr lib))) lib)

  ;; what is not known is refused by name, never passed over
  (define (refusal thunk) (with-handlers ([exn:fail:elm-read? (lambda (e) (list (exn:fail:elm-read-kind e) (exn:fail:elm-read-type e) (exn:fail:elm-read-attribute e)))]) (thunk)))
  (check-equal? (refusal (lambda () (jsexpr->elm-expression (hasheq 'type "Sort" 'source (elm->jsexpr one))))) '(type "Sort" #f))
  (check-equal? (refusal (lambda () (jsexpr->elm-expression (hasheq 'type "First" 'source (elm->jsexpr one) 'orderBy "x"))))
                '(attribute "First" "orderBy"))
  (check-equal? (refusal (lambda () (jsexpr->elm-expression (hasheq 'type "Retrieve" 'dataType "{u}T" 'dateRange (elm->jsexpr iv)))))
                '(attribute "Retrieve" "dateRange"))
  (check-equal? (refusal (lambda () (jsexpr->elm-expression (hasheq 'type "Retrieve" 'dataType "{u}T" 'dateFilter (list (hasheq))))))
                '(attribute "Retrieve" "dateFilter"))
  (check-equal? (refusal (lambda () (jsexpr->elm-expression (hasheq 'type "MaxValue" 'valueType "{http://hl7.org/fhir}Patient"))))
                '(shape "MaxValue" "valueType"))
  (check-exn #rx"unknown node type Sort" (lambda () (jsexpr->elm-expression (hasheq 'type "Sort"))))
  (check-exn exn:fail:elm-read? (lambda () (jsexpr->elm (hasheq 'resourceType "Library")))))
