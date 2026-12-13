#lang racket/base

;;; measure.rkt — Measure evaluation over any FHIR data source, and Measure/$evaluate-measure as an
;;; operation value (fhir/operation).
;;;
;;; Everything comes from `current-data-source` (fhir/data-source), the way a measure processor
;;; holds it — a Bundle in memory, a directory of JSON files, or fhir-server's store:
;;;   - the Measure's Library (Measure.library canonical -> Library.url) and the libraries it includes
;;;     (by CQL library name = Library.name), their CQL in Library.content (text/cql, base64)
;;;   - value sets: the data source's ValueSets (expansion, else enumerated compose), then the
;;;     ValueSets of `current-sd-packages` (read once per package list), then `#:valuesets`
;;;   - each patient's data: the data source's resources of that patient, per type
;;; A population's criteria is an Expression, asked through fhir/expression: the evaluation is a
;;; Context (fhir/context) of the data source and the Measurement Period, one per patient, and how
;;; a Library is found, read and linked is cql/expression's.
;;; What a Measure's groups mean — populations by basis, measure observations, stratifiers, each
;;; scoring type's formula — is scoring.rkt's (the Quality Measure guide's rules); this module asks
;;; the criteria and writes the reports. A MeasureReport is `individual` for one subject (with the
;;; subject's supplemental data as contained Observations), `summary` over every Patient in the
;;; source without one, or a `subject-list` (each population's subjects as a contained List).
;;;
;;;   ($evaluate-measure measure #:periodStart "2021-01-01" #:periodEnd "2021-12-31"
;;;                      [#:subject "Patient/x"] [#:reportType "subject" | "subject-list" | "population"])
;;; uses the R4 OperationDefinition (it returns a MeasureReport, as CQF Measures does). The
;;; evaluation timezone is periodStart's offset, else `current-measure-offset` (minutes, default 0).
;;;
;;; Three more operations of a Measure, each on R4's own definition (below, after the reports):
;;;   Measure/$data-requirements   what the Measure's criteria read, as a module-definition Library
;;;   Measure/$collect-data        a subject's resources of the types the Measure reads
;;;   Measure/$care-gaps           for a topic and a subject: which measures' gaps are open

(require racket/contract racket/list racket/string racket/match
         fhir/operation fhir/data-source fhir/context fhir/expression
         (only-in fhir/release release-in-force release-name)
         (only-in fhir/r4/operations evaluate-measure-definition Measure-data-requirements-definition
                  collect-data-definition care-gaps-definition)
         (only-in fhir/kernel/extension-definition extension-json/parts)
         (only-in "guides/cqfm/extensions.rkt" ext:cqf-measureInfo)
         "guides/cqfm/codes.rkt" (only-in fhir/kernel/code-set coding-of code-system-of)
         (only-in net/base64 base64-decode)
         (only-in racket/random crypto-random-bytes)
         (only-in "requirements.rkt" effective-requirements)
         (only-in fhir/result/result ok? ok-value err-error)
         (only-in "expression.rkt" context-library current-fallback-valuesets packages-valuesets library-computed)
         (only-in "fhir-values.rkt" value->fhir-json parameters->values)
         (only-in "interp.rkt" aggregate-values)
         (only-in json jsexpr->string string->jsexpr)
         "scoring.rkt"
         (only-in "parser/parse.rkt" parse-cql parse-cql-expr)
         (only-in "parser/ast.rkt" cql-library-defs cql-parameter? cql-parameter-name cql-parameter-type
                  interval-type named-type)
         (only-in "compile.rkt" compile-expr)
         (only-in "interp.rkt" eval-elm make-ienv)
         (only-in "value.rkt" current-evaluation-offset cql-null? cql-null model-node? model-node-data)
         (only-in "error.rkt" cql-error? cql-error-string)
         "run.rkt")

(provide $evaluate-measure $measure-data-requirements $collect-data $care-gaps current-measure-offset
         (contract-out
          ;; measure-data-requirements : Measure -> Library (a module definition)   what the Measure's
          ;; criteria read, through the definitions they reach
          [measure-data-requirements (-> hash? hash?)]
          ;; collect-data : Measure periodStart periodEnd [#:subject] -> (values MeasureReport resources)
          [collect-data (->* (hash? string? string?) (#:subject (or/c string? #f)) (values hash? (listof hash?)))]
          ;; care-gaps : topic subject periodStart periodEnd -> Bundle (a document)
          [care-gaps (->* (string? string? string? string?) (#:offset (or/c exact-integer? #f)) hash?)]
          [evaluate-measure (->* (hash? string? string?)
                                 (#:subject (or/c string? #f) #:report-type (or/c string? #f) #:parameters hash?
                                  #:valuesets procedure? #:offset (or/c exact-integer? #f))
                                 hash?)]
          [measure-results (->* (hash? string? string?)
                                (#:subject (or/c string? #f) #:parameters hash? #:valuesets procedure?
                                 #:offset (or/c exact-integer? #f))
                                (values (listof group-def?) (listof (cons/c string? (listof subject-result?)))))]
          [measurement-period (->* (string? string? (or/c exact-integer? #f)) (#:date? boolean?) any/c)]
          ;; the report of a Measure's groups and what was counted for each (scoring.rkt), for other
          ;; evaluators of the same measure to build reports identically
          [measure-report (->* (hash? (listof group-def?) (listof group-total?) string? string?)
                               (#:type string? #:subject (or/c string? #f)) hash?)]
          [period-offset (-> string? (or/c exact-integer? #f))]
          ;; packages-valuesets : -> (url -> members|#f)   the ValueSets of the packages in context
          ;; (cql/expression's, where a Library's terminology is found)
          [packages-valuesets (-> procedure?)]))

(define current-measure-offset (make-parameter 0))

;; ---- evaluation -----------------------------------------------------------------------------
;; measurement-period : periodStart periodEnd offset [#:date?] -> Interval<DateTime>|Interval<Date>
;; whole days, end inclusive; Interval<Date> when the library declares the parameter so (HEDIS)
(define (measurement-period start end offset #:date? [date? #f])
  (define (day s) (substring s 0 (min 10 (string-length s))))
  (parameterize ([current-evaluation-offset offset])
    (eval-elm (ok-value (compile-expr (ok-value (parse-cql-expr
                                                 (if date?
                                                     (format "Interval[@~a, @~a]" (day start) (day end))
                                                     (format "Interval[@~aT00:00:00.000, @~aT23:59:59.999]" (day start) (day end)))))))
              (make-ienv))))

;; period-parameter : cql-library -> (values name date?)   the library's measurement period parameter:
;; its declared name, matched without case ("Measurement Period", HEDIS's "Measurement period"), and
;; whether it is an Interval<Date>; "Measurement Period" and DateTime when it declares none
(define (period-parameter lib)
  (define p (for/first ([d (in-list (cql-library-defs lib))]
                        #:when (and (cql-parameter? d)
                                    (string-ci=? (format "~a" (cql-parameter-name d)) "Measurement Period")))
              d))
  (values (if p (format "~a" (cql-parameter-name p)) "Measurement Period")
          (match (and p (cql-parameter-type p))
            [(interval-type (named-type (or 'Date 'System.Date))) #t]
            [_ #f])))

;; period-offset : string -> minutes|#f   "2021-01-01T00:00:00-07:00" -> -420
(define (period-offset s)
  (match (regexp-match #px"T[0-9:.]+(Z|([+-])([0-9]{2}):([0-9]{2}))$" s)
    [(list _ "Z" _ ...) 0]
    [(list _ _ sign h m) (* (if (equal? sign "-") -1 1) (+ (* 60 (string->number h)) (string->number m)))]
    [_ #f]))

;; evaluate-measure : Measure periodStart periodEnd … -> MeasureReport jsexpr
;;   #:subject      "Patient/x" (or its id), "Group/g" (its Patient members), or #f: every Patient
;;   #:report-type  "subject" | "subject-list" | "population"; with none, "subject" when a subject
;;                  is given and "population" otherwise (the operation's own default)
;;   #:parameters   CQL parameters beside the Measurement Period (name -> value)
(define (evaluate-measure measure start end #:subject [subject #f] #:report-type [report-type #f]
                          #:parameters [parameters (hash)]
                          #:valuesets [extra-vs (lambda (u) #f)] #:offset [offset #f])
  (define type (or report-type (if subject "subject" "population")))
  (unless (member type '("subject" "subject-list" "population"))
    (operation-error "invalid" "$evaluate-measure: reportType is subject, subject-list or population (got ~a)" type))
  (define-values (groups results supplemental)
    (measure-evaluation measure start end #:subject subject #:parameters parameters #:valuesets extra-vs #:offset offset
                        #:supplemental? (equal? type "subject")))
  (define pids (map car results))
  (define totals
    (for/fold ([totals (map empty-total groups)]) ([of-subject (in-list results)])
      (for/list ([total (in-list totals)] [r (in-list (cdr of-subject))])
        (add-subject total (string-append "Patient/" (car of-subject)) r))))
  (when (and (equal? type "subject") (not (= (length pids) 1)))
    (operation-error "invalid" "$evaluate-measure: an individual report is of one subject (~a)"
                     (if subject (format "~a names ~a" subject (length pids)) "none was given")))
  (measure-report measure groups totals start end
                  #:type type #:subject (and (equal? type "subject") (string-append "Patient/" (car pids)))
                  #:supplemental (if (pair? supplemental) (cdar supplemental) '())))

;; measure-results : Measure periodStart periodEnd … ->
;;                   (values (listof GroupDef) (listof (cons patient-id (listof SubjectResult))))
;; what a report is written from (scoring.rkt): each group as read, and for each subject its result
;; in each group
(define (measure-results measure start end #:subject [subject #f] #:parameters [parameters (hash)]
                        #:valuesets [extra-vs (lambda (u) #f)] #:offset [offset #f])
  (define-values (groups results _supplemental)
    (measure-evaluation measure start end #:subject subject #:parameters parameters #:valuesets extra-vs #:offset offset))
  (values groups results))

;; measure-evaluation : … #:supplemental? boolean -> (values groups results supplemental)
;; the same, and (when asked) each subject's supplemental data: for each `supplementalData` of the
;; Measure that states a criteria, its values for the subject — (cons patient-id (listof (cons
;; supplementalData-json (listof CqlValue)))); a list's items each a value, null none.
(define (measure-evaluation measure start end #:subject [subject #f] #:parameters [parameters (hash)]
                            #:valuesets [extra-vs (lambda (u) #f)] #:offset [offset #f]
                            #:supplemental? [supplemental? #f])
  (define ds (current-data-source))
  (define id (hash-ref measure 'id ""))
  (define library-urls (hash-ref measure 'library '()))
  (define lib-url (and (pair? library-urls) (car library-urls)))
  (define (not-read e) (operation-error "processing" "~a" (exn-message e)))
  (parameterize ([current-evaluation-offset offset] [current-fallback-valuesets extra-vs])
    ;; a measure whose criteria need no Library (an expression that reads none) names none
    (define lib (and lib-url
                     (or (with-handlers ([exn:fail:expression? not-read]) (context-library (make-context #:data ds) lib-url))
                         (operation-error "not-found" "Measure ~a: its Library ~a is not in the data source" id lib-url))))
    (define-values (mp-name mp-date?) (if lib (period-parameter lib) (values "Measurement Period" #f)))
    (define mp (measurement-period start end offset #:date? mp-date?))
    ;; the evaluation: this data, the Measurement Period. Each patient is one Context of it, so what
    ;; depends on neither the patient nor the population (the Library read and translated, its
    ;; includes, the value sets) is worked out once, and one patient's populations share what the
    ;; definitions they name compute.
    (define evaluation (make-context #:data ds #:parameters (hash-set parameters mp-name mp)))
    (define sc (scope library-urls #f))
    (define ready (make-hasheq))                          ; a criteria -> its Prepared
    (define (prepared-of criteria)
      (hash-ref! ready criteria
                 (lambda ()
                   (with-handlers ([exn:fail:expression?
                                    (lambda (e) (operation-error "processing" "Measure ~a: ~a" id (exn-message e)))])
                     (prepare-expression criteria sc evaluation)))))
    (define groups (measure-groups measure))
    (define (results pid)                                 ; one SubjectResult a group
      (define ctx (context-with evaluation #:subject (string-append "Patient/" pid)))
      (with-handlers ([cql-error? (lambda (e) (operation-error "processing" "Patient/~a: ~a" pid (cql-error-string e)))])
        (for/list ([g (in-list groups)])
          (group-subject-result g (lambda (criteria) (run-expression (prepared-of criteria) ctx))
                                #:holds? (lambda (criteria) (expression-true? (prepared-of criteria) ctx))))))
    (define stated                                         ; the supplementalData that state a criteria
      (for/list ([sd (in-list (if supplemental? (hash-ref measure 'supplementalData '()) '()))]
                 #:when (let ([c (hash-ref sd 'criteria #f)])
                          (and (hash? c) (or (non-empty-string? (hash-ref c 'expression "")) (hash-ref c 'reference #f)))))
        sd))
    (define (supplemental pid)
      (define ctx (context-with evaluation #:subject (string-append "Patient/" pid)))
      (with-handlers ([cql-error? (lambda (e) (operation-error "processing" "Patient/~a: ~a" pid (cql-error-string e)))])
        (for/list ([sd (in-list stated)])
          (define v (run-expression (prepared-of (hash-ref sd 'criteria)) ctx))
          (cons sd (cond [(list? v) (filter (lambda (x) (not (cql-null? x))) v)] [(cql-null? v) '()] [else (list v)])))))
    (define pids (subject-ids ds subject))
    (values groups
            (for/list ([pid (in-list pids)]) (cons pid (results pid)))
            (if (pair? stated) (for/list ([pid (in-list pids)]) (cons pid (supplemental pid))) '()))))

;; subject-ids : data-source subject|#f -> (listof patient-id)   who a report is of
(define (subject-ids ds subject)
  (define (bare s) (regexp-replace #rx"^Patient/" s ""))
  (cond
    [(not subject) (for/list ([p (in-list ((data-source-all ds) "Patient"))]) (hash-ref p 'id))]
    [(regexp-match #rx"^Group/(.+)$" subject)
     => (lambda (m)
          (define g (or ((data-source-read ds) "Group" (cadr m))
                        (operation-error "not-found" "$evaluate-measure: the subject ~a is not in the data source" subject)))
          (for*/list ([member (in-list (hash-ref g 'member '()))]
                      [ref (in-value (hash-ref (hash-ref member 'entity (hasheq)) 'reference #f))]
                      #:when (and (string? ref) (regexp-match? #rx"^Patient/" ref))
                      #:unless (eq? (hash-ref member 'inactive #f) #t))
            (bare ref)))]
    [(regexp-match? #rx"^(?!Patient/)[A-Za-z]+/" subject)
     (operation-error "not-supported" "$evaluate-measure: a subject is a Patient or a Group (got ~a)" subject)]
    ;; a subject the data source does not hold is "no such patient", not a patient in no population
    ;; (an individual report of zeros read as "evaluated: not in the initial population")
    [((data-source-read ds) "Patient" (bare subject)) (list (bare subject))]
    [else (operation-error "not-found" "$evaluate-measure: the subject Patient/~a is not in the data source" (bare subject))]))

;; ---- the report --------------------------------------------------------------------------------
;; measure-report : Measure (listof GroupDef) (listof GroupTotal) periodStart periodEnd
;;                  #:type "subject"|"subject-list"|"population" #:subject reference|#f -> MeasureReport
;; A report group per Measure.group (its id and code carried over); its populations in the
;; Measure's order with their ids and codes, a measure observation counted by its observations;
;; its score by the scoring type's formula; a stratifier per Measure stratifier, a stratum per
;; value met (or the one stratum of a stratifier whose criteria are of the population basis).
;; A subject list holds, for each population, a contained List of the subjects with a member.
;; An individual report holds the subject's supplemental data: for each value a contained
;; Observation — its code the supplementalData's, its value a CodeableConcept (a code or concept as
;; its codings, anything else as text, as a stratum's value is written), FHIR's cqf-measureInfo
;; saying the Measure and which supplementalData — each named among `evaluatedResource`.
(define (measure-report measure groups totals start end #:type [type "population"] #:subject [subject #f]
                        #:supplemental [supplemental '()])
  (define measure-url (or (hash-ref measure 'url #f) (string-append "Measure/" (hash-ref measure 'id ""))))
  (define observations
    (for*/list ([(of i) (in-indexed supplemental)] [(v k) (in-indexed (cdr of))])
      (define sd (car of))
      (define name (or (hash-ref sd 'id #f) (hash-ref (hash-ref sd 'criteria (hasheq)) 'expression #f) (format "~a" (add1 i))))
      (hasheq 'resourceType "Observation" 'id (format "sde-~a-~a" (add1 i) (add1 k)) 'status (code:observation-status "final")
              'extension (list (extension-json/parts ext:cqf-measureInfo
                                                     (list (cons "measure" measure-url) (cons "populationId" name))))
              'code (hash-ref sd 'code (hasheq 'text name))
              'valueCodeableConcept (value-concept v))))
  (define lists '())                                      ; the contained Lists, newest first
  (define (subject-list! id subjects)
    (set! lists (cons (hasheq 'resourceType "List" 'id id 'status (code:list-status "current") 'mode (code:list-mode "snapshot")
                              'entry (for/list ([s (in-list (reverse subjects))]) (hasheq 'item (hasheq 'reference s))))
                      lists))
    (hasheq 'reference (string-append "#" id)))
  (define (carried from keys base) (for/fold ([h base]) ([k (in-list keys)] #:when (hash-has-key? from k)) (hash-set h k (hash-ref from k))))
  ;; populations : GroupDef Tally (listof subjects) list-id-prefix -> (listof report population)
  (define (populations g t subjects prefix)
    (append
     (for/list ([p (in-list (group-def-populations g))] [c (in-list (tally-counts t))] [who (in-list subjects)] [i (in-naturals 1)])
       (define base (carried (pop-def-json p) '(id code) (hasheq 'count c)))
       (if (and (equal? type "subject-list") (pair? who))
           (hash-set base 'subjectResults (subject-list! (format "~a-~a" prefix i) who))
           base))
     (for/list ([o (in-list (group-def-observations g))] [vs (in-list (tally-values t))])
       (carried (obs-def-json o) '(id code) (hasheq 'count (length vs))))))
  (define (scored g t base)
    (define score (with-handlers ([cql-error? (lambda (_) #f)]) (tally-score g t aggregate-observed)))
    (define json (and score (score-json score)))
    (if json (hash-set base (score-key) json) base))
  (define (report-group g total gi)
    (define nobody (map (lambda (_p) '()) (group-def-populations g)))
    (define strata
      (for/list ([s (in-list (group-def-stratifiers g))] [found (in-list (group-total-strata total))] [si (in-naturals 1)])
        (define sj (strat-def-json s))
        (define base (let ([h (if (hash-has-key? sj 'id) (hasheq 'id (hash-ref sj 'id)) (hasheq))])
                       (if (hash-has-key? sj 'code) (hash-set h 'code (list (hash-ref sj 'code))) h)))
        (hash-set base 'stratum
                  (for/list ([entry (in-list found)] [ti (in-naturals 1)])
                    (match-define (cons key (cons t subjects)) entry)
                    (define pops (populations g t subjects (format "subjects-~a-~a-~a" gi si ti)))
                    (scored g t (stratum-value sj key (hasheq 'population pops)))))))
    (define base (carried (group-def-json g) '(id code)
                          (hasheq 'population (populations g (group-total-whole total) (group-total-subjects total)
                                                           (format "subjects-~a" gi)))))
    (scored g (group-total-whole total) (if (null? strata) base (hash-set base 'stratifier strata))))
  (define report-groups (for/list ([g (in-list groups)] [t (in-list totals)] [gi (in-naturals 1)]) (report-group g t gi)))
  (define base
    (carried measure '(improvementNotation)
             (hasheq 'resourceType "MeasureReport" 'status (code:measure-report-status "complete")
                     'type (match type
                             ["subject" (code:measure-report-type "individual")]
                             ["subject-list" (code:measure-report-type "subject-list")]
                             [_ (code:measure-report-type "summary")])
                     'measure measure-url
                     'period (hasheq 'start start 'end end)
                     'group report-groups)))
  (let* ([r (if subject (hash-set base 'subject (hasheq 'reference subject)) base)]
         [r (if (null? observations)
                r
                (hash-set r 'evaluatedResource
                          (for/list ([o (in-list observations)]) (hasheq 'reference (string-append "#" (hash-ref o 'id))))))]
         [contained (append (reverse lists) observations)])
    (if (null? contained) r (hash-set r 'contained contained))))
;; in-indexed : list -> sequence of (values item index)
(define (in-indexed xs) (in-parallel (in-list xs) (in-naturals)))

;; stratum-value : Measure stratifier Key report-stratum -> report-stratum   a stratum of values
;; says them: one criteria's as `value`, components' each beside its component's code
(define (stratum-value sj key base)
  (cond [(eq? key 'criteria) base]
        [(and (pair? (hash-ref sj 'component '())) (not (hash? (hash-ref sj 'criteria #f))))
         (hash-set base 'component
                   (for/list ([c (in-list (hash-ref sj 'component))] [v (in-list key)])
                     (hasheq 'code (hash-ref c 'code (hasheq 'text (hash-ref (hash-ref c 'criteria (hasheq)) 'expression "")))
                             'value (value-concept v))))]
        [else (hash-set base 'value (value-concept (car key)))]))

;; value-concept : CqlValue -> CodeableConcept   a stratum's value: a code or concept as its codings,
;; anything else as text
(define (value-concept v)
  (define js (value->fhir-json v))
  (define (text x) (cond [(string? x) x] [(eq? x #t) "true"] [(eq? x #f) "false"] [(number? x) (number->string x)]
                         [else (jsexpr->string x)]))
  (match js
    [(list (? hash? h)) #:when (hash-has-key? h 'coding) h]
    [(list (? hash? h)) #:when (and (hash-has-key? h 'code) (not (hash-has-key? h 'value)))
                        (let ([c (hasheq 'coding (list h))]) (if (hash-ref h 'display #f) (hash-set c 'text (hash-ref h 'display)) c))]
    [(list x) (hasheq 'text (text x))]
    ['() (hasheq 'text "null")]
    [_ (hasheq 'text (string-join (map text js) ", "))]))

;; aggregate-observed : operator (listof CqlValue) -> CqlValue   the observed values aggregated, each
;; read as the number or quantity it counts as
(define (aggregate-observed operator vs) (aggregate-values operator (map observed-value vs)))
;; observed-value : CqlValue -> CqlValue   what a measure observation counts as. A criteria may
;; answer the Observation itself (CPG's metrics: `define "Current Body Weight": First(…)`, the
;; published report's score that Observation's value): then its quantity or its integer, null when
;; it has neither. Any other value is itself.
(define (observed-value v)
  (define r (and (model-node? v) (model-node-data v)))
  (cond
    [(and (hash? r) (equal? (hash-ref r 'resourceType #f) "Observation"))
     (define key (for/first ([k (in-list '(valueQuantity valueInteger))] #:when (hash-has-key? r k)) k))
     (if key
         (hash-ref (parameters->values (hasheq 'resourceType "Parameters" 'parameter (list (hasheq 'name "v" key (hash-ref r key)))))
                   "v" cql-null)
         cql-null)]
    [else v]))

;; score-json : a score -> Quantity jsexpr | #f   a number as its value, a decimal (a proportion of
;; one is 1.0, as a score has always been written here); a Quantity whole
(define (score-json v)
  (cond [(real? v) (hasheq 'value (exact->inexact v))]
        [else (match (value->fhir-json v)
                [(list (? hash? q)) #:when (hash-has-key? q 'value) q]
                [(list (? real? n)) (hasheq 'value n)]
                [_ #f])]))

;; score-key : -> symbol   where a group's score goes in the FHIR release whose types this process
;; reads by: R4's `measureScore` is a Quantity; from R5 on it is a choice, and a Quantity is
;; `measureScoreQuantity`. With no types loaded, R4's (the operation is R4's definition).
(define (score-key)
  (define r (release-in-force))
  (if (and r (not (equal? (release-name r) "R4"))) 'measureScoreQuantity 'measureScore))

;; ---- the operation --------------------------------------------------------------------------
;; the Measure: piped (instance level), or `measure` = url or id from the data source
(define (find-measure key)
  (define k (car (string-split key "|")))
  (define ms ((data-source-all (current-data-source)) "Measure"))
  (or (findf (lambda (m) (equal? (hash-ref m 'id #f) k)) ms)
      (findf (lambda (m) (equal? (hash-ref m 'url #f) k)) ms)))

(define $evaluate-measure
  (make-operation
   evaluate-measure-definition
   (lambda (in subject)
     (define key (input in "measure"))
     (define measure (or subject (and key (find-measure key))
                         (operation-error "not-found" "$evaluate-measure: Measure ~a is not in the data source" (or key "(none given)"))))
     (define start (input in "periodStart"))
     (define end (input in "periodEnd"))
     (when (input in "practitioner")
       (operation-error "not-supported" "$evaluate-measure: `practitioner` (the patients of one practitioner) is not applied here"))
     (evaluate-measure measure start end #:subject (input in "subject") #:report-type (input in "reportType")
                       #:offset (or (period-offset start) (current-measure-offset))))))

(register-operation! $evaluate-measure)

;; ---- Measure/$data-requirements -------------------------------------------------------------
;; criteria-names : Measure -> (listof String)   the definitions its criteria name: each
;; population's, stratifier's and stratifier component's, and each supplementalData's
(define (criteria-names measure)
  (define (name-of criteria)
    (define e (and (hash? criteria) (hash-ref criteria 'expression #f)))
    (if (and (string? e) (not (string=? e ""))) (list e) '()))
  (remove-duplicates
   (append
    (for*/list ([g (in-list (hash-ref measure 'group '()))]
                [c (in-list (append (map (lambda (p) (hash-ref p 'criteria #f)) (hash-ref g 'population '()))
                                    (for*/list ([s (in-list (hash-ref g 'stratifier '()))]
                                                [c (in-list (cons (hash-ref s 'criteria #f)
                                                                  (map (lambda (k) (hash-ref k 'criteria #f)) (hash-ref s 'component '()))))])
                                      c)))]
                [n (in-list (name-of c))])
      n)
    (for*/list ([sd (in-list (hash-ref measure 'supplementalData '()))] [n (in-list (name-of (hash-ref sd 'criteria #f)))]) n))))

;; library-elm : Library -> elm-json | #f   the ELM a computed Library carries
(define (library-elm library)
  (for/first ([c (in-list (hash-ref library 'content '()))] #:when (equal? (hash-ref c 'contentType #f) "application/elm+json"))
    (string->jsexpr (bytes->string/utf-8 (base64-decode (string->bytes/utf-8 (hash-ref c 'data "")))))))

;; measure-data-requirements : Measure -> Library   FHIR's `Measure/$data-requirements`: a module
;; definition of what the Measure depends on and reads. Its data requirements are the EFFECTIVE
;; ones (requirements.rkt): the retrieves its criteria reach through the definitions and functions
;; they name, in the Measure's Library and those it includes — not every retrieve of every library.
;; Its parameters are the Library's own; it depends on the Library and on what the Library does.
(define (measure-data-requirements measure)
  (define id (hash-ref measure 'id ""))
  (define lib-url (match (hash-ref measure 'library '())
                    [(cons url _) url]
                    [_ (operation-error "invalid" "Measure ~a names no Library: it has no data requirements to compute" id)]))
  (define ctx (make-context #:data (current-data-source)))
  ;; computed : canonical|name -> Library | #f   as its own CQL states it, once
  (define known (make-hash))
  (define (computed key)
    (hash-ref! known key
               (lambda ()
                 (with-handlers ([exn:fail:expression? (lambda (_) #f)])
                   (let-values ([(library _problems) (library-computed ctx key)]) library)))))
  (define library
    (or (computed lib-url)
        (operation-error "processing" "Measure ~a: its Library ~a is not in the data source, or does not translate" id lib-url)))
  (define data
    (effective-requirements (library-elm library) (criteria-names measure)
                            (lambda (path _version) (let ([l (computed path)]) (and l (library-elm l))))))
  (define own-url (hash-ref library 'url lib-url))
  (define base
    (hasheq 'resourceType "Library" 'status (code:publication-status "active")
            'type (hasheq 'coding (list (hash-remove (coding-of codes:library-type (code:library-type "module-definition")) 'display)))
            'relatedArtifact
            (cons (hasheq 'type "depends-on" 'display (format "Library ~a" (hash-ref library 'name ""))
                          'resource (let ([v (hash-ref library 'version #f)]) (if (string? v) (string-append own-url "|" v) own-url)))
                  (filter (lambda (a) (equal? (hash-ref a 'type #f) "depends-on")) (hash-ref library 'relatedArtifact '())))))
  (for/fold ([r base]) ([kv (in-list (list (cons 'parameter (filter (lambda (p) (equal? (hash-ref p 'use #f) "in"))
                                                                    (hash-ref library 'parameter '())))
                                           (cons 'dataRequirement data)))]
                        #:when (pair? (cdr kv)))
    (hash-set r (car kv) (cdr kv))))

(define $measure-data-requirements
  (make-operation
   Measure-data-requirements-definition
   (lambda (in subject)
     (measure-data-requirements
      (or subject (operation-error "invalid" "Measure/$data-requirements is applied to a Measure"))))))
(register-operation! $measure-data-requirements)

;; ---- Measure/$collect-data ------------------------------------------------------------------
;; collect-data : Measure periodStart periodEnd [#:subject] -> (values MeasureReport (listof resource))
;; the data of interest for the Measure: each subject, and each subject's resources of the types
;; the Measure's data requirements name — every resource of such a type, not narrowed by the
;; requirement's codes or dates — with a report of type data-collection that names them.
(define (collect-data measure start end #:subject [subject #f])
  (define ds (current-data-source))
  (define types (remove-duplicates (for/list ([d (in-list (hash-ref (measure-data-requirements measure) 'dataRequirement '()))])
                                     (hash-ref d 'type))))
  (define pids (subject-ids ds subject))
  (define (key r) (format "~a/~a" (hash-ref r 'resourceType "") (hash-ref r 'id "")))
  (define resources
    (remove-duplicates
     (for*/list ([pid (in-list pids)]
                 [r (in-list (append (let ([p ((data-source-read ds) "Patient" pid)]) (if p (list p) '()))
                                     (for*/list ([t (in-list types)] #:unless (equal? t "Patient")
                                                 [r (in-list ((data-source-of-patient ds) t pid))])
                                       r)))])
       r)
     #:key key))
  (define report
    (let ([base (hasheq 'resourceType "MeasureReport" 'status (code:measure-report-status "complete") 'type (code:measure-report-type "data-collection")
                        'measure (or (hash-ref measure 'url #f) (string-append "Measure/" (hash-ref measure 'id "")))
                        'period (hasheq 'start start 'end end))])
      (let* ([r (if (= (length pids) 1) (hash-set base 'subject (hasheq 'reference (string-append "Patient/" (car pids)))) base)])
        (if (null? resources) r (hash-set r 'evaluatedResource (for/list ([x (in-list resources)]) (hasheq 'reference (key x))))))))
  (values report resources))

(define $collect-data
  (make-operation
   collect-data-definition
   (lambda (in subject)
     (define key (input in "measure"))
     (define measure (or subject (and key (find-measure key))
                         (operation-error "not-found" "$collect-data: Measure ~a is not in the data source" (or key "(none given)"))))
     (when (input in "practitioner")
       (operation-error "not-supported" "$collect-data: `practitioner` (the patients of one practitioner) is not applied here"))
     (when (input in "lastReceivedOn")
       (operation-error "not-supported" "$collect-data: `lastReceivedOn` (only what changed since) is not applied here"))
     (define-values (report resources)
       (collect-data measure (input in "periodStart") (input in "periodEnd") #:subject (input in "subject")))
     (hasheq 'resourceType "Parameters"
             'parameter (cons (hasheq 'name "measureReport" 'resource report)
                              (for/list ([r (in-list resources)]) (hasheq 'name "resource" 'resource r)))))))
(register-operation! $collect-data)

;; ---- Measure/$care-gaps ---------------------------------------------------------------------
;; A Gap is 'open | 'closed | 'not-applicable: for a group scored as a proportion, whether a subject
;; counted in the denominator (after its exclusions and exceptions) is short of the measure's aim —
;; not in the numerator, or in it when the Measure improves by DECREASE; a subject not counted, or a
;; group scored another way, has no gap to speak of.

;; group-gap : GroupDef Tally improves-by-decrease? -> Gap
(define (group-gap g t decrease?)
  (define counts (for/hash ([p (in-list (group-def-populations g))] [c (in-list (tally-counts t))]) (values (pop-def-code p) c)))
  (define (n code) (hash-ref counts code 0))
  (define due (- (n pop:denominator) (n pop:denominator-exclusion) (n pop:denominator-exception)))
  (define met (- (n pop:numerator) (n pop:numerator-exclusion)))
  (cond [(not (equal? (group-def-scoring g) "proportion")) 'not-applicable]
        [(<= due 0) 'not-applicable]
        [decrease? (if (> met 0) 'open 'closed)]
        [else (if (< met due) 'open 'closed)]))

;; on-topic? : Measure topic -> boolean   a topic of the Measure says it: a coding's code or
;; display, or the topic's text, whatever the case
(define (on-topic? measure topic)
  (define (same? s) (and (string? s) (string-ci=? s topic)))
  (for/or ([t (in-list (hash-ref measure 'topic '()))])
    (or (same? (hash-ref t 'text #f))
        (for/or ([c (in-list (hash-ref t 'coding '()))]) (or (same? (hash-ref c 'code #f)) (same? (hash-ref c 'display #f)))))))

(define (uuid-urn)
  (define b (crypto-random-bytes 16))
  (define hex (apply string-append (for/list ([x (in-bytes b)]) (let ([h (number->string x 16)]) (if (< x 16) (string-append "0" h) h)))))
  (format "urn:uuid:~a-~a-4~a-a~a-~a" (substring hex 0 8) (substring hex 8 12) (substring hex 13 16) (substring hex 17 20) (substring hex 20 32)))
(define (instant-now)
  (define d (seconds->date (current-seconds) #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d))))

;; care-gaps : topic subject periodStart periodEnd -> Bundle   FHIR's `Measure/$care-gaps`: for
;; every Measure of the data source on the topic, the subject's individual report, in a document
;; whose Composition has a section a Measure saying whether its gap is open, closed or not
;; applicable; an open gap is also a DetectedIssue (v3 ActCode CAREGAP) whose evidence is the report.
(define (care-gaps topic subject start end #:offset [offset #f])
  (define ds (current-data-source))
  (define pid (match (subject-ids ds subject)
                [(list pid) pid]
                [_ (operation-error "invalid" "$care-gaps: the subject is one Patient (got ~a)" subject)]))
  (define patient (hasheq 'reference (string-append "Patient/" pid)))
  (define measures (filter (lambda (m) (on-topic? m topic)) ((data-source-all ds) "Measure")))
  (define now (instant-now))
  (define parts                                           ; per Measure: (list measure report-url report gap issue-url|#f issue|#f)
    (for/list ([m (in-list measures)])
      (define report (evaluate-measure m start end #:subject (string-append "Patient/" pid) #:offset offset))
      (define-values (groups results) (measure-results m start end #:subject (string-append "Patient/" pid) #:offset offset))
      (define decrease?
        (for/or ([c (in-list (hash-ref (hash-ref m 'improvementNotation (hasheq)) 'coding '()))]) (equal? (hash-ref c 'code #f) "decrease")))
      (define gaps (for/list ([g (in-list groups)] [r (in-list (cdar results))]) (group-gap g (subject-result-whole r) decrease?)))
      (define gap (cond [(memq 'open gaps) 'open] [(memq 'closed gaps) 'closed] [else 'not-applicable]))
      (define report-url (uuid-urn))
      (define issue-url (and (eq? gap 'open) (uuid-urn)))
      (list m report-url report gap issue-url
            (and issue-url
                 (hasheq 'resourceType "DetectedIssue" 'status (code:observation-status "final")
                         'code (hasheq 'coding (list (hasheq 'system "http://terminology.hl7.org/CodeSystem/v3-ActCode" 'code "CAREGAP"
                                                             'display "Care Gaps")))
                         'patient patient 'identifiedDateTime now
                         'evidence (list (hasheq 'detail (list (hasheq 'reference report-url)))))))))
  (define composition
    (hasheq 'resourceType "Composition" 'status (code:composition-status "final")
            'type (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "96315-7" 'display "Gaps in care report")))
            'subject patient 'date now 'title (format "Care gaps: ~a" topic)
            'author (list (hasheq 'display "cql/measure"))
            'section (for/list ([p (in-list parts)])
                       (match-define (list m report-url _report gap issue-url _issue) p)
                       (hasheq 'title (or (hash-ref m 'title #f) (hash-ref m 'name #f) (hash-ref m 'id ""))
                               'focus (hasheq 'reference report-url)
                               'code (hasheq 'text (symbol->string gap))
                               'entry (cons (hasheq 'reference report-url)
                                            (if issue-url (list (hasheq 'reference issue-url)) '()))))))
  (define (entry url resource) (hasheq 'fullUrl url 'resource resource))
  (hasheq 'resourceType "Bundle" 'type (code:bundle-type "document") 'timestamp now
          'identifier (hasheq 'system "urn:ietf:rfc:3986" 'value (uuid-urn))
          'entry (cons (entry (uuid-urn) composition)
                       (append* (for/list ([p (in-list parts)])
                                  (match-define (list _m report-url report _gap issue-url issue) p)
                                  (cons (entry report-url report) (if issue (list (entry issue-url issue)) '())))))))

(define $care-gaps
  (make-operation
   care-gaps-definition
   (lambda (in subject)
     (define start (input in "periodStart"))
     (care-gaps (input in "topic") (input in "subject") start (input in "periodEnd")
                #:offset (or (period-offset start) (current-measure-offset))))))
(register-operation! $care-gaps)

;; ---- living examples ------------------------------------------------------------------------
(module+ test
  (require rackunit (only-in "value.rkt" cql-interval-low cql-interval-high cql-code model-node) (only-in fhirpath/temporal-ops moment->string))
  ;; the period's offset is its start's, in minutes
  (check-equal? (period-offset "2021-01-01T00:00:00-07:00") -420)
  (check-equal? (period-offset "2021-01-01T00:00:00+05:30") 330)
  (check-equal? (period-offset "2021-01-01T00:00:00Z") 0)
  (check-false (period-offset "2021-01-01"))
  ;; the Measurement Period is whole days, end inclusive, in the evaluation's zone (0 = UTC)
  (define mp (measurement-period "2021-01-01" "2021-12-31" 0))
  (check-equal? (moment->string (cql-interval-low mp)) "@2021-01-01T00:00:00.000Z")
  (check-equal? (moment->string (cql-interval-high mp)) "@2021-12-31T23:59:59.999Z")
  ;; … or an Interval<Date> when the library declares it so
  (define mpd (measurement-period "2025-01-01" "2025-12-31" #f #:date? #t))
  (check-equal? (moment->string (cql-interval-low mpd)) "@2025-01-01")
  (check-equal? (moment->string (cql-interval-high mpd)) "@2025-12-31")
  ;; the period parameter by its declared name, without case, and its type
  (define (pp src) (call-with-values (lambda () (period-parameter (ok-value (parse-cql src)))) list))
  (check-equal? (pp "library H\nparameter \"Measurement period\" Interval<Date>") '("Measurement period" #t))
  (check-equal? (pp "library E\nparameter \"Measurement Period\" Interval<DateTime>") '("Measurement Period" #f))
  (check-equal? (pp "library N\ndefine X: 1") '("Measurement Period" #f))
  ;; a report group per Measure.group, with its id and code, each scored on its own counts
  (define population-system (code-system-of codes:measure-population "initial-population"))
  (define (pop code) (hasheq 'code (hasheq 'coding (list (hasheq 'system population-system 'code code)))
                             'criteria (hasheq 'language "text/cql-identifier" 'expression code)))
  (define pops (map pop '("initial-population" "denominator" "denominator-exclusion" "numerator")))
  (define two-groups
    (hasheq 'url "http://example.org/Measure/M"
            'group (list (hasheq 'id "all" 'population pops) (hasheq 'id "medicare" 'code (hasheq 'text "Medicare") 'population pops))))
  (define gs (measure-groups two-groups))
  (define (total g counts subjects) (group-total (tally counts '()) subjects '()))
  (define rep (measure-report two-groups gs
                              (list (total (car gs) '(4 4 1 2) '(("Patient/a" "Patient/b") ("Patient/a") () ()))
                                    (total (cadr gs) '(2 2 0 1) '(() () () ())))
                              "2025-01-01" "2025-12-31"))
  (check-equal? (hash-ref rep 'type) "summary")
  (check-equal? (map (lambda (g) (hash-ref g 'id)) (hash-ref rep 'group)) '("all" "medicare"))
  (check-equal? (hash-ref (cadr (hash-ref rep 'group)) 'code) (hasheq 'text "Medicare"))
  (check-equal? (map (lambda (g) (hash-ref (hash-ref g 'measureScore) 'value)) (hash-ref rep 'group))
                (list (/ 2.0 3) 0.5))
  (check-equal? (map (lambda (p) (hash-ref p 'count)) (hash-ref (car (hash-ref rep 'group)) 'population)) '(4 4 1 2))
  ;; a subject list: each population with a member names a contained List of who
  (define listed (measure-report two-groups gs
                                 (list (total (car gs) '(2 1 0 0) '(("Patient/b" "Patient/a") ("Patient/a") () ()))
                                       (total (cadr gs) '(0 0 0 0) '(() () () ())))
                                 "2025-01-01" "2025-12-31" #:type "subject-list"))
  (check-equal? (hash-ref listed 'type) "subject-list")
  (check-equal? (map (lambda (p) (hash-ref (hash-ref p 'subjectResults (hasheq)) 'reference #f))
                     (hash-ref (car (hash-ref listed 'group)) 'population))
                '("#subjects-1-1" "#subjects-1-2" #f #f))
  (check-equal? (for/list ([l (in-list (hash-ref listed 'contained))])
                  (cons (hash-ref l 'id) (map (lambda (e) (hash-ref (hash-ref e 'item) 'reference)) (hash-ref l 'entry))))
                '(("subjects-1-1" "Patient/a" "Patient/b") ("subjects-1-2" "Patient/a")))
  ;; an individual report holds the subject's supplemental data: an Observation a value, each
  ;; named among the evaluated resources (a contained resource is referred to: FHIR's dom-3)
  (define sex (hasheq 'id "sde-sex" 'code (hasheq 'text "SDE Sex")
                      'criteria (hasheq 'language "text/cql-identifier" 'expression "SDE Sex")))
  (define individual
    (measure-report two-groups gs
                    (list (total (car gs) '(1 1 0 0) '(() () () ())) (total (cadr gs) '(0 0 0 0) '(() () () ())))
                    "2025-01-01" "2025-12-31" #:type "subject" #:subject "Patient/a"
                    #:supplemental (list (list sex (cql-code "F" "http://example.org/sex" #f "Female"))
                                         (list (hasheq 'criteria (hasheq 'expression "SDE Payer")) "self" "medicare"))))
  (check-equal? (hash-ref individual 'type) "individual")
  (check-equal? (map (lambda (o) (hash-ref o 'id)) (hash-ref individual 'contained)) '("sde-1-1" "sde-2-1" "sde-2-2"))
  (check-equal? (hash-ref individual 'evaluatedResource)
                (list (hasheq 'reference "#sde-1-1") (hasheq 'reference "#sde-2-1") (hasheq 'reference "#sde-2-2")))
  (let ([o (car (hash-ref individual 'contained))])
    (check-equal? (hash-ref o 'code) (hasheq 'text "SDE Sex"))
    (check-equal? (hash-ref (car (hash-ref (hash-ref o 'valueCodeableConcept) 'coding)) 'code) "F")
    (check-equal? (hash-ref (cadr (hash-ref (car (hash-ref o 'extension)) 'extension)) 'valueString) "sde-sex"))
  (check-equal? (hash-ref (cadr (hash-ref individual 'contained)) 'valueCodeableConcept) (hasheq 'text "self"))
  ;; a stratum of a value says it; a code as a coding
  (check-equal? (value-concept "F") (hasheq 'text "F"))
  (check-equal? (score-json 1/2) (hasheq 'value 0.5))
  (check-equal? (score-json 3) (hasheq 'value 3.0))
  (check-equal? (score-json 1) (hasheq 'value 1.0))
  ;; a measure observation that is an Observation counts as its value: a quantity, an integer, or
  ;; nothing; any other value as itself
  (define (weighed value) (model-node #f "FHIR.Observation" (hash-set value 'resourceType "Observation")))
  (check-equal? (score-json (aggregate-observed "Avg" (list (weighed (hasheq 'valueQuantity (hasheq 'value 96 'code "kg" 'unit "kg")))
                                                         (weighed (hasheq 'valueQuantity (hasheq 'value 98 'code "kg" 'unit "kg"))))))
                (hasheq 'value 97 'system "http://unitsofmeasure.org" 'code "kg"))
  (check-equal? (observed-value (weighed (hasheq 'valueInteger 4))) 4)
  (check-true (cql-null? (observed-value (weighed (hasheq 'valueString "heavy")))))
  (check-equal? (observed-value 7) 7))
