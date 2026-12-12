#lang racket/base

;;; elm-read-test.rkt — the reader of ELM JSON (cql/elm/read) held to three laws.
;;;
;;; a. ROUND TRIP over our own ELM. Every CQL library the repository holds that translates (the ELM,
;;;    QI-Core and QDM corpora, tests/vendor/ecqm/cql, tests/vendor/cql-ig, tests/cds-bench,
;;;    libraries/, examples/) is translated, written by json.rkt and read back; and every expression
;;;    and expected output of the HL7 suite (tests/vendor/cql-tests) likewise, node by node.
;;;      a1. what was read, written again, is the JSON it was read from — with no exception;
;;;      a2. what was read is the translation, statement by statement, `equal?` — EXCEPT where
;;;          json.rkt writes two structs as one JSON shape. Those are four, each a named
;;;          normalisation of the ORIGINAL (the read-back must be exactly the original normalised),
;;;          each counted, and nothing else is forgiven:
;;;            timezone                 (elm-component 'timezone x) is written TimezoneOffsetFrom, as
;;;                                     'timezoneoffset is: read back 'timezoneoffset
;;;            quantity-lexeme          a Quantity's decimal is written as a JSON number where a double
;;;                                     holds it: `7.30` comes back `7.3` (and `ToString(1.50 'mg')`
;;;                                     then answers '1.5 'mg'': json.rkt's loss, not the reader's)
;;;            convert                  (elm-to x T), `convert x to T`, is written To<T>, as the
;;;                                     operator To<T>(x) is: read back (elm-unary "To<T>" x T)
;;;            distinct-without-return  a query with no return clause has no place for its
;;;                                     ret-distinct ('all on the queries compile.rkt makes for a
;;;                                     mapped element): read back #f
;;;      a3. reading back changes no VALUE of the HL7 suite: each expression evaluated as translated
;;;          and as read back, in one environment, gives the same outcome;
;;;      a4. MinValue/MaxValue: the boundary node the reader makes is the translator's, for the seven
;;;          types and both ends.
;;;
;;; b. READING THE REFERENCE TRANSLATOR'S ELM. Every reference ELM JSON file under tests/vendor (the
;;;    ELM corpus's 32, the QI-Core corpus's 98, the QDM measures' 42) is read without error; a node
;;;    type or attribute the reader refuses is a failure that lists the types with their counts.
;;;      b2. Nothing was dropped on the way: each statement's expression, read and written back by
;;;          json.rkt, is the reference's JSON once the translator-version noise the corpus harness
;;;          names is set aside (elm-corpus-harness.rkt `normalize-elm`) — except four forms the
;;;          reader reads and json.rkt writes in its own, each classified by the first difference:
;;;            closed-default    an Interval that leaves a closed flag out (true): written `true`
;;;            timezone-from     ELM's older TimezoneFrom: written TimezoneOffsetFrom
;;;            choice-as-type    a ChoiceTypeSpecifier whose alternatives stand under `type`
;;;                              ({type: [specifier …]}, the QDM fixtures' translator): written `choice`
;;;            as-name-and-type  an As with asType AND asTypeSpecifier: the specifier is written
;;;
;;; c. RUNNING FROM THE REFERENCE'S ELM. A library linked from the reference translator's ELM for
;;;    itself and every library it includes (run.rkt `link-runtime-library`, no CQL read) against the
;;;    same library run from its CQL (our translation), definition by definition:
;;;      c1. the four QI-Core measures of qicore-measure-test.rkt over their 190 MADiE cases, patient by
;;;          patient, and the populations each route computes against the case's MeasureReport;
;;;      c2. every library of the three corpora that has reference ELM, over NO data (as
;;;          evaluator-test.rkt runs the ELM corpus): every expression definition;
;;;      c3. (beyond what was asked) the QDM measures of qdm-measure-test.rkt over their cqm-models
;;;          patients — twice: as published, and with the one adaptation they need to run here.
;;;    The eCQMs of measure-test.rkt (tests/vendor/ecqm) are NOT run from reference ELM: that corpus
;;;    holds CQL, Measures, value sets and patients and no ELM (the ELM corpus's EXM libraries are
;;;    other libraries).
;;;    A difference is classified by cause: `not-run` (the ELM route raises for a node or operator the
;;;    interpreter does not run), `error-from-elm` / `error-from-cql` (an error on one side),
;;;    `errors-differ`, `same-as-printed` (values that print alike and are not `equal?`),
;;;    `value-differs`. Every difference must be one NAMED below; the counts are floors and ceilings.
;;;      - c2, 4 × error-from-cql: QDM StatinTherapy's "LDL in past 2 years" and the three definitions
;;;        that use it. This translator does not translate it (a query alias inside `sort by`; nor
;;;        could the reference: its ELM holds Null there), so the CQL route raises the translation
;;;        error and the ELM route answers null.
;;;        (One more was found by this law and fixed the day it was written: `.period` of a LIST of
;;;        tuples, which the reference writes as a Query over the list and this translator wrote as a
;;;        Property of the list — null for any list. compile.rkt writes the Query now.)
;;;      - c3, as published: the fixtures' ELM (an older translator) names value sets and code systems
;;;        by bare OID (`2.16.840.1…`), where their CQL writes `urn:oid:2.16.840.1…` and this engine's
;;;        QDM representation and cqm value-set reading are keyed that way: retrieves fail with "value
;;;        set … is not available" and direct-reference codes do not match. The adaptation is the
;;;        prefix on a codesystem's or valueset's id that is a bare OID (`with-oid-urls`).
;;;      - c3, adapted, same-as-printed: CMS903v0. Its ELM says `using QDM version '5.6'` under the
;;;        uri of QDM 5.5, and its retrieves name `{urn:healthit-gov:qdm:v5_5}…`: the records are read
;;;        by the 5.5 model where the CQL route reads them by 5.6, and a record of one model is not
;;;        `equal?` to the same record of another.
;;;      - c3, 4 × error-from-cql: StatinTherapy, as in c2.
;;;    No operator the reference corpora write is missing from the interpreter's registry (c0 counts).

(require rackunit racket/list racket/string racket/file racket/path racket/match racket/runtime-path
         json xml
         (only-in cql/parser/parse parse-cql parse-cql-expr)
         (only-in cql/parser/ast cql-library-defs cql-def? cql-def-name)
         (only-in cql/compile compile-library compile-expr current-library-resolver)
         (only-in cql/elm/json elm->jsexpr)
         cql/elm/ast
         cql/elm/read
         (only-in cql/interp eval-elm make-ienv)
         (only-in (submod cql/interp ir) OPS)
         (only-in cql/error cql-error? cql-error-string)
         (only-in cql/value current-evaluation-offset)
         cql/run
         (only-in cql/cqm cqm-patient-records cqm-measure-period)
         (only-in fhir/result/result ok? ok-value)
         "elm-corpus-harness.rkt")

(define-runtime-path vendor "vendor")
(define-runtime-path cds-bench "cds-bench")
(define-runtime-path libraries "../libraries")
(define-runtime-path examples "../examples")

(define started (current-inexact-milliseconds))

;; ---- shared helpers ------------------------------------------------------------
;; short : any [n] -> string   a value in a report, cut at n characters
(define (short x [n 150])
  (define s (if (string? x) x (format "~s" x)))
  (if (> (string-length s) n) (string-append (substring s 0 n) "…") s))

;; tally : (listof X) -> (listof (cons X count))   by value, largest first, then by text
(define (tally xs)
  (sort (for/fold ([h (hash)] #:result (hash->list h)) ([x (in-list xs)]) (hash-update h x add1 0))
        (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string<? (format "~s" (car a)) (format "~s" (car b))))))))

;; rewrite : (node -> node) any -> any   a function applied bottom-up to every prefab struct of a tree
(define (rewrite f x)
  (cond [(pair? x) (cons (rewrite f (car x)) (rewrite f (cdr x)))]
        [(prefab-struct-key x)
         => (lambda (key) (f (apply make-prefab-struct key
                                    (for/list ([field (in-vector (struct->vector x) 1)]) (rewrite f field)))))]
        [else x]))

;; ---- a. round trip ---------------------------------------------------------------
;; as-written : lexeme -> lexeme   a decimal as the JSON number json.rkt writes for it says it (its
;; `decimal-json`): an integer as it is; one a double holds exactly, without its trailing zeros; any
;; other, the lexeme
(define (as-written lexeme)
  (define exact (string->number lexeme 10 'number-or-false 'decimal-as-exact))
  (cond [(not (and exact (rational? exact))) lexeme]
        [(regexp-match? #px"^[+-]?[0-9]+$" lexeme) (number->string exact)]
        [(eqv? (string->number (number->string (exact->inexact exact)) 10 'number-or-false 'decimal-as-exact) exact)
         (let ([s (regexp-replace #rx"0+$" lexeme "")]) (if (regexp-match? #rx"[.]$" s) (string-append s "0") s))]
        [else lexeme]))

;; normalisations : (listof (cons name (node -> node)))   the four cases in which json.rkt writes two
;; structs as one JSON shape (the header says each)
(define normalisations
  (list (cons 'timezone
              (lambda (n) (match n [(elm-component 'timezone o) (elm-component 'timezoneoffset o)] [_ n])))
        (cons 'quantity-lexeme
              (lambda (n) (match n [(elm-quantity (? string? v) u) (elm-quantity (as-written v) u)] [_ n])))
        (cons 'convert
              (lambda (n) (match n [(elm-to o t) (elm-unary (string-append "To" t) o t)] [_ n])))
        (cons 'distinct-without-return
              (lambda (n) (match n [(elm-query s l r w #f (not #f) so a) (elm-query s l r w #f #f so a)] [_ n])))))

;; normal : ELM -> ELM   every normalisation applied
(define (normal x) (for/fold ([x x]) ([n (in-list normalisations)]) (rewrite (cdr n) x)))

;; needed : ELM -> (listof name)   the normalisations that change it
(define (needed x)
  (for/list ([n (in-list normalisations)] #:unless (equal? (rewrite (cdr n) x) x)) (car n)))

;; A RoundTrip is (list label original read-back json-identical?): one statement or expression
;; round-trip : label ELM (jsexpr -> ELM) -> RoundTrip
(define (round-trip label original read)
  (define js (elm->jsexpr original))
  (define back (read js))
  (list label original back (equal? (elm->jsexpr back) js)))

;; report-round-trips : name (listof RoundTrip) -> (values exact (listof (cons name count)))
;; prints the counts and holds the two laws that admit no exception: JSON identity, and equality with
;; the original normalised
(define (report-round-trips name trips)
  (define exact (count (lambda (t) (equal? (second t) (third t))) trips))
  (define inexact (filter (lambda (t) (not (equal? (second t) (third t)))) trips))
  (define by-normalisation (tally (append-map (lambda (t) (needed (second t))) inexact)))
  (printf "  round trip, ~a: ~a read back, ~a equal?, ~a equal once normalised ~s; JSON written again identical: ~a\n"
          name (length trips) exact (length inexact) by-normalisation (count fourth trips))
  (for ([t (in-list (take inexact (min 4 (length inexact))))])
    (printf "      ~a ~s\n" (short (first t) 110) (needed (second t))))
  (check-equal? (for/list ([t (in-list trips)] #:unless (fourth t)) (first t)) '()
                (format "~a: read back and written again is not the JSON it was read from" name))
  (check-equal? (for/list ([t (in-list trips)] #:unless (equal? (third t) (normal (second t)))) (first t)) '()
                (format "~a: read back is not the translation, the named normalisations aside" name))
  (values exact by-normalisation))

;; cql-files : dir -> (listof path)   the directory's .cql files, in name order
(define (cql-files dir)
  (sort (for/list ([f (in-list (directory-list dir #:build? #t))] #:when (regexp-match? #rx"[.]cql$" (path->string f))) f)
        string<? #:key path->string))

;; directory-libraries : dir -> (listof (list package name cql-library resolver))   the libraries of
;; a plain directory (includes found beside them, else among the libraries the engine ships); a
;; `#lang cql` line is left out as the module reader leaves it out
(define (directory-libraries dir)
  (define resolver (directory-resolver dir))
  (for*/list ([f (in-list (cql-files dir))]
              [r (in-value (parse-cql (regexp-replace #rx"^#lang[^\n]*" (file->string f) "")))]
              #:when (ok? r))
    (list (path->string (file-name-from-path dir)) (path->string (path-replace-extension (file-name-from-path f) #""))
          (ok-value r) resolver)))

(define corpora (list (build-path vendor "elm-corpus") (build-path vendor "qicore-2024" "elm-corpus")
                      (build-path vendor "qdm" "measures")))
(define plain-directories (list (build-path vendor "ecqm" "cql") (build-path vendor "cql-ig") cds-bench libraries examples))
(define cql-file-count
  (+ (for*/sum ([c (in-list corpora)] [p (in-list (directory-list c #:build? #t))] #:when (directory-exists? p))
       (length (cql-files p)))
     (for/sum ([d (in-list plain-directories)]) (length (cql-files d)))))
(define all-libraries (append (append-map corpus-libraries corpora) (append-map directory-libraries plain-directories)))

;; translated : (listof (list package name elm-library))   and the libraries that do not translate
(define-values (translated untranslated)
  (for/fold ([done '()] [failed '()] #:result (values (reverse done) (reverse failed)))
            ([entry (in-list all-libraries)])
    (match-define (list package name library resolver) entry)
    (define r (with-handlers ([exn:fail? (lambda (_) #f)])
                (parameterize ([current-library-resolver resolver]) (compile-library library))))
    (if (and r (ok? r))
        (values (cons (list package name (ok-value r)) done) failed)
        (values done (cons (format "~a/~a" package name) failed)))))

(define (statement-name s) (if (elm-def? s) (elm-def-name s) (elm-function-def-name s)))
(define (without-statements lib) (struct-copy elm-library lib [statements '()]))

(test-case "a. round trip: every library that translates, statement by statement"
  (define-values (headers statements)
    (for/fold ([headers '()] [statements '()]) ([t (in-list translated)])
      (match-define (list package name elm) t)
      (define label (format "~a/~a" package name))
      (define js (elm->jsexpr elm))
      (define back (jsexpr->elm js))
      (check-equal? (length (elm-library-statements back)) (length (elm-library-statements elm)) label)
      (values (cons (list label (without-statements elm) (without-statements back) (equal? (elm->jsexpr back) js)) headers)
              (append (for/list ([s (in-list (elm-library-statements elm))] [b (in-list (elm-library-statements back))])
                        (list (format "~a: ~a" label (statement-name s)) s b #t))
                      statements))))
  (printf "  round trip: ~a .cql files, ~a parse, ~a translate (not: ~a)\n"
          cql-file-count (length all-libraries) (length translated) untranslated)
  (define-values (header-exact _h) (report-round-trips "library sections (all but the statements)" headers))
  (define-values (exact by-normalisation) (report-round-trips "statements" statements))
  (check-true (>= cql-file-count 191) "fewer .cql files than the floor")
  (check-true (>= (length all-libraries) 191) "fewer libraries parse than the floor")
  (check-true (>= (length translated) 190) "fewer libraries translate than the floor")
  (check-equal? header-exact (length translated) "a library's sections are not read back exactly")
  (check-true (>= (length statements) 5646) "fewer statements than the floor")
  (check-true (>= exact 5624) "fewer statements read back equal? than the floor")
  ;; ceilings: no more statements may need a normalisation than were measured
  (for ([ceiling (in-list '((timezone . 9) (quantity-lexeme . 1) (distinct-without-return . 12) (convert . 0)))])
    (check-true (<= (cond [(assq (car ceiling) by-normalisation) => cdr] [else 0]) (cdr ceiling))
                (format "more statements need the ~a normalisation than the ceiling" (car ceiling)))))

;; ---- the HL7 suite: every expression and expected output, as evaluator-test.rkt finds them -------
(define (all-tests x)
  (cond [(and (element? x) (eq? (element-name x) 'test)) (list x)]
        [(element? x) (append-map all-tests (element-content x))]
        [else '()]))
(define (texts t name)
  (for/list ([c (in-list (element-content t))] #:when (and (element? c) (eq? (element-name c) name)))
    (string-trim (apply string-append (for/list ([p (element-content c)] #:when (pcdata? p)) (pcdata-string p))))))
;; compile-text : string -> ELM|#f
(define (compile-text s)
  (with-handlers ([(lambda (_) #t) (lambda (_) #f)])
    (define p (parse-cql-expr s))
    (and (ok? p) (let ([c (compile-expr (ok-value p))]) (and (ok? c) (ok-value c))))))
;; outcome : (-> CqlValue) -> Outcome   (list 'value v) or (list 'error message)
(define (outcome thunk)
  (with-handlers ([cql-error? (lambda (e) (list 'error (cql-error-string e)))]
                  [exn:fail? (lambda (e) (list 'error (exn-message e)))])
    (list 'value (thunk))))

(define suite-trips
  (for*/list ([f (in-list (sort (directory-list (build-path vendor "cql-tests") #:build? #t) string<? #:key path->string))]
              #:when (regexp-match? #rx"[.]xml$" (path->string f))
              [t (in-list (all-tests (document-element (call-with-input-file f read-xml))))]
              [s (in-list (append (texts t 'expression) (texts t 'output)))]
              [elm (in-value (compile-text s))] #:when elm)
    (round-trip s elm jsexpr->elm-expression)))

(test-case "a. round trip: every HL7 suite expression's ELM node"
  (define-values (exact by-normalisation) (report-round-trips "HL7 suite expressions" suite-trips))
  (check-true (>= (length suite-trips) 3590) "fewer HL7 suite expressions than the floor")
  (check-true (>= exact 3576) "fewer suite expressions read back equal? than the floor")
  (for ([ceiling (in-list '((timezone . 1) (quantity-lexeme . 7) (convert . 6) (distinct-without-return . 0)))])
    (check-true (<= (cond [(assq (car ceiling) by-normalisation) => cdr] [else 0]) (cdr ceiling))
                (format "more suite expressions need the ~a normalisation than the ceiling" (car ceiling))))
  ;; a3: the value as translated and as read back, in one environment (one `now`)
  (define differing
    (for*/list ([t (in-list suite-trips)]
                [env (in-value (make-ienv))]
                [a (in-value (outcome (lambda () (eval-elm (second t) env))))]
                [b (in-value (outcome (lambda () (eval-elm (third t) env))))]
                #:unless (equal? a b))
      (list (first t) a b)))
  (printf "  round trip, HL7 suite values: ~a expressions evaluated as translated and as read back, ~a differ\n"
          (length suite-trips) (length differing))
  (for ([d (in-list (take differing (min 5 (length differing))))]) (printf "      ~s\n" d))
  (check-equal? (map first differing) '() "reading an expression's ELM back changed its value"))

(test-case "a. MinValue/MaxValue: the reader's boundary node is the translator's"
  (define trips
    (for*/list ([which (in-list '("minimum" "maximum"))]
                [type (in-list '("Integer" "Long" "Decimal" "Quantity" "DateTime" "Date" "Time"))])
      (define elm (compile-text (format "~a ~a" which type)))
      (check-true (elm-minmax? elm) (format "~a ~a does not translate to a MinValue/MaxValue" which type))
      (list (format "~a ~a" which type) elm (jsexpr->elm-expression (elm->jsexpr elm)))))
  (printf "  round trip, MinValue/MaxValue: ~a of ~a boundary nodes as the translator makes them\n"
          (count (lambda (t) (equal? (second t) (third t))) trips) (length trips))
  (check-equal? (for/list ([t (in-list trips)] #:unless (equal? (second t) (third t))) (first t)) '()))

;; ---- b. the reference translator's ELM ---------------------------------------------
;; reference-files : (listof path)   every reference ELM JSON file under tests/vendor, in path order
(define reference-files
  (sort (for/list ([f (in-directory vendor)] #:when (regexp-match? #rx"[.]elm[.]json$" (path->string f))) f)
        string<? #:key path->string))
;; reference-json : path -> jsexpr ; reference-elm : path -> elm-library   each file read once
(define reference-jsons (make-hash))
(define (reference-json f) (hash-ref! reference-jsons (path->string f) (lambda () (call-with-input-file f read-json))))
(define reference-elms (make-hash))
(define (reference-elm f) (hash-ref! reference-elms (path->string f) (lambda () (jsexpr->elm (reference-json f)))))
;; statement-jsons : jsexpr -> (listof Obj)   a library's statements as JSON
(define (statement-jsons j) (hash-ref (hash-ref (hash-ref j 'library) 'statements (hash)) 'def '()))

(test-case "b. every reference ELM file is read; nothing is refused"
  ;; a file that is refused: every statement is read on its own, so that each refusal is counted
  (define-values (read-count statements refusals)
    (for/fold ([n 0] [statements 0] [refusals '()]) ([f (in-list reference-files)])
      (define r (with-handlers ([exn:fail? values]) (reference-elm f)))
      (cond
        [(elm-library? r)
         (check-not-exn (lambda () (elm->jsexpr r)) (format "~a: what was read cannot be written" f))
         (values (add1 n) (+ statements (length (elm-library-statements r))) refusals)]
        [else
         (printf "    refused ~a: ~a\n" (file-name-from-path f) (short (exn-message r)))
         (values n statements
                 (append (for*/list ([d (in-list (statement-jsons (reference-json f)))]
                                     [e (in-value (with-handlers ([exn:fail? values])
                                                    (and (hash-ref d 'expression #f) (jsexpr->elm-expression (hash-ref d 'expression)) #f)))]
                                     #:when e)
                           (if (exn:fail:elm-read? e)
                               (list (exn:fail:elm-read-kind e) (exn:fail:elm-read-type e) (exn:fail:elm-read-attribute e))
                               (list 'error (short (exn-message e) 60) #f)))
                         refusals))])))
  (define by-corpus
    (tally (for/list ([f (in-list reference-files)])
             (cond [(regexp-match? #rx"qicore-2024" (path->string f)) "QI-Core"]
                   [(regexp-match? #rx"/qdm/" (path->string f)) "QDM"]
                   [else "ELM corpus"]))))
  (printf "  reference ELM: ~a files ~s, ~a read, ~a statements; refused node types and attributes: ~s\n"
          (length reference-files) by-corpus read-count statements (tally refusals))
  (check-equal? (length reference-files) 172)
  (check-equal? read-count 172 "a reference ELM file is not read")
  (check-equal? (tally refusals) '() "node types or attributes of the reference ELM the reader refuses")
  (check-true (>= statements 4508) "fewer reference statements read than the floor"))

;; written-back-class : jsexpr jsexpr -> symbol|#f   #f when the two normalised trees are the same;
;; else the class of their FIRST difference (keys in name order): one of the four forms the header
;; names, or 'unnamed
(define (written-back-class reference ours)
  (let walk ([a reference] [b ours])
    (cond [(equal? a b) #f]
          [(and (hash? a) (hash? b))
           (define type (hash-ref a 'type #f))
           (for/or ([k (in-list (sort (remove-duplicates (append (hash-keys a) (hash-keys b))) symbol<?))])
             (cond [(and (not (hash-has-key? a k)) (memq k '(lowClosed highClosed)) (equal? type "Interval")
                         (eq? (hash-ref b k) #t))
                    'closed-default]
                   [(and (not (hash-has-key? a k)) (eq? k 'choice) (list? type)) 'choice-as-type]
                   [(and (not (hash-has-key? b k)) (eq? k 'asType) (hash-has-key? a 'asTypeSpecifier)) 'as-name-and-type]
                   [(and (eq? k 'type) (equal? type "TimezoneFrom") (equal? (hash-ref b k #f) "TimezoneOffsetFrom"))
                    'timezone-from]
                   [(not (and (hash-has-key? a k) (hash-has-key? b k))) 'unnamed]
                   [else (walk (hash-ref a k) (hash-ref b k))]))]
          [(and (list? a) (list? b) (= (length a) (length b))) (for/or ([x (in-list a)] [y (in-list b)]) (walk x y))]
          [else 'unnamed])))

(test-case "b. what was read, written back, is the reference's JSON"
  (define rows
    (for*/list ([f (in-list reference-files)]
                [d (in-list (statement-jsons (reference-json f)))]
                #:when (hash-ref d 'expression #f))
      (define expression (hash-ref d 'expression))
      (list (format "~a: ~a" (file-name-from-path f) (hash-ref d 'name))
            (written-back-class (normalize-elm expression)
                                (normalize-elm (elm->jsexpr (jsexpr->elm-expression expression)))))))
  (define classes (tally (filter values (map second rows))))
  (printf "  reference ELM written back: ~a expressions, ~a the reference's JSON, ~a in the named forms ~s\n"
          (length rows) (count (lambda (r) (not (second r))) rows) (count second rows) classes)
  (check-true (>= (length rows) 4429) "fewer reference expressions than the floor")
  (check-true (>= (count (lambda (r) (not (second r))) rows) 4391) "fewer expressions written back as the reference's JSON than the floor")
  (check-equal? (for/list ([r (in-list rows)] #:when (eq? (second r) 'unnamed)) (first r)) '()
                "an expression read and written back differs from the reference in a form no one has named")
  (for ([ceiling (in-list '((closed-default . 7) (timezone-from . 9) (choice-as-type . 6) (as-name-and-type . 16)))])
    (check-true (<= (cond [(assq (car ceiling) classes) => cdr] [else 0]) (cdr ceiling))
                (format "more expressions in the form ~a than the ceiling" (car ceiling)))))

;; ---- c. running from the reference's ELM ---------------------------------------------
;; leaf : string -> string   a library's name from an include's path ("http://…/FHIRHelpers")
(define (leaf path) (last (string-split path "/")))

;; includeds : elm-library (name version -> elm-library|#f) -> (listof (list name version elm-library))
;; what answers every include the library reaches, each (path, version) asked for once — named as
;; the ELM names it (the reference writes a namespaced path), which is how link-runtime-library
;; finds it; an include nothing answers is left out (the link says so)
(define (includeds main find)
  (define seen (make-hash))
  (let walk ([lib main])
    (for ([i (in-list (elm-library-includes lib))])
      (define key (cons (elm-include-path i) (elm-include-version i)))
      (unless (hash-has-key? seen key)
        (define answer (find (leaf (elm-include-path i)) (elm-include-version i)))
        (hash-set! seen key answer)
        (when answer (walk answer)))))
  (for/list ([(key answer) (in-hash seen)] #:when answer) (list (car key) (cdr key) answer)))

;; definition-names : cql-library -> (listof string)   its expression definitions
(define (definition-names library)
  (for/list ([d (in-list (cql-library-defs library))] #:when (cql-def? d)) (format "~a" (cql-def-name d))))

;; A Row is (list where definition from-cql from-elm): one definition's Outcome by each route
;; rows-of : where (listof name) (-> rlib) (-> rlib) -> (listof Row)   a route that cannot be linked
;; answers its error for every definition
(define (rows-of where names link-cql link-elm)
  (define a (outcome link-cql))
  (define b (outcome link-elm))
  (define (value linked name) (if (eq? (car linked) 'value) (outcome (lambda () (rlib-value (cadr linked) name))) linked))
  (for/list ([name (in-list names)]) (list where name (value a name) (value b name))))

(define (differs? row) (not (equal? (third row) (fourth row))))

;; cause : Row -> symbol   why the two routes differ (the header says each)
(define (cause row)
  (match* ((third row) (fourth row))
    [((list 'value _) (list 'error e))
     (if (regexp-match? #rx"unsupported operator|cannot evaluate ELM node|unsupported " e) 'not-run 'error-from-elm)]
    [((list 'error _) (list 'value _)) 'error-from-cql]
    [((list 'error _) (list 'error _)) 'errors-differ]
    [((list 'value a) (list 'value b)) (if (equal? (format "~s" a) (format "~s" b)) 'same-as-printed 'value-differs)]))

;; report-rows : name (listof Row) -> (listof Row)   prints the comparison — compared, same (values,
;; errors), different by cause with examples — and answers the rows that differ
(define (report-rows name rows)
  (define bad (filter differs? rows))
  (define same (filter (lambda (r) (not (differs? r))) rows))
  (printf "  from the reference's ELM vs from the CQL, ~a: ~a definitions compared, ~a same (~a values, ~a errors), ~a different ~s\n"
          name (length rows) (length same)
          (count (lambda (r) (eq? 'value (car (third r)))) same) (count (lambda (r) (eq? 'error (car (third r)))) same)
          (length bad) (tally (map cause bad)))
  (for ([c (in-list (remove-duplicates (map cause bad)))])
    (define of-cause (filter (lambda (r) (eq? (cause r) c)) bad))
    (for ([r (in-list (take of-cause (min 2 (length of-cause))))])
      (printf "      ~a  ~a: ~a\n        from the CQL: ~a\n        from the ELM: ~a\n"
              c (first r) (second r) (short (third r)) (short (fourth r)))))
  bad)

;; check-named! : name (listof Row) (Row -> boolean) -> void   every difference is one the header names
(define (check-named! name bad known?)
  (check-equal? (for/list ([r (in-list bad)] #:unless (known? r)) (list (cause r) (first r) (second r))) '()
                (format "~a: a difference between the two routes that no one has named" name)))

;; c0. the operators the reference writes that the interpreter's registry does not hold
(test-case "c. no operator of the reference ELM is missing from the interpreter's registry"
  (define missing
    (for*/list ([f (in-list reference-files)]
                [x (in-list (let scan ([x (reference-elm f)])
                              (cond [(pair? x) (append (scan (car x)) (scan (cdr x)))]
                                    [(prefab-struct-key x)
                                     (append (cond [(elm-nary? x) (list (elm-nary-op x))] [(elm-unary? x) (list (elm-unary-op x))] [else '()])
                                             (append-map scan (cdr (vector->list (struct->vector x)))))]
                                    [else '()])))]
                #:unless (hash-ref OPS x #f))
      (cons x (path->string (file-name-from-path f)))))
  (printf "  reference ELM: operators the interpreter's registry lacks: ~s\n" (tally (map car missing)))
  (check-equal? (tally (map car missing)) '()))

;; ---- c1. the QI-Core measures over their MADiE cases --------------------------------------
(define qicore (build-path vendor "qicore-2024"))
(define qicore-libraries (build-path qicore "elm-corpus" "ecqm-content-qicore-2024"))

;; utc-period : date date -> Interval<DateTime>   as qicore-measure-harness.rkt's `period`
(define (utc-period s e)
  (parameterize ([current-evaluation-offset 0])
    (eval-elm (ok-value (compile-expr (ok-value (parse-cql-expr (format "Interval[@~aT00:00:00.000Z, @~aT23:59:59.999Z]" s e)))))
              (make-ienv))))

(test-case "c. the QI-Core measures: every definition, every patient, from the reference's ELM and from the CQL"
  (define resolver
    (caching-resolver
     (lambda (n _v)
       (define f (build-path qicore-libraries (format "~a.cql" n)))
       (and (file-exists? f) (let ([r (parse-cql (file->string f))]) (and (ok? r) (ok-value r)))))))
  (define (find name _version) (reference-elm (build-path qicore-libraries (format "~a.elm.json" name))))
  (define terminology (valuesets->terminology (read-json-files (build-path qicore "valueset"))))
  ;; per case: its Rows, and the populations (expected, from the CQL, from the ELM)
  (define-values (rows populations)
    (for*/fold ([rows '()] [populations '()])
               ([mfile (in-list (sort (map path->string (directory-list (build-path qicore "measure"))) string<?))]
                [m (in-value (path->string (path-replace-extension mfile #"")))]
                [measure (in-value (call-with-input-file (build-path qicore "measure" mfile) read-json))]
                [library (in-value (resolver (string->symbol m) #f))]
                [main (in-value (find m #f))]
                [included (in-value (includeds main find))]
                [names (in-value (definition-names library))]
                [c (in-list (sort (map path->string (directory-list (build-path qicore "tests" m))) string<?))]
                #:when (directory-exists? (build-path qicore "tests" m c)))
      (define dir (build-path qicore "tests" m c))
      (define report (for/first ([f (in-directory dir)] #:when (regexp-match? #rx"MeasureReport" (path->string f)))
                       (call-with-input-file f read-json)))
      (define expected
        (for*/hash ([g (in-list (hash-ref report 'group '()))] [p (in-list (hash-ref g 'population '()))])
          (values (hash-ref (car (hash-ref (hash-ref p 'code) 'coding)) 'code) (hash-ref p 'count 0))))
      (define period (hash-ref report 'period))
      (define parameters (hash "Measurement Period" (utc-period (hash-ref period 'start) (hash-ref period 'end))))
      (define data (resources->data (read-json-files dir) #:patient-context? #f))
      (define (from-cql) (load-runtime-library library #:resolver resolver #:data data #:valuesets terminology
                                               #:offset 0 #:parameters parameters))
      (define (from-elm) (link-runtime-library main included #:data data #:valuesets terminology
                                               #:offset 0 #:parameters parameters))
      (values (append (rows-of (format "~a/~a" m c) names from-cql from-elm) rows)
              (cons (list (format "~a/~a" m c) expected
                          (outcome (lambda () (measure-populations measure (from-cql))))
                          (outcome (lambda () (measure-populations measure (from-elm)))))
                    populations))))
  (define bad (report-rows "QI-Core measures (4 measures, their MADiE cases)" rows))
  (define (agrees p route) (equal? (route p) (list 'value (second p))))
  (printf "  QI-Core populations against the cases' MeasureReports: ~a cases; from the CQL ~a agree, from the reference's ELM ~a agree; the two routes differ on ~a\n"
          (length populations) (count (lambda (p) (agrees p third)) populations) (count (lambda (p) (agrees p fourth)) populations)
          (count (lambda (p) (not (equal? (third p) (fourth p)))) populations))
  (check-equal? (length populations) 190)
  (check-true (>= (length rows) 3020) "fewer QI-Core definitions compared than the floor")
  (check-true (>= (count (lambda (r) (eq? 'value (car (fourth r)))) rows) 3020) "fewer QI-Core definitions answer a value from the reference's ELM than the floor")
  (check-equal? (length bad) 0 "QI-Core: a definition differs between the reference's ELM and the CQL")
  (check-named! "QI-Core measures" bad (lambda (_) #f))
  (check-true (>= (count (lambda (p) (agrees p fourth)) populations) 188) "fewer QI-Core cases agree with their MeasureReport from the reference's ELM than the floor")
  (check-equal? (for/list ([p (in-list populations)] #:unless (equal? (third p) (fourth p))) (first p)) '()
                "QI-Core: populations differ between the two routes"))

;; ---- c2. every corpus library with reference ELM, over no data -------------------------------
;; corpus-elm-finder : corpus-dir package -> (name version -> elm-library|#f)   the reference ELM that
;; answers an include: the package's own, else another package's of the corpus, the one of that
;; version first (as elm-corpus-harness.rkt's `package-resolver` finds the CQL)
(define ((corpus-elm-finder corpus package) name version)
  (define candidates
    (for*/list ([dir (in-list (cons (build-path corpus package)
                                    (filter directory-exists? (directory-list corpus #:build? #t))))]
                [f (in-value (build-path dir (format "~a.elm.json" name)))]
                #:when (file-exists? f))
      (reference-elm f)))
  (or (for/first ([e (in-list candidates)] #:when (equal? (elm-library-version e) version)) e)
      (and (pair? candidates) (car candidates))))

;; untranslated-statin? : Row -> boolean   the QDM definitions this translator does not translate
(define (untranslated-statin? r)
  (and (eq? (cause r) 'error-from-cql) (regexp-match? #rx"CMS735v0" (first r))
       (regexp-match? #rx"unknown identifier 'ldl'" (cadr (third r)))))

(test-case "c. every corpus library over no data: from the reference's ELM and from the CQL"
  (define rows
    (for*/list ([corpus (in-list corpora)]
                [entry (in-list (corpus-libraries corpus))]
                [f (in-value (build-path corpus (first entry) (format "~a.elm.json" (second entry))))]
                #:when (file-exists? f)
                [row (in-list (let ([main (reference-elm f)])
                                (rows-of (format "~a/~a" (first entry) (second entry)) (definition-names (third entry))
                                         (lambda () (load-runtime-library (third entry) #:resolver (fourth entry)))
                                         (lambda () (link-runtime-library main (includeds main (corpus-elm-finder corpus (first entry))))))))])
      row))
  (define bad (report-rows "the three corpora over no data" rows))
  (check-true (>= (length rows) 2724) "fewer corpus definitions compared than the floor")
  (check-true (>= (- (length rows) (length bad)) 2720) "fewer corpus definitions the same than the floor")
  (check-true (<= (length bad) 4) "more corpus definitions differ than the ceiling")
  (check-equal? (count (lambda (r) (eq? (cause r) 'not-run)) bad) 0 "the interpreter does not run a node of the reference's ELM")
  (check-named! "the three corpora over no data" bad
                untranslated-statin?))

;; ---- c3. the QDM measures over their cqm-models patients --------------------------------------
(define qdm (build-path vendor "qdm"))

;; with-oid-urls : elm-library -> elm-library   a codesystem's or valueset's id that is a bare OID given
;; the `urn:oid:` the fixtures' CQL writes (and the engine's QDM data and value sets are keyed by)
(define (with-oid-urls lib)
  (define (url id) (if (and (string? id) (regexp-match? #px"^[0-9]+([.][0-9]+)+$" id)) (string-append "urn:oid:" id) id))
  (struct-copy elm-library lib
               [codesystems (for/list ([c (in-list (elm-library-codesystems lib))])
                              (struct-copy elm-codesystem-def c [id (url (elm-codesystem-def-id c))]))]
               [valuesets (for/list ([v (in-list (elm-library-valuesets lib))])
                            (struct-copy elm-valueset-def v [id (url (elm-valueset-def-id v))]))]))

;; qdm-rows : (elm-library -> elm-library) -> (listof Row)   every definition of each measure's main
;; library over each of its patients (qdm-measure-harness.rkt's data, value sets, period and offset),
;; the reference's ELM read through `adapt`
(define (qdm-rows adapt)
  (define adapted (make-hash))
  (for*/list ([mdir (in-list (sort (map path->string (directory-list (build-path qdm "measures"))) string<?))]
              [pdir (in-value (build-path qdm "patients" mdir))]
              #:when (directory-exists? pdir)
              [measure (in-value (call-with-input-file (build-path qdm "measures" mdir "measure.json") read-json))]
              [resolver (in-value (caching-resolver
                                   (lambda (n _v)
                                     (define f (build-path qdm "measures" mdir (format "~a.cql" n)))
                                     (and (file-exists? f) (let ([r (parse-cql (file->string f))]) (and (ok? r) (ok-value r)))))))]
              [find (in-value (lambda (name _version)
                                (define f (build-path qdm "measures" mdir (format "~a.elm.json" name)))
                                (and (file-exists? f) (hash-ref! adapted (path->string f) (lambda () (adapt (reference-elm f)))))))]
              [name (in-value (hash-ref measure 'main_cql_library))]
              [library (in-value (resolver (string->symbol name) #f))]
              [main (in-value (find name #f))]
              [included (in-value (includeds main find))]
              [terminology (in-value (valuesets->terminology
                                      (list (call-with-input-file (build-path qdm "measures" mdir "value_sets.json") read-json))))]
              [parameters (in-value (let-values ([(s e) (cqm-measure-period measure)])
                                      (hash "Measurement Period"
                                            (parameterize ([current-evaluation-offset 0])
                                              (eval-elm (ok-value (compile-expr (ok-value (parse-cql-expr (format "Interval[@~aZ, @~aZ]" s e)))))
                                                        (make-ienv))))))]
              [pf (in-list (sort (map path->string (directory-list pdir)) string<?))]
              [data (in-value (resources->data (cqm-patient-records (call-with-input-file (build-path pdir pf) read-json))
                                               #:patient-context? #f))]
              [row (in-list (rows-of (format "~a/~a" mdir pf) (definition-names library)
                                     (lambda () (load-runtime-library library #:resolver resolver #:data data #:valuesets terminology
                                                                      #:offset 0 #:parameters parameters))
                                     (lambda () (link-runtime-library main included #:data data #:valuesets terminology
                                                                      #:offset 0 #:parameters parameters))))])
    row))

(test-case "c. the QDM measures: every definition, every patient, from the reference's ELM and from the CQL"
  ;; as published: value sets and code systems named by bare OID
  (define published (qdm-rows values))
  (define published-bad (report-rows "QDM measures, the reference's ELM as published" published))
  (define unavailable
    (count (lambda (r) (and (eq? (car (fourth r)) 'error) (regexp-match? #rx"value set [0-9.]+ is not available" (cadr (fourth r)))))
           published-bad))
  (printf "      of those, ~a are the ELM route's \"value set <bare OID> is not available\"\n" unavailable)
  (check-true (>= (length published) 552) "fewer QDM definitions compared than the floor")
  (check-true (>= (- (length published) (length published-bad)) 118) "fewer QDM definitions the same, as published, than the floor")
  ;; adapted: the ids given their urn:oid: prefix
  (define rows (qdm-rows with-oid-urls))
  (define bad (report-rows "QDM measures, bare-OID ids given their urn:oid: prefix" rows))
  (check-true (>= (- (length rows) (length bad)) 518) "fewer QDM definitions the same than the floor")
  (check-true (<= (length bad) 34) "more QDM definitions differ than the ceiling")
  (check-equal? (count (lambda (r) (eq? (cause r) 'not-run)) bad) 0 "the interpreter does not run a node of the reference's ELM")
  (check-named! "QDM measures" bad
                (lambda (r)
                  (or (untranslated-statin? r)
                      ;; CMS903v0: the same records, read by QDM 5.5 (the ELM's uri) and by 5.6 (its version)
                      (and (eq? (cause r) 'same-as-printed) (regexp-match? #rx"^CMS903v0/" (first r)))))))

(printf "  elm-read-test: ~a s\n" (/ (round (/ (- (current-inexact-milliseconds) started) 100)) 10.0))
