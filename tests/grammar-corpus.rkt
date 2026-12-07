#lang racket/base

;;; grammar-corpus.rkt — the texts the parser and the tokenizer are held to, in one place.
;;;
;;; Three tests read them:
;;;   tests/descent-test.rkt   the parser in use (parser/descent.rkt) and the parser brag builds from
;;;                            the published grammar (parser/grammar.rkt);
;;;   tests/lexer-test.rkt     the tokenizer in use (parser/lexer.rkt, written by hand) and the
;;;                            published token rules (parser/lexer-rules.rkt);
;;;   tests/antlr-test.rkt     the tokenizer and the parser in use, and the lexer and parser ANTLR
;;;                            generates from the official cql.g4 (tests/vendor/grammar).
;;;
;;; The texts:
;;;   - every distinct definition chunk of every library the repository holds (the ELM, QI-Core,
;;;     QDM and eCQM corpora, libraries/, examples/, guide.md's ```cql blocks);
;;;   - every <expression> and <output> of the HL7 suites;
;;;   - generated text (seeded, so a failure repeats): expressions grown from the grammar's
;;;     productions, small libraries of every kind of definition, token soups that are mostly
;;;     not CQL, and a group for each form the grammar reads two ways or where cql.g4's two levels
;;;     (expression, expressionTerm) decide the reading;
;;;   - mutants: corpus definitions, suite expressions and generated expressions with one token
;;;     removed, doubled, swapped with its neighbour, or replaced by another;
;;;   - every sequence of up to two tokens, one token of each kind the lexer makes, every three
;;;     tokens of thirty kinds and every four of eleven, as an expression; every one token, and
;;;     every two and three of the words a definition begins with, as a library.

(require racket/list racket/file racket/string xml
         (only-in "../parser/parse.rkt" definition-chunks)
         (only-in "../parser/lexer.rkt" tokenize tok-type tok-val tok-position tok-span))

(provide library-texts corpus-chunks hl7-texts kind-texts groups group-label group-kind group-texts
         expression-prefix token-key chunk-text)

;; A Group is (group label kind texts): kind is how its texts are read — 'expression (the body of
;; a definition), 'library (a library, chunk by chunk as parse.rkt reads it), 'flat (a library
;; whose whole text is one chunk)
(struct group (label kind texts))
;; an expression is read as the body of this definition
(define expression-prefix "define __expr__: ")

;; one token of each kind the lexer makes
(define kind-texts
  '("X" "1" "2L" "'s'" "true" "@2020-01-01" "@2020-01-01T10:00:00Z" "@T10:00"
    "such that" "or less" "or more" "less than" "more than" "on or" "or on" "or before" "or after" "included in"
    "library" "version" "using" "called" "include" "public" "private" "parameter" "default"
    "codesystem" "valueset" "codesystems" "code" "concept" "from" "define" "context"
    "function" "returns" "external"
    "if" "then" "else" "case" "when" "end" "null" "not" "exists"
    "and" "or" "xor" "implies" "in" "contains" "is" "as" "cast" "convert" "to"
    "div" "mod" "union" "intersect" "except" "properly" "between" "difference" "duration"
    "before" "after" "same" "of" "meets" "overlaps" "starts" "ends" "includes"
    "during" "within" "start" "end" "width" "point" "per" "collapse" "expand" "singleton" "distinct" "flatten"
    "return" "where" "sort" "let" "aggregate" "starting" "all" "asc" "desc" "ascending" "descending"
    "minimum" "maximum" "predecessor" "successor"
    "with" "without" "by" "display" "occurs" "fluent" "Choice"
    "Interval" "List" "Tuple" "Code" "Concept"
    "year" "days" "date" "timezoneoffset" "$this"
    "bind" "conversion" "explicit" "extends" "identifier" "implicit" "key" "label" "ordered" "path" "primary"
    "related" "retrievable" "type" "timezone"
    "<=" ">=" "!=" "!~" "->" "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "^" "=" "<" ">" "~"
    "#" "~in" "~contains"))

;; token-key : tokens -> String   what a parse depends on: the types and values of the tokens
(define (token-key toks)
  (format "~s" (map (lambda (k) (cons (tok-type k) (tok-val k))) toks)))
;; chunk-text : String tokens -> String   the text of a chunk's tokens, as its library writes it
;; (a library's text here has `\n` line ends, so a position is an index)
(define (chunk-text s ch)
  (substring s (sub1 (tok-position (car ch))) (+ (sub1 (tok-position (last ch))) (tok-span (last ch)))))

;; ---- the libraries ------------------------------------------------------------------------------
(define cql-root (collection-path "cql"))
;; every .cql file of the repository (the vendored corpora, libraries/, examples/), a `#lang cql`
;; line left out and line ends as `\n`, and the guide's ```cql blocks
(define library-texts
  (append
   (for/list ([f (in-directory cql-root)]
              #:when (regexp-match? #rx"[.]cql$" (path->string f))
              #:unless (regexp-match? #rx"/compiled/" (path->string f)))
     (regexp-replace* #rx"\r\n?" (regexp-replace #rx"^#lang[^\n]*" (file->string f) "") "\n"))
   (regexp-match* #px"```cql\n(.*?)```" (file->string (build-path cql-root "guide.md")) #:match-select cadr)))
;; corpus-chunks : (listof (cons String tokens))   every distinct definition chunk: its text and
;; its tokens
(define corpus-chunks
  (let ([seen (make-hash)])
    (for*/list ([s (in-list library-texts)]
                [ch (in-list (definition-chunks s))]
                [key (in-value (token-key ch))]
                #:unless (hash-ref seen key #f))
      (hash-set! seen key #t)
      (cons (chunk-text s ch) ch))))

;; ---- the HL7 suites -----------------------------------------------------------------------------
;; every <expression> and <output> text, as the harness reads them
(define (elem-text e)
  (string-trim (apply string-append (for/list ([c (element-content e)] #:when (pcdata? c)) (pcdata-string c)))))
(define (suite-texts doc)
  (let loop ([x (document-element doc)])
    (cond [(and (element? x) (memq (element-name x) '(expression output))) (list (elem-text x))]
          [(element? x) (append-map loop (element-content x))]
          [else '()])))
(define suite-dir (build-path cql-root "tests" "vendor" "cql-tests"))
(define hl7-texts
  (remove-duplicates
   (append* (for/list ([f (in-list (directory-list suite-dir #:build? #t))] #:when (regexp-match? #rx"[.]xml$" (path->string f)))
              (suite-texts (call-with-input-file f read-xml))))))

;; ---- generated ----------------------------------------------------------------------------------
;; grown from the grammar: a pseudo-random generator with a fixed seed, so a failure repeats
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng]) (random-seed 20261114))
(define (pick xs) (list-ref xs (random (length xs) rng)))
(define (chance n) (< (random 100 rng) n))
(define (some n gen) (string-join (for/list ([_ (in-range n)]) (gen)) ", "))

(define names '("X" "Y" "\"Quoted Name\"" "code" "concept" "Lib.\"Def\"" "P" "E" "$this" "in" "is"))
(define literals
  '("1" "0.50" "42L" "'text'" "true" "false" "null" "@2014-01-25" "@2014-01-25T14:30:00.0Z" "@T12:00"
    "5 'mg'" "3 days" "1 year" "1 'cm':2 'cm'" "2 years"))
(define types '("Integer" "System.Decimal" "FHIR.Quantity" "List<Integer>" "Interval<DateTime>"
                "Tuple { a Integer, b List<String> }" "Choice<Integer, String>" "Code" "Concept" "code"))
(define binary-ops '("implies" "or" "xor" "and" "in" "contains" "=" "!=" "~" "!~" "<=" ">=" "<" ">"
                     "union" "intersect" "except" "+" "-" "&" "*" "/" "div" "mod" "^"))
(define timing-phrases
  '("before" "after" "on or before" "on or after" "before or on" "after or on" "same as" "same day as"
    "same month or before" "same year or after" "during" "during day of" "properly during" "included in"
    "properly included in month of" "includes" "properly includes" "includes start" "meets" "meets before"
    "meets after day of" "overlaps" "overlaps before" "overlaps after year of" "starts" "ends" "starts day of"
    "in day of" "contains month of" "within 3 days of" "properly within 1 year of end" "3 days or less before"
    "1 year or more after" "less than 2 hours before" "more than 1 day after start" "starts before"
    "ends after or on" "starts same day as" "occurs during" "starts 3 days or less on or after day of"
    "ends 1 hour or less before start" "starts 1 day before" "ends 2 days after" "occurs 1 day before"
    "starts within 3 days of" "ends properly during" "before start" "after end" "starts before start of"))
(define retrieves
  '("[Encounter]" "[\"Encounter\": \"VS\"]" "[Condition: code in \"VS\"]" "[Observation: code ~ \"C\"]"
    "[Observation: value.coding = \"C\"]" "[P -> Encounter]" "[X.y -> Observation: \"VS\"]" "[Code]"))
(define aliases '("a" "b" "E" "x" "y" "a" "b" "E" "x" "code" "in"))      ; the last two are no aliases

(define (gen-source depth)
  (format "~a ~a" (pick (list (pick retrieves) (format "(~a)" (gen-expr (sub1 depth))) (pick names) "A.b.c")) (pick aliases)))
(define (gen-tail depth)
  (define (sub) (gen-expr (sub1 depth)))
  (define (let-item) (format "~a: ~a" (pick '("l" "m")) (sub)))
  (define (sort-item) (format "~a~a" (gen-unary (sub1 depth)) (pick '("" " asc" " desc"))))
  (define clauses
    (list (and (chance 25) (format "let ~a" (some (add1 (random 2 rng)) let-item)))
          (and (chance 30) (format "~a ~a such that ~a" (pick '("with" "without")) (gen-source (sub1 depth)) (sub)))
          (and (chance 50) (format "where ~a" (sub)))
          (and (chance 40)
               (if (chance 70)
                   (format "return ~a~a" (pick '("" "all " "distinct ")) (sub))
                   (format "aggregate ~aR~a: ~a" (pick '("" "distinct " "all "))
                           (if (chance 50) (format " starting ~a" (sub)) "") (sub))))
          (and (chance 30)
               (if (chance 30)
                   (format "sort ~a" (pick '("asc" "desc" "ascending" "descending")))
                   (format "sort by ~a" (some (add1 (random 2 rng)) sort-item))))))
  (string-join (filter values clauses) " "))
(define (gen-unary depth)
  (cond
    [(or (<= depth 0) (chance 30)) (if (chance 50) (pick literals) (pick names))]
    [else
     (case (random 12 rng)
       [(0) (format "~a.~a" (gen-unary (sub1 depth)) (pick '("value" "start" "end" "code" "display" "contains" "where(true)" "f()" "g(1, 2)")))]
       [(1) (format "~a[~a]" (gen-unary (sub1 depth)) (gen-expr (sub1 depth)))]
       [(2) (format "(~a)" (gen-expr (sub1 depth)))]
       [(3) (format "~a(~a)" (pick '("F" "Count" "Lib.F" "code")) (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))]
       [(4) (format "~a ~a" (pick '("not" "exists" "-" "+" "distinct" "flatten" "collapse" "expand" "start of" "end of"
                                    "width of" "point from" "singleton from" "predecessor of" "successor of" "year from"
                                    "duration in days of" "date from"))
                    (gen-unary (sub1 depth)))]
       [(5) (pick retrieves)]
       [(6) (format "Interval~a~a, ~a~a" (pick '("[" "(")) (gen-expr (sub1 depth)) (gen-expr (sub1 depth)) (pick '("]" ")")))]
       [(7) (pick (list (format "{ ~a }" (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))
                        (format "List<Integer> { ~a }" (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))
                        (format "Tuple { a: ~a, start: ~a }" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))
                        (format "{ a: ~a }" (gen-expr (sub1 depth))) "{ : }" "{}"
                        (format "System.Quantity { value: ~a, unit: 'mg' }" (gen-expr (sub1 depth)))
                        (format "Code { code: ~a }" (gen-expr (sub1 depth))) "Concept { }"
                        "Code '1' from \"CS\" display 'd'" "Code '1' from \"CS\"" "Code '1' from L.\"CS\""
                        "Concept { Code '1' from \"CS\", Code '2' from L.\"CS\" display 'x' } display 'c'"
                        (format "~a ~a" (pick '("minimum" "maximum")) (pick types))))]
       [(8) (format "~a ~a and ~a" (pick '("duration in days between" "difference in months between" "days between" "X between"))
                    (gen-unary (sub1 depth)) (gen-unary (sub1 depth)))]
       [(9) (format "~a ~a ~a" (pick '("cast" "convert")) (gen-unary (sub1 depth)) (pick (list (format "as ~a" (pick types)) (format "to ~a" (pick types)) "to 'mg'" "to days")))]
       [(10) (format "case ~a~a else ~a end" (if (chance 40) (format "~a " (gen-expr (sub1 depth))) "")
                     (string-join (for/list ([_ (in-range (add1 (random 2 rng)))]) (format "when ~a then ~a" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))) " ")
                     (gen-expr (sub1 depth)))]
       [else (gen-source depth)])]))
(define (gen-expr depth)
  (cond
    [(or (<= depth 0) (chance 20)) (gen-unary depth)]
    [else
     (case (random 9 rng)
       [(0 1 2) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick binary-ops) (gen-expr (sub1 depth)))]
       [(3) (format "~a ~a ~a" (gen-unary (sub1 depth)) (pick timing-phrases) (gen-unary (sub1 depth)))]
       [(4) (format "~a ~a" (gen-unary (sub1 depth))
                    (pick (list (format "is ~a" (pick types)) (format "as ~a" (pick types)) "is null" "is not null" "is true" "is not false")))]
       [(5) (format "if ~a then ~a else ~a" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))]
       [(6 7) (format "~a ~a" (gen-source depth) (gen-tail depth))]
       [else (format "from ~a ~a" (some (add1 (random 2 rng)) (lambda () (gen-source (sub1 depth)))) (gen-tail depth))])]))

(define generated-expressions (append (for/list ([_ (in-range 2750)]) (gen-expr 3)) (for/list ([_ (in-range 250)]) (gen-expr 4))))

;; libraries: a header and definitions of every kind, in any order
(define (gen-definition)
  (case (random 10 rng)
    [(0) (format "using ~a~a" (pick '("FHIR" "QDM" "Lib.Model")) (pick '("" " version '4.0.1'" " version '1' called M")))]
    [(1) (format "include ~a~a" (pick '("FHIRHelpers" "Lib.Common")) (pick '("" " version '4.0.1'" " called H" " version '1' called C")))]
    [(2) (format "~aparameter ~a~a~a" (pick '("" "private " "public ")) (pick '("P" "\"Measurement Period\""))
                 (pick '("" " Integer" " Interval<DateTime>" " List<Tuple { a Integer }>" " code"))
                 (if (chance 50) (format " default ~a" (gen-expr 2)) ""))]
    [(3) (format "~acodesystem \"CS\": 'http://cs'~a" (pick '("" "private ")) (pick '("" " version '1'")))]
    [(4) (format "valueset \"VS\": 'urn:oid:1'~a~a" (pick '("" " version '2'")) (pick '("" " codesystems { \"CS\", L.\"CS2\" }")))]
    [(5) (format "code \"C\": '123' from ~a~a" (pick '("\"CS\"" "L.\"CS\"")) (pick '("" " display 'c'")))]
    [(6) (format "concept \"K\": { \"C\", L.\"D\" }~a" (pick '("" " display 'k'")))]
    [(7) (format "context ~a" (pick '("Patient" "Unfiltered" "FHIR.Patient")))]
    [(8) (format "define ~a~a(~a)~a: ~a" (pick '("function " "fluent function " "private function " "public fluent function "))
                 (pick '("F" "\"Fn\"" "version" "start"))
                 (pick '("" "a Integer" "a Integer, b List<FHIR.Observation>" "code code"))
                 (pick '("" " returns Boolean" " returns Interval<Date>"))
                 (if (chance 20) "external" (gen-expr 3)))]
    [else (format "define ~a~a: ~a" (pick '("" "private " "public ")) (pick '("X" "\"A Def\"" "code")) (gen-expr 3))]))
;; one in ten definitions is indented: it is then read with the one before it, in one chunk
(define (gen-library)
  (string-append (if (chance 50) "library L version '1.0'\n" "")
                 (string-join (for/list ([_ (in-range (add1 (random 4 rng)))])
                                (string-append (if (chance 10) "  " "") (gen-definition)))
                              "\n")))
(define generated-libraries (remove-duplicates (for/list ([_ (in-range 600)]) (gen-library))))

;; a token soup: the pieces of CQL, in no particular order
(define pieces (append binary-ops names literals
                       '("." "(" ")" "[" "]" "," ":" "{" "}" "->" "is" "as" "null" "not" "exists" "if" "then"
                         "else" "case" "when" "end" "where" "return" "sort" "by" "let" "with" "such that" "from"
                         "start" "of" "day" "days" "before" "after" "on" "or" "same" "starts" "ends" "between"
                         "Interval" "List" "Tuple" "Code" "Concept" "distinct" "flatten" "3" "or less" "within"
                         "properly" "during" "included" "includes" "a" "E" "[Encounter]" "convert" "cast" "to")))
(define soups
  (remove-duplicates (for/list ([_ (in-range 3000)])
                       (string-join (for/list ([_ (in-range (add1 (random 8 rng)))]) (pick pieces)) " "))))
(define kind-soups
  (remove-duplicates (for/list ([_ (in-range 2000)])
                       (string-join (for/list ([_ (in-range (+ 3 (random 4 rng)))]) (pick kind-texts)) " "))))

;; ---- a group for each form ------------------------------------------------------------------------
;; `pattern` picks one of each (a b …) in order and joins them
;; reads two ways; `pattern` picks one of each (a b …) in order and joins them
(define (pattern . parts) (string-join (filter (lambda (s) (not (string=? s ""))) (map (lambda (p) (if (list? p) (pick p) p)) parts)) " "))
(define operand '("X" "(X)" "[A]" "X.y" "f(x)" "1" "'s'" "{ 1 }" "in" "X x"))
(define clause-tails
  '("return 1" "sort asc" "sort by z" "where p" "let m: 1" "with D d such that t" "aggregate g: 1"
    "return 1 sort asc" "where p return 1" "where p sort asc" "where p return 1 sort asc" "let m: 1 where p"
    "let m: 1 return 1" "with D d such that t where p" "let m: 1 with D d such that t" "where p where q"
    "return 1 return 2" "sort asc sort asc" "where p return 1 return 2" "return 1 where p" "sort asc return 1"
    "let m: 1 let n: 2" "return C c return 1" "where C c sort asc" "return C c return 1 sort asc"
    "where C c return 1 return 2 return 3" "let n: C c where p where q" ""))
(define outer-clauses '("where" "return" "let l:" "with C c such that" "aggregate r:" "where 1 +" "return exists"
                        "where not" "where X between Y and" "return start of" "where if x then y else" "return distinct"
                        "where x in" "sort by" "aggregate r starting"))
(define (form label n gen) (group label 'expression (remove-duplicates (for/list ([_ (in-range n)]) (gen)))))
(define term-tails '("" "" "" "+ 1" "* 2" "^ 2" ".x" ".f()" "[0]" "& 's'"))
(define expr-tails '("" "" "" "is null" "is not true" "as T" "is A.b" "between 1 and 2" "union C" "> 1" "= 2" "in C" "and D"
                     "or E" "implies F" "during G" "same day as G" "in day of G" "| H" "properly between 1 and 9"))
(define form-groups
  (list
   ;; a clause after a query at the end of an enclosing query's clause
   (form "a clause after a nested query" 500
         (lambda () (pattern '("A a" "from A a" "from A a, Z z" "(A a") outer-clauses '("B b" "from B b" "[B] b" "(B) b" "B.x b") clause-tails
                             '("" "" "" ")" "+ 1" "and 2"))))
   ;; a comma after a let item, a sort item, a source, inside brackets
   (form "a comma that a clause or the brackets could take" 600
         (lambda () (pattern '("{" "{ k:" "{ 1," "F(" "Interval[" "{ k: 1, j:" "Tuple { k:" "List {" "")
                             '("X x let m: 1" "X x sort by a" "from X x" "X x where Y y let m: 1" "X x return Y y sort by a"
                               "X x let m: Y y sort by a" "X x let m: from Y y" "X x return from Y y" "X x sort by a asc" "X x" "[A] a")
                             '("," ", n:" "") '("b" "2" "Y y" "b + 1" "Z z where p" "Z z return 1" "b asc" "W w" "")
                             '("," ", o:" "") '("c" "3" "V v" "c + 1" "V v sort by d, e" "")
                             '("where p" "return 1" "sort asc" "" "" "") '("}" ")" "]" "" ", 9 }" ", q: 9 }"))))
   ;; `return distinct`, distinct/flatten/expand/collapse/if and what follows them
   (form "distinct, flatten, expand, collapse, if" 500
         (lambda () (pattern '("" "X x return" "X x return all" "exists" "{" "1 +" "start of" "distinct" "not" "- " "X between" "cast")
                             '("distinct" "flatten" "collapse" "expand" "if a then b else" "collapse collapse" "expand Y per day collapse")
                             '("X x" "(xs) x" "[A] a" "A.b c" "X" "from X x" "not X x" "X x where p" "if a then b else c" "X is null" "[A]"
                               "X x sort asc" "X x sort by a" "cast X as T" "1 + 2")
                             '("" "" "per day" "per 2 days" "per Y" "per day from Y" "per hour per minute")
                             term-tails expr-tails '("" "" "}" "and 2 and 3" "as T"))))
   ;; `starts`/`ends` before a quantity; `start`/`end` after a phrase
   (form "starts and ends before a quantity, start and end after a phrase" 400
         (lambda () (pattern '("A" "A.b" "(A)") '("starts" "ends" "occurs" "starts properly" "") '("1" "3 days" "1 'h'" "2 hours or less" "less than 1 day" "day of" "")
                             '("before" "after" "on or before" "after or on" "+ 2" "" "of" "within 2 days of" "during" "same day as" "includes" "same or before")
                             '("" "start" "end" "start of" "end of" "day of" "day of start") '("B" "B b" "" "(B)" "start" "end E")
                             '("" "" "before C" "and D" "+ 1"))))
   ;; cql.g4's two levels: what stands over an expressionTerm, and what is no term
   (form "between, duration and difference between" 500
         (lambda () (pattern '("" "" "" "1 +" "cast" "X x sort by" "start of" "-" "X between" "convert" "X union" "X >" "exists" "(" "X x where" "not"
                               "X properly between" "X is null between")
                             '("duration in days between" "difference in months between" "days between" "" "duration in days of" "difference in hours of")
                             '("A" "A + 1" "A.b" "- A" "A a" "if a then b else c" "if a then b else c and d" "distinct A") '("and" "and" "and" "")
                             '("B" "B.c" "- B" "B b" "(B + 1)" "f(B)" "if x then y else z" "[B]")
                             term-tails expr-tails '("" "" "as T" "to T" "and Z" "+ 1" "asc"))))
   (form "is, as, cast, convert, not, exists" 500
         (lambda () (pattern '("" "" "not" "exists" "not exists" "cast" "convert" "1 +" "- " "A =" "A union" "A and" "start of" "X x where" "{")
                             '("X" "1 + 2" "X.y" "[A]" "X x" "(X)" "cast X as T" "minimum T" "f(x)" "X x sort asc")
                             '("" "is null" "is not null" "is true" "as T" "is A.B" "as List<T>" "is null is false" "as T as U")
                             term-tails expr-tails '("" "" "as T" "to T" "to days" "to 'mg'" "}" "as T as U"))))
   ;; a term's type or code system with a dot after; selectors
   (form "minimum, maximum, Code … from, selectors, with a dot after" 400
         (lambda () (pattern '("" "1 +" "exists" "{" "convert X to") '("minimum" "maximum" "Code '1' from" "Concept { Code '1' from" "" "Tuple" "List" "List<T>")
                             '("A" "A.B" "A.B.c" "List<A.b>" "Code" "System.Decimal" "A display 'x'" "A.B display 'x'" "date" "A.code" "A.start" "start.A"
                               "{ }" "{ : }" "{ a: 1 }" "{ 1 }" "A { a: 1 }" "A.B { : }" "Code { }")
                             '("" "" ".y" "[1]" ".f(1)" "+ 1" "is T" "}" "} display 'c'" "}.x" "} [1]" ", Code '2' from B }" "(1)" ".f()"))))
   ;; keywords that are names, and that are not
   (form "keywords as names" 600
         (lambda () (pattern '("" "" "1 +" "X." "X.y." "exists" "[" "from" "{" "A union" "start of" "A before" "A starts" "sort by")
                             '("start" "end" "code" "concept" "contains" "date" "time" "version" "display" "where" "union" "div" "starts" "includes"
                               "in" "is" "as" "all" "exists" "day" "days" "from" "not" "null" "true" "Code" "sort" "distinct" "minimum" "or before" "included in"
                               "$this" "$index" "timezoneoffset" "X")
                             '("" "" "()" "(1)" ".x" "x" "of X" "from X" ": 1" "{ a: 1 }" "+ 1" "in X" "is null" "-> T]" ": \"VS\"]" "]" "x where p" ", 2 }")
                             '("" "" "+ 2" ".f()" "= 2"))))
   ;; retrieves: a path and a comparator, or an expression
   (form "retrieve filters" 300
         (lambda () (pattern "[" '("" "P ->" "X.y ->" "start ->") '("T" "A.B" "Code" "A.date") '("" ":")
                             '("" "a" "a.b" "a[1]" "a['x'].b" "(a)" "f(a)" "start" "\"VS\"") '("" "in" "=" "~" "!=" "in day of" "is")
                             '("" "\"VS\"" "b" "b in c" "b and c" "day of X" "X x" "b = c" "1 + 2") "]" '("" "" "x" ".y" "+ 1" "union [B]" "is null"))))
   ;; queries that end in a direction or a sort item; several sources
   (form "queries that end in a sort; several sources" 400
         (lambda () (pattern '("" "" "exists" "1 +" "not" "{" "A union" "distinct") '("X x" "from X x" "X x, Y y" "from X x, Y y" "[A] a, (B) b" "X x where p")
                             '("" "sort asc" "sort by a" "sort by a desc" "sort by a, b" "sort by a + 1" "sort by if c then d else e" "sort by distinct q"
                               "sort by a asc, b" "return r" "sort by start of p desc")
                             term-tails expr-tails '("" "" "}" ", Z z" ", 2 }"))))
   ;; CQL 2.0: the words it makes keywords, where a name stands and where only an identifier does;
   ;; its trial-use forms; empty braces; CQL 1.3's `timezone`
   (form "CQL 2.0's keywords as names, its trial-use forms, 1.3's timezone" 600
         (lambda () (pattern '("" "" "1 +" "X." "X.y." "exists" "{" "[A:" "[A ->" "from X" "X x where" "sort by" "Tuple {" "A union" "1 as")
                             '("type" "identifier" "path" "label" "key" "primary" "related" "retrievable" "bind" "conversion"
                               "implicit" "explicit" "extends" "ordered" "timezone" "X")
                             '("" "" "()" "(1)" ".x" "x" ": 1" "Integer }" "in \"VS\"]" "]" "from X" "+ 1" "x where p" ", 2 }" "-> T]")
                             '("" "" "+ 2" ".f()" "= 2"))))
   (form "CQL 2.0's trial-use expressions and empty braces" 300
         (lambda () (pattern '("" "" "1 +" "exists" "(" "X x where")
                             '("A union all B" "A intersect all ordered B" "A except all B" "A | all B" "A union all" "A ~in B"
                               "A ~contains B" "A ~in day of B" "%x" "%'s'" "% type" "Concept { }" "Concept { } display 'c'"
                               "Concept { }.codes" "X as Tuple { }" "List<Tuple { }> { }" "Tuple { }" "timezone from X"
                               "timezone from X + 1" "Concept { Code '1' from \"CS\" }" "A ~ B" "A~in B")
                             '("" "" ")" "+ 1" "is null" "and C" "}"))))))

;; CQL 2.0's definitions that this parser does not read, and its forms that it does, as libraries
(define definitions-2.0
  '("#name" "#name: 'text'" "#a #b: 'c' library L" "library L\n#a" "#" "# 1"
    "define context Patient of type FHIR.Patient with key { id }" "define context X" "define context"
    "define type T { a Integer }" "define private type T extends A label X identifier 'i' retrievable primary code path code related to Patient by { subject }"
    "define public type A.B" "define implicit conversion from A to B using F" "define explicit conversion from A to B using L.F"
    "define implicit" "include L version '1' called C bind { a: 1 }" "include L bind { }" "include L bind"
    "concept \"K\": { }" "concept \"K\": { } display 'k'" "concept \"K\": { \"C\" }" "using Lib.Model version '1' called M" "using A.B.C"
    "using FHIR called F" "using FHIR version '4.0.1'" "define type: 1" "define identifier: 1" "parameter type Integer"
    "parameter P type" "codesystem label: 'x'" "define function type(a Integer): 1" "define function f(type Integer): type"
    "define function ordered(): 1" "define function f(ordered Integer): 1" "context type" "define \"A\": X.type.path.label"
    "define X: [Coverage: type in \"Payer\"] Payer return { code: Payer.type, key: 1 }" "library type version '1'"
    "include L called type" "define X: X type" "define X: X x let type: 1 return type" "define timezone: 1"
    "define X: timezone from Y" "define function timezone(): 1" "define X: Y.timezone"))

;; ---- mutants ------------------------------------------------------------------------------------
;; texts that are CQL, each with one token removed, doubled, swapped with its neighbour or
;; replaced by a token of another kind
;; token-texts : String tokens -> (listof String)   each token as the text writes it
(define (token-texts text toks)
  (for/list ([t (in-list toks)])
    (substring text (sub1 (tok-position t)) (+ (sub1 (tok-position t)) (tok-span t)))))
;; mutant : (listof String) -> String
(define (mutant words)
  (define n (length words))
  (define i (random n rng))
  (string-join
   (case (random 4 rng)
     [(0) (append (take words i) (drop words (add1 i)))]
     [(1) (append (take words (add1 i)) (drop words i))]
     [(2) (if (< (add1 i) n)
              (append (take words i) (list (list-ref words (add1 i)) (list-ref words i)) (drop words (+ i 2)))
              (append (take words i) (list (pick kind-texts))))]
     [else (append (take words i) (list (pick kind-texts)) (drop words (add1 i)))])
   " "))
;; of the corpus: the definitions of up to 60 tokens, one in six of them
(define library-mutants
  (for*/list ([s (in-list library-texts)]
              [ch (in-list (definition-chunks s))]
              #:when (and (<= 4 (length ch) 60) (zero? (random 6 rng))))
    (mutant (token-texts s ch))))
;; of the suites' expressions (one in two) and of the generated ones (one in three)
(define expression-mutants
  (for*/list ([s (in-list (append (filter (lambda (_) (chance 50)) hl7-texts) (filter (lambda (_) (chance 33)) generated-expressions)))]
              [toks (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (tokenize s)))]
              #:when (and toks (pair? toks)))
    (mutant (token-texts s toks))))

;; ---- every short sequence -----------------------------------------------------------------------
(define (sequences kinds n)
  (if (zero? n) '(()) (for*/list ([k (in-list kinds)] [rest (in-list (sequences kinds (sub1 n)))]) (cons k rest))))
(define thirty '("X" "1" "'s'" "(" ")" "[" "]" "{" "}" "," ":" "." "+" "in" "is" "as" "code" "distinct" "from" "return"
                 "where" "sort" "start" "of" "between" "and" "Code" "starts" "before" "->"))
(define eleven '("X" "1" "(" ")" "," ":" "." "{" "in" "distinct" "return"))
(define definition-words
  '("library" "using" "include" "public" "private" "parameter" "codesystem" "valueset" "code" "concept" "context" "define"
    "X" "'s'" ":" "." "version" "called" "default" "function" "fluent" "from" "display" "{" "}" "(" ")" "1" "codesystems" "external"))

;; ---- the groups, in the order they are held ---------------------------------------------------------
(define groups
  (append
   (list (group "HL7 suite expressions and outputs" 'expression hl7-texts)
         (group "generated expressions" 'expression (remove-duplicates generated-expressions))
         (group "generated libraries, by chunk" 'library generated-libraries)
         (group "token soups" 'expression soups)
         (group "soups of every kind of token" 'expression kind-soups))
   form-groups
   (list (group "mutants of definitions" 'library library-mutants)
         (group "mutants of expressions" 'expression expression-mutants)
         (group (format "every sequence of up to two tokens of ~a kinds, as an expression" (length kind-texts)) 'expression
                (append kind-texts (for*/list ([a (in-list kind-texts)] [b (in-list kind-texts)]) (string-append a " " b))))
         (group (format "every three tokens of ~a kinds, as an expression" (length thirty)) 'expression
                (map (lambda (ws) (string-join ws " ")) (sequences thirty 3)))
         (group (format "every four tokens of ~a kinds, as an expression" (length eleven)) 'expression
                (map (lambda (ws) (string-join ws " ")) (sequences eleven 4)))
         (group "CQL 2.0's definitions, as a library" 'flat definitions-2.0)
         (group "every one token, and every two and three definition words, as a library" 'flat
                (append kind-texts
                        (for*/list ([a (in-list definition-words)] [b (in-list definition-words)]
                                    [text (in-list (cons (string-append a " " b)
                                                         (if (member a '("define" "parameter" "code" "using" "context" "library" "public"))
                                                             (for/list ([c (in-list definition-words)]) (string-append a " " b " " c))
                                                             '())))])
                          text))))))
