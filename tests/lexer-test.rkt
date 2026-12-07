#lang racket/base

;;; lexer-test.rkt — the tokenizer in use (parser/lexer.rkt, written by hand) makes exactly the
;;; tokens of the published token rules (parser/lexer-rules.rkt, a br-parser-tools lexer of
;;; cql.g4's tokens).
;;;
;;; For every text below the two must give one answer: the same tokens — type, value, line,
;;; column, position, span — or the same error, word for word, at the same place. The texts
;;; (tests/grammar-corpus.rkt): every .cql file of the repository whole, every HL7 suite
;;; expression and output, every group of generated texts and mutants; the words that make the
;;; keywords of several words, every three of them with every kind of space between; EVERY
;;; string of up to four characters with one character of each kind the rules tell apart (32 of
;;; them: 1,082,400 strings), and of up to six over the nine a date, a time and a number turn on
;;; (597,870). And reading CQL, right or
;;; wrong, loads neither the published rules nor the lexer generator.

(require rackunit racket/runtime-path racket/list racket/string
         (prefix-in hand: (only-in "../parser/lexer.rkt" tokenize tok-type tok-val tok-line tok-column tok-position tok-span))
         (prefix-in rules: (only-in "../parser/lexer-rules.rkt" tokenize))
         (only-in brag/support srcloc-token? srcloc-token-token srcloc-token-srcloc token-struct-type
                  token-struct-val token-struct-skip?)
         (only-in fhir/diagnostic exn->diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic
                  diagnostic-lang diagnostic-phase diagnostic-severity diagnostic-message diagnostic-loc
                  loc-line loc-column loc-position loc-span)
         "grammar-corpus.rkt")

;; An Outcome is (listof (list type val line column position span)) | (list 'error parts)
;; error-outcome : diagnostic -> Outcome
(define (error-outcome d)
  (define l (diagnostic-loc d))
  (list 'error (diagnostic-lang d) (diagnostic-phase d) (diagnostic-severity d) (diagnostic-message d)
        (and l (list (loc-line l) (loc-column l) (loc-position l) (loc-span l)))))
;; by-hand : String -> Outcome
(define (by-hand s)
  (with-handlers ([exn:fail:diagnostic? (lambda (e) (error-outcome (exn:fail:diagnostic-diagnostic e)))])
    (for/list ([t (in-list (hand:tokenize s))])
      (list (hand:tok-type t) (hand:tok-val t) (hand:tok-line t) (hand:tok-column t) (hand:tok-position t) (hand:tok-span t)))))
;; by-rules : String -> Outcome   the published rules' tokens, the skipped ones (space, comments)
;; left out, a column as the hand tokenizer counts it (the rules' own: 0-based); an error as the
;; parse API reports a lexer's (fhir/diagnostic's exn->diagnostic)
(define (by-rules s)
  (with-handlers ([exn:fail? (lambda (e) (error-outcome (exn->diagnostic e 'cql)))])
    (define next (rules:tokenize (open-input-string s)))
    (let loop ()
      (define t (next))
      (cond
        [(void? t) '()]
        [else
         (define k (srcloc-token-token t))
         (define l (srcloc-token-srcloc t))
         (if (token-struct-skip? k)
             (loop)
             (cons (list (token-struct-type k) (token-struct-val k) (srcloc-line l) (srcloc-column l) (srcloc-position l) (srcloc-span l))
                   (loop)))]))))

;; A Tally counts the texts asked: those that are tokens throughout, those with an error, those
;; on which the two differ (the first few kept, to say)
(struct tally ([tokens #:mutable] [errors #:mutable] [differ #:mutable] [first #:mutable]))
(define (new-tally) (tally 0 0 0 '()))
;; ask! : Tally String -> Void
(define (ask! t s)
  (define a (by-hand s))
  (define b (by-rules s))
  (cond [(not (equal? a b))
         (set-tally-differ! t (add1 (tally-differ t)))
         (when (< (length (tally-first t)) 5) (set-tally-first! t (cons (list s a b) (tally-first t))))]
        [(and (pair? a) (eq? (car a) 'error)) (set-tally-errors! t (add1 (tally-errors t)))]
        [else (set-tally-tokens! t (add1 (tally-tokens t)))]))
;; same : String Tally -> Void   the check, and the line that says the numbers
(define (same name t)
  (printf "  ~a: ~a texts, ~a tokens throughout, ~a an error; the two differ on ~a\n"
          name (+ (tally-tokens t) (tally-errors t) (tally-differ t)) (tally-tokens t) (tally-errors t) (tally-differ t))
  (check-equal? (tally-differ t) 0 (format "~a: ~s" name (reverse (tally-first t)))))

;; for-each-string-over : (listof Char) Nat (String -> Void) -> Void   every string of 1 to n of them
(define (for-each-string-over chars n f)
  (let loop ([k 1] [strings (map string chars)])
    (for-each f strings)
    (when (< k n)
      (loop (add1 k) (for*/list ([s (in-list strings)] [c (in-list chars)]) (string-append s (string c)))))))

(test-case "the libraries, the suites, the generated texts and the mutants"
  (define t (new-tally))
  (for ([s (in-list library-texts)]) (ask! t s))
  (for ([s (in-list hl7-texts)]) (ask! t s))
  (for* ([g (in-list groups)] [s (in-list (group-texts g))]) (ask! t s))
  (same "libraries, suites, generated, mutants" t)
  (check-true (> (tally-tokens t) 80000)))

;; the words of the keywords of several words, with every kind of space between
(define compound-words '("or" "before" "after" "on" "such" "that" "less" "than" "more" "included" "in" "x" "or_"))
(define spaces '(" " "  " "\n" "\t" "" "/**/" "\r\n"))
(test-case "the keywords of several words"
  (define t (new-tally))
  (for* ([a (in-list compound-words)] [s1 (in-list spaces)] [b (in-list compound-words)] [s2 (in-list spaces)] [c (in-list compound-words)])
    (ask! t (string-append a s1 b s2 c)))
  (same "every three keyword words with space between" t))

;; one character of each kind the rules tell apart: space of four kinds; a letter, and T, Z, L
;; (a time, a zone, a Long); a digit; the marks that begin or end a longer token (`.` a fraction,
;; `-` `+` a zone or `->`, `:` a time, `/` `*` a comment, `!` `=` `<` `>` `~` the marks of two),
;; and `(` `,` for the marks of one character that nothing continues; the three quotes and the
;; backslash, `@`, `$`; and characters that are no token (`%`, a letter that is not ASCII's, a
;; form feed), and CQL 2.0's `#`. (`_` is read as a letter, and `;` `)` `[` `]` `{` `}` `|` `&` `^` as
;; `(` is: every string of up to three of all 42 is held to ANTLR's lexer by tests/antlr-test.rkt.)
(define characters
  (string->list " \n\r\taTZL1.@-+:'\"`\\/*$!=<>~(,%é\f#"))
;; … and the characters a date, a time, a Long and a decimal turn on
(define temporal-characters (string->list "@T1-:.Z+L"))
(test-case "every string of up to four characters, one character of each kind"
  (define t (new-tally))
  (for-each-string-over characters 4 (lambda (s) (ask! t s)))
  (same (format "every string of up to four of ~a characters" (length characters)) t)
  (check-equal? (+ (tally-tokens t) (tally-errors t) (tally-differ t))
                (for/sum ([n (in-range 1 5)]) (expt (length characters) n)))
  (check-true (> (tally-tokens t) 100000))
  (check-true (> (tally-errors t) 100000)))
(test-case "every string of up to six characters a date, a time or a number turns on"
  (define t (new-tally))
  (for-each-string-over temporal-characters 6 (lambda (s) (ask! t s)))
  (same (format "every string of up to six of ~a characters" (length temporal-characters)) t))

(test-case "places: tabs, line breaks of three kinds, comments, quoted text over lines, escapes"
  (define t (new-tally))
  (for ([s (in-list '("a\r\nb" "a\rb\nc" "\ta\t\tb" "'a\r\nb' c" "\"x\ny\" z" "/* a\r\n b */ c" "// a\r\nb" "a // b"
                      "'\\u0041\\n\\t\\'' `a\\`b` \"\\\"\"" "'abc\\'" "\"abc" "@2014-01-25T10:30:00.000+05:00x"
                      "@2014-01T @2014T10 @T1 @T12:3 @T12:30:4 1.x 1..2 2L3 3.L" "$this.x $index $totals $th" "a\f b"
                      "such that suchthat such\nthat or  before" "😀" "x\r\n\r\n  $y"
                      ;; CQL 2.0's `~in` and `~contains`, wherever the text begins with them
                      "~in ~inx ~ in ~contains ~containsX ~cont ~i !~in ~~in a~in~contains #a #"))])
    (ask! t s))
  (same "places" t))

(define-runtime-path parse-module "../parser/parse.rkt")
(define-runtime-path rules-module "../parser/lexer-rules.rkt")
(test-case "reading CQL, right or wrong, loads neither the published token rules nor a lexer generator"
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define parse-cql (dynamic-require parse-module 'parse-cql))
    (define parse-cql-expr (dynamic-require parse-module 'parse-cql-expr))
    (parse-cql "library L\ndefine X: [A] a where a.b in \"VS\" return a\n")
    (parse-cql "library L\ndefine X: (1 +\n")
    (for ([text (in-list '("1 + * 2" "5 mg" "1 + @@" "'abc" "a ; b"))]) (parse-cql-expr text))
    (check-false (module-declared? rules-module #f))
    (for ([m (in-list '(br-parser-tools/lex br-parser-tools/lex-sre brag/support))])
      (check-false (module-declared? m #f) (format "~a" m)))))
