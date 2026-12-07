#lang racket/base

;;; lexer.rkt — THE TOKENIZER of CQL: text -> tokens, written by hand.
;;;
;;; The tokens are the ones cql.g4 makes — the grammar HL7 posts with the specification, CQL 2.0.0
;;; (tests/vendor/grammar, with the fhirpath.g4 it imports): its keywords, `bind` `conversion`
;;; `explicit` `extends` `identifier` `implicit` `key` `label` `ordered` `path` `primary` `related`
;;; `retrievable` `type` among them, and its marks `#`, `~in`, `~contains`.
;;; They are published twice: by those grammar files, and as a br-parser-tools lexer
;;; (lexer-rules.rkt). Neither is what runs: this module is. It scans the string itself, a
;;; character at a time, and cuts a token with one `substring`. tests/lexer-test.rkt holds it to
;;; lexer-rules.rkt (the same tokens, or the same error, for every text there); tests/antlr-test.rkt
;;; holds it to the lexer ANTLR generates from the official grammar.
;;;
;;; A Token is (tok type val line column position span):
;;;   type     : a symbol — IDENTIFIER NUMBER LONGNUMBER STRING BOOL DATE DATETIME TIME, or the
;;;              text of a keyword or mark (`define`, `<=`, `|such that|`)
;;;   val      : what the tree holds — an IDENTIFIER's symbol (plain, "quoted" or `delimited`,
;;;              escapes read), a NUMBER's lexeme, a STRING's text, a Boolean, a literal struct of
;;;              ast.rkt (date-lit datetime-lit time-lit long-lit), a keyword's or mark's own text
;;;   line     : from 1; a line ends at `\n`, `\r` or `\r\n`
;;;   column   : from 0; a tab moves to the next multiple of 8
;;;   position : from 1, counted in characters, `\r\n` as one (as a port that counts lines does)
;;;   span     : its length in positions
;;; Space and comments are no tokens here (the published rules make skipped tokens of them).
;;;
;;; As in the official lexer: the longest token wins, and of two of one length the keyword; a
;;; keyword of several words is written with one blank and matches wherever the text begins with
;;; it (`or beforehand` is `or before` and `hand`); letters and digits are ASCII's; a comment
;;; `/* … */` ends at its first `*/`, and one that does not end is a `/` and a `*`.
;;;
;;; Where these tokens are NOT the official lexer's (tests/antlr-test.rkt counts each):
;;;   - `timezone` is a keyword here: CQL 1.3's `timezone from X`, which a published library
;;;     (FHIRHelpers' ToDate) writes and which the reference translator's grammar keeps "for 1.3
;;;     compatibility"; neither posted grammar has it (a name there);
;;;   - `%` is no token here (FHIRPath's external constants, and from 2.0 a term of CQL itself,
;;;     `%name`, which this parser does not read);
;;;   - `;` is a token here, of a kind no rule reads, so that the parser can say where it stands;
;;;     the official lexer has no rule for it;
;;;   - a string or quoted identifier whose only closing quote is an escaped one (`'abc\'`) is no
;;;     token here; the official rule falls back to reading the backslash as a character.
;;;
;;; Text that is no token raises a lex diagnostic at the character where it starts, quoting the
;;; characters the published rules read before they gave up: "unrecognized text `"@@"`".

(require racket/contract racket/string
         (only-in fhir/diagnostic diagnostic loc raise-diagnostic)
         (only-in "ast.rkt" date-lit datetime-lit time-lit long-lit))

(provide (struct-out tok)
         (contract-out
          ;; tokenize : String -> (listof Token)   raises exn:fail:diagnostic at text that is no token
          [tokenize (-> string? list?)]
          ;; unescape : String -> String   a string's or quoted identifier's text, its escapes read
          [unescape (-> string? string?)]))

(struct tok (type val line column position span) #:transparent)

;; ---- the words and marks that are tokens of their own -------------------------------------------
;; keywords : String -> Symbol|#f   a word that is a keyword: its token type
(define keywords
  (for/hash ([w (in-list
                 '("library" "version" "using" "called" "include" "public" "private" "parameter" "default"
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
                   "year" "month" "week" "day" "hour" "minute" "second" "millisecond"
                   "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"
                   "date" "time" "timezone" "timezoneoffset"
                   ;; the words CQL 2.0 makes keywords (its trial-use forms; each but `ordered` is
                   ;; also a name wherever cql.g4's keywordIdentifier stands)
                   "bind" "conversion" "explicit" "extends" "identifier" "implicit" "key" "label"
                   "ordered" "path" "primary" "related" "retrievable" "type"))])
    (values w (string->symbol w))))
;; the keywords of several words, by their first word
(define compounds
  (hash "such" '("such that")
        "or" '("or before" "or after" "or more" "or less" "or on")
        "less" '("less than")
        "more" '("more than")
        "on" '("on or")
        "included" '("included in")))
(define compound-types
  (for*/hash ([ws (in-hash-values compounds)] [w (in-list ws)]) (values w (string->symbol w))))
;; the marks of two characters, and of one
(define (two-mark a b)
  (case a
    [(#\<) (and (eqv? b #\=) '<=)]
    [(#\>) (and (eqv? b #\=) '>=)]
    [(#\!) (case b [(#\=) '!=] [(#\~) '!~] [else #f])]
    [(#\-) (and (eqv? b #\>) '->)]
    [else #f]))
(define (one-mark a)
  (case a
    [(#\.) '|.|] [(#\[) '|[|] [(#\]) '|]|] [(#\() '|(|] [(#\)) '|)|] [(#\,) '|,|] [(#\;) '|;|] [(#\:) ':]
    [(#\{) '|{|] [(#\}) '|}|] [(#\|) '\|] [(#\&) '&] [(#\+) '+] [(#\-) '-] [(#\*) '*] [(#\/) '/] [(#\^) '^]
    [(#\=) '=] [(#\<) '<] [(#\>) '>] [(#\~) '~] [(#\#) '|#|]
    [else #f]))
(define mark-texts
  (for/hasheq ([s (in-list '("<=" ">=" "!=" "!~" "->" "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "^" "=" "<" ">" "~" "#"
                             "~in" "~contains"))])
    (values (string->symbol s) s)))

(define (digit? c) (and (char? c) (char<=? #\0 c #\9)))
(define (letter? c) (and (char? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (eqv? c #\_))))
(define (word-char? c) (or (letter? c) (digit? c)))
(define (hex? c) (and (char? c) (or (digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F))))

;; unescape : String -> String   \n \t \r \f, \uXXXX, and any other escaped character as itself
(define (unescape s)
  (if (not (for/or ([c (in-string s)]) (eqv? c #\\)))
      s
      (regexp-replace* #px"\\\\(u[0-9a-fA-F]{4}|.)" s
        (lambda (_ g)
          (cond
            [(and (char=? (string-ref g 0) #\u) (> (string-length g) 1))
             (string (integer->char (string->number (substring g 1) 16)))]
            [else (case g [("n") "\n"] [("t") "\t"] [("r") "\r"] [("f") "\f"] [else g])])))))

;; ---- the tokenizer ------------------------------------------------------------------------------
(define (tokenize text)
  (define n (string-length text))
  (define (at i) (and (< i n) (string-ref text i)))
  ;; where the scan is: line, column and position of the character at index `mark`
  (define line 1) (define column 0) (define position 1) (define mark 0)
  ;; move! : Index -> Void   the place of index j, counted on from the mark (the characters
  ;; between may hold line ends and tabs)
  (define (move! j)
    (let loop ([i mark])
      (when (< i j)
        (define c (string-ref text i))
        (cond [(eqv? c #\newline)
               (unless (and (> i 0) (eqv? (string-ref text (sub1 i)) #\return))
                 (set! line (add1 line)) (set! position (add1 position)))
               (set! column 0)]
              [(eqv? c #\return) (set! line (add1 line)) (set! column 0) (set! position (add1 position))]
              [(eqv? c #\tab) (set! column (+ (- column (remainder column 8)) 8)) (set! position (add1 position))]
              [else (set! column (add1 column)) (set! position (add1 position))])
        (loop (add1 i))))
    (set! mark j))
  ;; plain! : Index -> Void   the same, for characters that are neither line ends nor tabs
  (define (plain! j)
    (define d (- j mark))
    (set! column (+ column d)) (set! position (+ position d)) (set! mark j))
  ;; token : Symbol Any Index Boolean -> Token   the token from the mark to index j; the scan moves on
  (define (token type val j plain?)
    (define l line) (define c column) (define p position)
    (if plain? (plain! j) (move! j))
    (tok type val l c p (- position p)))
  ;; no-token : Index -> (does not return)   the text at the mark is no token; the published
  ;; rules read as far as index j (the character that stopped them included) before giving up
  (define (no-token j)
    (define l line) (define c column) (define p position)
    (define shown (format "~s" (substring text mark (min n j))))
    (move! (min n j))
    (raise-diagnostic
     (diagnostic 'cql 'lex 'error
                 (format "unrecognized text `~a`" (string-trim (substring shown 0 (min 30 (string-length shown)))))
                 (loc #f l (add1 c) p (- position p)))))
  ;; quoted-end : Index Char -> Index|#f   past the closing quote of the quoted text that opens at i
  (define (quoted-end i q)
    (let loop ([j (add1 i)])
      (define c (at j))
      (cond [(not c) #f]
            [(eqv? c q) (add1 j)]
            [(eqv? c #\\) (and (< (add1 j) n) (loop (+ j 2)))]
            [else (loop (add1 j))])))
  ;; digits : Index Nat -> Index|#f   past exactly k digits at i
  (define (digits i k) (if (zero? k) i (and (digit? (at i)) (digits (add1 i) (sub1 k)))))
  ;; time-end : Index -> Index|#f   past dd(:dd(:dd(.d+)?)?)? at i
  (define (time-end i)
    (define h (digits i 2))
    (define m (and h (eqv? (at h) #\:) (digits (add1 h) 2)))
    (define s (and m (eqv? (at m) #\:) (digits (add1 m) 2)))
    (define f (and s (eqv? (at s) #\.) (digit? (at (add1 s)))
                   (let loop ([j (add1 s)]) (if (digit? (at j)) (loop (add1 j)) j))))
    (or f s m h))
  ;; date-end : Index -> Index|#f   past dddd(-dd(-dd)?)? at i
  (define (date-end i)
    (define y (digits i 4))
    (define m (and y (eqv? (at y) #\-) (digits (add1 y) 2)))
    (define d (and m (eqv? (at m) #\-) (digits (add1 m) 2)))
    (or d m y))
  ;; zone-end : Index -> Index|#f   past Z or (+|-)dd:dd at i
  (define (zone-end i)
    (case (at i)
      [(#\Z) (add1 i)]
      [(#\+ #\-) (let ([h (digits (add1 i) 2)]) (and h (eqv? (at h) #\:) (digits (add1 h) 2)))]
      [else #f]))
  ;; temporal : Index -> Token   the literal that begins with the `@` at i
  (define (temporal i)
    (cond
      [(eqv? (at (add1 i)) #\T)
       (define e (time-end (+ i 2)))
       (if e
           (token 'TIME (time-lit (substring text (+ i 2) e)) e #t)
           (no-token (+ i 3 (if (digit? (at (+ i 2))) 1 0))))]
      [else
       (define d (date-end (add1 i)))
       (cond
         [(not d) (no-token (let loop ([j (add1 i)]) (if (and (digit? (at j)) (< j (+ i 4))) (loop (add1 j)) (add1 j))))]
         [(eqv? (at d) #\T)
          (define t (or (time-end (add1 d)) (add1 d)))
          (define z (or (zone-end t) t))
          (token 'DATETIME (datetime-lit (substring text (add1 i) z)) z #t)]
         [else (token 'DATE (date-lit (substring text (add1 i) d)) d #t)])]))
  ;; word : Index -> Token   the keyword, Boolean or identifier that begins at i
  (define (word i)
    (define e (let loop ([j (add1 i)]) (if (word-char? (at j)) (loop (add1 j)) j)))
    (define w (substring text i e))
    (define compound
      (for/first ([k (in-list (hash-ref compounds w '()))]
                  #:when (let ([end (+ i (string-length k))]) (and (<= end n) (string=? (substring text i end) k))))
        k))
    (cond
      [compound (token (hash-ref compound-types compound) compound (+ i (string-length compound)) #t)]
      [(hash-ref keywords w #f) => (lambda (type) (token type w e #t))]
      [(string=? w "true") (token 'BOOL #t e #t)]
      [(string=? w "false") (token 'BOOL #f e #t)]
      [else (token 'IDENTIFIER (string->symbol w) e #t)]))
  ;; number : Index -> Token   digits, then `L` (a Long) or a fraction
  (define (number i)
    (define e (let loop ([j (add1 i)]) (if (digit? (at j)) (loop (add1 j)) j)))
    (cond
      [(eqv? (at e) #\L) (token 'LONGNUMBER (long-lit (substring text i e)) (add1 e) #t)]
      [(and (eqv? (at e) #\.) (digit? (at (add1 e))))
       (define f (let loop ([j (add1 e)]) (if (digit? (at j)) (loop (add1 j)) j)))
       (token 'NUMBER (substring text i f) f #t)]
      [else (token 'NUMBER (substring text i e) e #t)]))
  ;; dollar : Index -> Token   $this, $index, $total
  (define (dollar i)
    (define (starts? w) (let ([e (+ i (string-length w))]) (and (<= e n) (string=? (substring text i e) w))))
    (cond
      [(for/first ([w (in-list '("$this" "$index" "$total"))] #:when (starts? w)) w)
       => (lambda (w) (token (string->symbol w) w (+ i (string-length w)) #t))]
      [else
       ;; how far the three words are followed, and the character that leaves them
       (define common
         (for/fold ([best 1]) ([w (in-list '("$this" "$index" "$total"))])
           (max best (let loop ([k 1]) (if (and (< k (string-length w)) (eqv? (at (+ i k)) (string-ref w k))) (loop (add1 k)) k)))))
       (no-token (+ i common 1))]))

  (let loop ([acc '()])
    (define i mark)
    (define c (at i))
    (cond
      [(not c) (reverse acc)]
      [(or (eqv? c #\space) (eqv? c #\newline) (eqv? c #\return) (eqv? c #\tab))
       (move! (let skip ([j (add1 i)])
                (define d (at j))
                (if (or (eqv? d #\space) (eqv? d #\newline) (eqv? d #\return) (eqv? d #\tab)) (skip (add1 j)) j)))
       (loop acc)]
      [(letter? c) (loop (cons (word i) acc))]
      [(digit? c) (loop (cons (number i) acc))]
      [(eqv? c #\/)
       (cond
         [(eqv? (at (add1 i)) #\/)
          (move! (let skip ([j (+ i 2)]) (if (and (< j n) (not (eqv? (string-ref text j) #\newline))) (skip (add1 j)) j)))
          (loop acc)]
         [(and (eqv? (at (add1 i)) #\*)
               (let find ([j (+ i 2)])
                 (cond [(>= (add1 j) n) #f]
                       [(and (eqv? (string-ref text j) #\*) (eqv? (string-ref text (add1 j)) #\/)) (+ j 2)]
                       [else (find (add1 j))])))
          => (lambda (e) (move! e) (loop acc))]
         [else (loop (cons (token '/ "/" (add1 i) #t) acc))])]
      [(eqv? c #\')
       (define e (quoted-end i #\'))
       (if e
           (loop (cons (token 'STRING (unescape (substring text (add1 i) (sub1 e))) e #f) acc))
           (no-token n))]
      [(or (eqv? c #\") (eqv? c #\`))
       (define e (quoted-end i c))
       (if e
           (loop (cons (token 'IDENTIFIER (string->symbol (unescape (substring text (add1 i) (sub1 e)))) e #f) acc))
           (no-token n))]
      [(eqv? c #\@) (loop (cons (temporal i) acc))]
      [(eqv? c #\$) (loop (cons (dollar i) acc))]
      ;; CQL 2.0's `~in` and `~contains`, wherever the text begins with them (as `or before`)
      [(and (eqv? c #\~) (for/first ([w (in-list '("~contains" "~in"))]
                                     #:when (let ([e (+ i (string-length w))]) (and (<= e n) (string=? (substring text i e) w))))
                           w))
       => (lambda (w) (loop (cons (token (string->symbol w) w (+ i (string-length w)) #t) acc)))]
      [(two-mark c (at (add1 i))) => (lambda (type) (loop (cons (token type (hash-ref mark-texts type) (+ i 2) #t) acc)))]
      [(eqv? c #\!) (no-token (+ i 2))]
      [(one-mark c) => (lambda (type) (loop (cons (token type (hash-ref mark-texts type) (add1 i) #t) acc)))]
      [else (no-token (add1 i))])))

(module+ test
  (require rackunit)
  (define (lex s) (map (lambda (t) (cons (tok-type t) (tok-val t))) (tokenize s)))
  (check-equal? (map car (lex "define X: 1 + 2")) '(define IDENTIFIER : NUMBER + NUMBER))
  (check-equal? (map car (lex "defined")) '(IDENTIFIER))
  (check-equal? (map car (lex "/***/ a /* b */ c // d")) '(IDENTIFIER IDENTIFIER))
  (check-equal? (map car (lex "a /* b")) '(IDENTIFIER / * IDENTIFIER))
  (check-equal? (lex "42L 3.14 3.") (list (cons 'LONGNUMBER (long-lit "42")) (cons 'NUMBER "3.14") (cons 'NUMBER "3") (cons '|.| ".")))
  (check-equal? (lex "'h\\'i\\n' \"my id\" `my id`") (list (cons 'STRING "h'i\n") (cons 'IDENTIFIER '|my id|) (cons 'IDENTIFIER '|my id|)))
  (check-equal? (lex "null true false") (list (cons 'null "null") (cons 'BOOL #t) (cons 'BOOL #f)))
  (check-equal? (lex "@2014-01-25 @2014-01T10:30Z @T12:00:00.5 @2014T")
                (list (cons 'DATE (date-lit "2014-01-25")) (cons 'DATETIME (datetime-lit "2014-01T10:30Z"))
                      (cons 'TIME (time-lit "12:00:00.5")) (cons 'DATETIME (datetime-lit "2014T"))))
  ;; keywords of several words: one blank, and wherever the text begins with one
  (check-equal? (map car (lex "A on or before day of B")) '(IDENTIFIER |on or| before day of IDENTIFIER))
  (check-equal? (map car (lex "on included such  that or beforehand")) '(IDENTIFIER IDENTIFIER IDENTIFIER IDENTIFIER |or before| IDENTIFIER))
  (check-equal? (map car (lex "$this.x <= 3 -> | ;")) '($this |.| IDENTIFIER <= NUMBER -> \| |;|))
  ;; CQL 2.0's keywords and marks; CQL 1.3's `timezone`
  (check-equal? (map car (lex "type types #a A ~in B ~inside ~ in ~contains ~cont timezone"))
                '(type IDENTIFIER |#| IDENTIFIER IDENTIFIER |~in| IDENTIFIER |~in| IDENTIFIER ~ in |~contains| ~ IDENTIFIER timezone))
  ;; where a token stands: a tab moves to the next multiple of 8, `\r\n` is one position
  (check-equal? (map (lambda (t) (list (tok-line t) (tok-column t) (tok-position t) (tok-span t))) (tokenize "a\r\n\tbc 'x\ny'"))
                '((1 0 1 1) (2 8 4 2) (2 11 7 5)))
  ;; text that is no token
  (define (lex-error s) (with-handlers ([exn:fail? exn-message]) (tokenize s) #f))
  (check-regexp-match #rx"1:5: cql lex error: unrecognized text `\"@@\"`" (lex-error "1 + @@ 2"))
  (check-regexp-match #rx"unrecognized text `\"%\"`" (lex-error "2 % 3"))
  (check-regexp-match #rx"unrecognized text `\"'abc\"`" (lex-error "'abc"))
  (check-regexp-match #rx"unrecognized text `\"[$]thi!\"`" (lex-error "$thi! x")))
