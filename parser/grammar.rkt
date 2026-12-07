#lang brag

;; CQL grammar (https://cql.hl7.org/), expression + definition subset, translated to brag.
;;
;; THIS FILE PUBLISHES THE GRAMMAR; IT IS NOT WHAT RUNS. The parser in use is descent.rkt, written
;; by hand, a function to a rule of this file. No program loads this module: the tests do
;; (tests/descent-test.rkt, through parse.rkt's `grammar-tree` submodule), and hold the parser brag
;; builds from it to the parser in use — the same tree, or a refusal at the same token. A change
;; to the language is made in both files; the test fails until they agree.
;;
;; Where a rule could be written so that a text reads one way, it is (the notes at `alias`, `unit`,
;; `unary-expr`, `postfix-expr`, `duration-between`). A few texts still read two ways by these
;; rules — which query takes a clause, which bracket a comma; descent.rkt's head lists them and
;; says which reading is taken (cql.g4's).
;;
;; Like the FHIRPath grammar this is a precedence cascade (brag has no precedence directives):
;; lowest-binding (implies) at the entry, highest (postfix/index) at the leaves. Punctuation is
;; hidden with `/`; operator-keyword wrappers are spliced with `@` so the operator surfaces inline
;; for lowering. Keyword tokens ("define", "and", "Interval", …) and named tokens (NUMBER, STRING,
;; IDENTIFIER, DATE, …, LONGNUMBER) come from lexer.rkt. Terminology definitions, retrieves,
;; with/without, `sort by` and the full interval-operator phrase grammar follow cql.g4 (Appendix L).

;; ---- library structure ----------------------------------------------------------------------
cql-library    : library-header? definition*

library-header : /"library" qualified-id version-spec?
version-spec   : /"version" STRING
called-spec    : /"called" identifier

definition     : using-def | include-def | parameter-def | codesystem-def | valueset-def
               | code-def | concept-def | context-def | statement-def

using-def      : /"using" qualified-id version-spec? called-spec?
include-def    : /"include" qualified-id version-spec? called-spec?
parameter-def  : access-modifier? /"parameter" identifier type-specifier? param-default?
param-default  : /"default" expr
codesystem-def : access-modifier? /"codesystem" identifier /":" STRING version-spec?
valueset-def   : access-modifier? /"valueset" identifier /":" STRING version-spec? codesystems-spec?
codesystems-spec : /"codesystems" /"{" term-ref (/"," term-ref)* /"}"
code-def       : access-modifier? /"code" identifier /":" STRING /"from" term-ref display-clause?
concept-def    : access-modifier? /"concept" identifier /":" /"{" term-ref (/"," term-ref)* /"}" display-clause?
display-clause : /"display" STRING
;; a terminology reference: a local name or Library.name
term-ref       : identifier | identifier /"." identifier
context-def    : /"context" identifier | /"context" identifier /"." identifier
statement-def  : expression-def | function-def
expression-def : /"define" access-modifier? identifier /":" expr
function-def   : /"define" access-modifier? fluent? /"function" @ref-id /"(" operand-list? /")" returns-spec? /":" func-body
access-modifier : "public" | "private"
fluent         : "fluent"
returns-spec   : /"returns" type-specifier
operand-list   : operand (/"," operand)*
operand        : identifier type-specifier
func-body      : expr | "external"

;; ---- expression precedence cascade (low -> high binding) ------------------------------------
;; A query and an if-then-else are OPEN: their last clause (where/return/sort/…, else) extends as far
;; as it can (cql.g4's greedy ANTLR choice). brag has no greediness, so an open term as an operand
;; was ambiguous and brag could close it early — `exists (Q) a where P or R` as `(exists … where P)
;; or R`, `if c then x else L.f(y)` as `(if c then x else L).f(y)`. So every binary level has a
;; closed form (no open term anywhere) and an -open form whose LAST operand is open: an open term is
;; only ever the rightmost operand, and the parse is unique. The -open forms lower like the closed ones.
expr                : implies-expr | implies-open

;; ---- queries (over lists / singletons; no FHIR retrieve in this slice) ----------------------
query               : source-clause query-tail
                    | /"from" source-clause (/"," source-clause)* query-tail?
source-clause       : query-source alias
query-source        : /"(" expr /")" | retrieve | member | qualified-source
;; [Type], [Type: "VS"], [Type: path in "VS"], [Ctx -> Type: …]
retrieve            : /"[" retrieve-context? named-type (/":" retrieve-filter)? /"]"
retrieve-context    : postfix-expr /"->"
retrieve-filter     : code-path code-comparator terminology | terminology
code-path           : @ref-id (/"." @ref-id)*
code-comparator     : "in" | "=" | "~"
terminology         : postfix-expr
qualified-source    : identifier (/"." @ref-id)+
;; an alias is a plain name (cql.g4's `alias : identifier`): the keywords that are names elsewhere
;; (`in`, `is`, …) are not aliases, so `X in Y` is membership and nothing else
alias               : IDENTIFIER
query-tail          : let-clause+ inclusion-clause* where-clause? return-or-agg? sort-clause?
                    | inclusion-clause+ where-clause? return-or-agg? sort-clause?
                    | where-clause return-or-agg? sort-clause?
                    | return-or-agg sort-clause?
                    | sort-clause
;; a query of sources alone ends at its alias: it is CLOSED (cql.g4 lets it be the left operand of
;; `union`: `[Condition: A] X union [Condition: B] Y`)
bare-query          : source-clause
inclusion-clause    : with-clause | without-clause
with-clause         : /"with" source-clause /"such that" expr
without-clause      : /"without" source-clause /"such that" expr
let-clause          : /"let" let-item (/"," let-item)*
let-item            : identifier /":" expr
where-clause        : /"where" expr
return-or-agg       : return-clause | aggregate-clause
return-clause       : /"return" return-mod? expr
return-mod          : "all" | "distinct"
aggregate-clause    : /"aggregate" return-mod? identifier starting-clause? /":" expr
starting-clause     : /"starting" expr
sort-clause         : /"sort" sort-dir | /"sort" /"by" sort-item (/"," sort-item)*
sort-item           : unary-expr sort-dir?
sort-dir            : "asc" | "ascending" | "desc" | "descending"
implies-expr        : or-expr           (@implies-op or-expr)*
or-expr             : and-expr          (@or-op and-expr)*
and-expr            : membership-expr   (@and-op membership-expr)*
membership-expr     : equality-expr     (@membership-op equality-expr)*
equality-expr       : comparison-expr   (@equality-op comparison-expr)*
comparison-expr     : setop-expr        comp-tail*
comp-tail           : @comparison-op setop-expr | timing-rel | between-tail
implies-open        : (or-expr @implies-op)* or-open
or-open             : (and-expr @or-op)* and-open
and-open            : (membership-expr @and-op)* membership-open
membership-open     : (equality-expr @membership-op)* equality-open
equality-open       : (comparison-expr @equality-op)* comparison-open
comparison-open     : setop-open | setop-expr comp-tail* comp-tail-open
comp-tail-open      : @comparison-op setop-open | timing-rel-open
timing-rel-open     : timing-op setop-open
setop-open          : (additive-expr @setop-op)* additive-open
additive-open       : (multiplicative-expr @additive-op)* multiplicative-open
multiplicative-open : (power-expr @multiplicative-op)* power-open
power-open          : (type-expr @power-op)* unary-open
;; the open terms: a query, an if-then-else, and prefix operators over one (`not exists (Q) a where …`,
;; `distinct (xs) x sort by …` is Distinct of the query)
unary-open          : query | if-expr | @unary-op unary-open | interval-prefix-open
interval-prefix-open : "distinct" query | "flatten" query
;; X between A and B  ==  X >= A and X <= B (operands additive so `and` stays the delimiter)
between-tail        : /"between" additive-expr /"and" additive-expr
timing-rel          : timing-op setop-expr
timing-op           : timing-lead? "same" prec? same-tail timing-trail?
                    | "properly"? "includes" prec-of? timing-trail?
                    | timing-lead? "properly"? "during" prec-of?
                    | timing-lead? "properly"? "included" /"in" prec-of?
                    | timing-lead? quantity-offset? temporal-rel prec-of? timing-trail?
                    | timing-lead? "properly"? "within" quantity /"of" timing-trail?
                    | "meets" prec-of?
                    | "meets" "before" prec-of?
                    | "meets" "after" prec-of?
                    | "overlaps" prec-of?
                    | "overlaps" "before" prec-of?
                    | "overlaps" "after" prec-of?
                    | "starts" prec-of?
                    | "ends" prec-of?
                    | "in" prec-of | "contains" prec-of
same-tail           : /"as" | /"or" "before" | /"or" "after"
timing-lead         : "starts" | "ends" | "occurs"
timing-trail        : "start" | "end"
@temporal-rel       : "on" /"or" "before" | "on" /"or" "after" | "before" | "after"
                    | "before" /"or" "on" | "after" /"or" "on"
quantity-offset     : quantity offset-qual? | excl-qual quantity
offset-qual         : "or more" | "or less"
excl-qual           : "less than" | "more than"
prec-of             : prec /"of"
prec                : identifier
setop-expr          : additive-expr     (@setop-op additive-expr)*
additive-expr       : multiplicative-expr (@additive-op multiplicative-expr)*
multiplicative-expr : power-expr        (@multiplicative-op power-expr)*
power-expr          : type-expr         (@power-op type-expr)*
type-expr           : unary-expr
                    | cast-expr
                    | convert-expr
                    | unary-expr type-op-tail+
type-op-tail        : @type-op type-specifier
                    | "is" "null"
                    | "is" "not" "null"
                    | "is" BOOL
                    | "is" "not" BOOL
cast-expr           : /"cast" unary-expr /"as" type-specifier
;; `convert X to <type>` or to a unit: a string, or a calendar word (`to days`, a ConvertQuantity)
convert-expr        : /"convert" unary-expr /"to" type-specifier | /"convert" unary-expr /"to" STRING
;; duration-of / component-from / duration-between / difference-between are TERMS (cql.g4), not
;; primaries: as primaries they would take postfix tails — `duration in hours of Global.F(x)` parsed as
;; `(duration in hours of Global).F(x)`, `difference in days between A and E.f()` as `(…).f()`
unary-expr          : @unary-op unary-expr | interval-prefix | duration-of
                    | component-from | postfix-expr | bare-query | duration-between | difference-between
                    | minmax | code-selector
;; interval/list prefix operators
interval-prefix     : "start" /"of" unary-expr
                    | "end" /"of" unary-expr
                    | "width" /"of" unary-expr
                    | "point" /"from" unary-expr
                    | "singleton" /"from" unary-expr
                    | "collapse" unary-expr (/"per" unary-expr)?
                    | "distinct" unary-expr
                    | "flatten" unary-expr
                    | "predecessor" /"of" unary-expr
                    | "successor" /"of" unary-expr
                    | "expand" unary-expr (/"per" unary-expr)?

postfix-expr        : primary postfix-tail*
                    | aliased-set-op postfix-tail+
postfix-tail        : invocation | indexer
invocation          : /"." (dot-call | dot-member)
dot-call            : @ref-id /"(" arg-list? /")"
dot-member          : @ref-id
indexer             : /"[" expr /"]"

primary             : literal
                    | case-expr
                    | interval-selector
                    | typed-list-selector
                    | typed-tuple-selector
                    | braced
                    | instance-selector
                    | concept-selector
                    | retrieve
                    | function-call
                    | member
                    | /"(" expr /")"

;; the least and greatest value of a type. A term that takes no `.member` after it: a dot after the
;; type's name continues the name (`minimum System.Decimal`, cql.g4's namedTypeSpecifier)
minmax              : "minimum" type-specifier | "maximum" type-specifier

;; instance selectors: Code { code: '…' } / Concept {…} / Quantity {…} / System.ValueSet {…}
;; A code selector is a term that takes no `.member` after it: a dot after its code system's name
;; continues the name (`Code '1' from Lib.CS`, cql.g4's codesystemIdentifier)
code-selector       : /"Code" STRING /"from" term-ref display-clause?
concept-selector    : /"Concept" /"{" code-selector (/"," code-selector)* /"}" display-clause?
instance-selector   : "Code" /"{" tuple-body? /"}"
                    | "Concept" /"{" tuple-body? /"}"
                    | qualified-id /"{" tuple-body? /"}"

;; duration in <units> of X == <units> between start of X and end of X
duration-of         : /"duration" /"in" identifier /"of" unary-expr
;; duration/difference between two temporals. The first operand is an additive-expr (so the `and`
;; delimiter isn't consumed as logical `and`); the second is ONE term, so an operator after it applies
;; to the whole (`difference in days between A and B + 1` adds 1 to the difference; `… and B > 5`
;; compares it) and the text reads one way
duration-between    : /"duration" /"in" identifier /"between" additive-expr /"and" unary-expr
;; NOTE: `<units> between A and B` (duration) is NOT a separate production — it parses as
;; `<identifier> between-tail` at the comparison level and the AST lowering recognises the unit word
;; (mirroring the reference grammar's context-sensitive durationBetween).
difference-between   : /"difference" /"in" identifier /"between" additive-expr /"and" unary-expr

;; <precision> from <expr> — component extraction (year/month/…/timezone/date/time from X).
;; The precision word stays a plain identifier (so calendar units like `year` still work in quantities);
;; the compiler validates it. `from` is the disambiguating keyword.
component-from      : identifier /"from" unary-expr

;; `flatten (Q) items."Starts during"(p)`: distinct/flatten of a clause-less query, as a term that takes
;; postfix tails (the reference translator's reading: Starts during(Flatten(Query(Q items)), p)).
;; Only with a tail after it (postfix-expr): without one, `distinct (Q) q` is the operator over the query
aliased-set-op      : ("distinct" | "flatten") source-clause

if-expr             : /"if" expr /"then" expr /"else" expr
case-expr           : /"case" expr? case-item+ case-else? /"end"
case-item           : /"when" expr /"then" expr
case-else           : /"else" expr

interval-selector   : /"Interval" interval-open expr /"," expr interval-close
interval-open       : "[" | "("
interval-close      : "]" | ")"

typed-list-selector : /"List" type-arg? /"{" list-body? /"}"
typed-tuple-selector : /"Tuple" /"{" tuple-body? /"}"
braced              : /"{" braced-body? /"}" | /"{" ":" /"}"
braced-body         : tuple-body | list-body
list-body           : expr (/"," expr)*
tuple-body          : tuple-element (/"," tuple-element)*
tuple-element       : @ref-id /":" expr
type-arg            : /"<" type-specifier /">"

function-call       : identifier /"(" arg-list? /")"
arg-list            : expr (/"," expr)*
member              : identifier

;; ---- type specifiers ------------------------------------------------------------------------
type-specifier      : interval-type | list-type | named-type | tuple-type | choice-type
named-type          : qualified-id | "Code" | "Concept"
tuple-type          : /"Tuple" /"{" tuple-type-elt (/"," tuple-type-elt)* /"}"
tuple-type-elt      : @ref-id type-specifier
choice-type         : /"Choice" /"<" type-specifier (/"," type-specifier)* /">"
interval-type       : /"Interval" /"<" type-specifier /">"
list-type           : /"List" /"<" type-specifier /">"

;; ---- leaves ---------------------------------------------------------------------------------
qualified-id        : identifier (/"." @ref-id)*
;; names after "." (members, qualified names, tuple keys) may be keywords: period.start, System.Code
@ref-id             : identifier | kw-id
kw-id               : "start" | "end" | "display" | "version" | "by" | "Code" | "Concept" | "sort"
                    | "context" | "default" | "occurs" | "starts" | "ends" | "expand" | "width" | "point"
                    | "fluent" | "library" | "parameter" | "valueset" | "codesystem" | "codesystems"
                    | "called" | "asc" | "desc" | "ascending" | "descending" | "convert" | "private"
                    | "public" | "singleton" | "collapse" | "distinct" | "flatten" | "all" | "Choice"
                    | "with" | "without" | "where" | "return" | "exists" | "minimum" | "maximum" | "predecessor" | "successor"
;; `code`/`concept`/… double as identifiers in many positions
identifier          : IDENTIFIER | "as" | "is" | "in" | "contains" | "code" | "concept"

literal             : ratio | quantity | LONGNUMBER | STRING | BOOL | DATE | DATETIME | TIME | "null"
;; a ratio literal is quantity : quantity (a NUMBER-led ":" is unambiguous — tuple keys are identifiers)
ratio               : quantity /":" quantity
quantity            : NUMBER unit?
;; cql.g4's unit: a date/time precision word (an IDENTIFIER token here; the lowering holds it to the
;; calendar words) or a STRING. A keyword is never a unit: `5 in X` is membership and nothing else
unit                : IDENTIFIER | STRING

;; ---- operator wrappers ----------------------------------------------------------------------
implies-op          : "implies"
and-op              : "and"
power-op            : "^"
or-op               : "or" | "xor"
membership-op       : "in" | "contains"
equality-op         : "=" | "!=" | "~" | "!~"
comparison-op       : "<=" | ">=" | "<" | ">"
setop-op            : "union" | "intersect" | "except"
additive-op         : "+" | "-" | "&"
multiplicative-op   : "*" | "/" | "div" | "mod"
type-op             : "is" | "as"
unary-op            : "+" | "-" | "not" | "exists"
