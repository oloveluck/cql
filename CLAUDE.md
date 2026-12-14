# CLAUDE.md — cql

Conventions, HTDP design style, and the conformance ratchet table live in the main `fhir` repo's
CLAUDE.md (`~/Projects/fhir`); this file holds only the notes for this package. This repo root IS the
`cql` collection (`(define collection "cql")`): modules are `cql/compile` etc., and imports of the
foundation use collection paths (`fhir/model/node`, never a relative path into another package).
The CLI is `cli.rkt` (`raco cql`); the conformance runner(s) live in `tests/` behind `--tck`.

## CQL / ELM lang (`#lang cql`, `cql/`)
Clinical Quality Language (https://cql.hl7.org/) as the next sibling lang. Unlike FHIRPath (evaluated
directly), **CQL is compiled to ELM** (Expression Logical Model, the machine-readable form of a
library) and the ELM is then RUN — the interpreter never evaluates CQL directly. This is the
**foundation CQL slice**: the expression + definition core (the FHIRPath-superset expression grammar +
`library`/`using`/`include`/`parameter`/`define`/function-`define`), System-typed literals (Integer,
Long, Decimal, Quantity, Ratio, String, Boolean, Date/DateTime/Time, List, Interval, Tuple),
operators, `if`/`case`. Layers:
- `cql/parser/` — a **fork-and-extend** of `fhirpath/parser/` (brag grammars can't be imported): a
  `br-parser-tools` `lexer.rkt` (CQL keywords, `'…'` strings, `"…"` delimited ids, `42L` longs), a
  `#lang brag` `grammar.rkt` (a superset precedence cascade + library/definition/interval/list/tuple/
  if/case productions: the PUBLISHED grammar, loaded by the tests alone), `descent.rkt` (THE parser,
  written by hand: the grammar's tree, or the token it refuses — at the end, "The parser that runs
  is written by hand"), prefab `ast.rkt` + `lower` (the fhirpath pattern), a memoized `parse.rkt`
  (`parse-cql` → `Result<cql-library>`, `parse-cql-expr` for bare-expression fragments).
- `cql/elm/` — prefab ELM node structs (`ast.rkt`; binary/n-ary/unary operators share the ELM
  OperatorExpression shape via generic `elm-nary`/`elm-unary` carrying the ELM type string) + `json.rkt`
  emitting **canonical ELM JSON** via `racket/json` (NOT `serialize/to-json.rkt`, which is FHIR-specific);
  `drop-false` shared util; interval `lowClosed`/`highClosed` are meaningful #f (never dropped).
- `cql/compile.rkt` — `cql-ast → elm-ast` with a **light System-type inference** (bottom-up
  `(values node type)`) that resolves overloaded surface operators (`+`→Add on numbers / Concatenate on
  strings; `&`→`Concatenate(Coalesce(l,''),Coalesce(r,''))`; `!=`→`Not(Equal)`; membership→In/Contains;
  numeric promotion Integer<Long<Decimal<Quantity) and stamps `resultTypeName`. Errors are `cql-error`
  (`cql/error.rkt`) in `err`.
- `cql/interp.rkt` + `cql/value.rkt` — the ELM interpreter (`eval-elm`, the ELM analog of `fp-eval`),
  **reusing** `fhirpath/{decimal,quantity,temporal-ops,equality,value}` and adding CQL's structured
  carriers (`cql-interval`/`cql-tuple`/`cql-ratio`/`cql-code`/`cql-concept`) + the `cql-null` singleton.
  The algebra is `cql/interp/`, one pure, tested module per concern — `base.rkt` (the error, the
  numeric tower, 32-bit overflow to null, interval bounds), `temporal.rkt` (constructors with domain
  checks, components, duration/difference and their uncertainty intervals, boundaries, truncation,
  date arithmetic), `arith.rkt`, `compare.rkt` (`cql-compare`/`cql-equal`/`equivalent`, the null-aware
  list helpers) and `interval.rkt` (relations, membership, set operations, collapse/expand, the timing
  dispatch) — and `interp.rkt` keeps the environment, the evaluator, the operator catalogue, queries,
  strings, aggregates, navigation and conversions. Six operators used to be registered twice (the
  later `def-op!` wins): the dead first copies are gone.
  Key semantic bridge: CQL is single-value-with-`null` (three-valued And/Or/Xor/Implies; null-propagating
  arithmetic/comparison), not FHIRPath's always-collection model.
- **Two evaluators, one semantics** (interp.rkt): `eval-elm` is the tree walker and the reference;
  `compile-elm` is a closure compiler, the same structural recursion with each clause returning a
  `(Env -> CqlValue)` closure, cached per node in an ephemeron table. Libraries (`make-rlib`,
  `run-library`) and `run-elm` use the evaluator `current-elm-evaluator` names — since 2026-12-11 the
  route through the Core IR by default (the last section), `CQL_ELM_EVALUATOR=compiled|tree` for a process. Two rules keep them identical: compiling never
  raises (an unknown operator or a bad literal raises when its closure RUNS, so an untaken branch
  raises nothing), and only literals and quantities are computed ahead (nothing that reads the clock,
  the evaluation offset, data or parameters). The query engine, library-function calls and the
  operators' algebra are shared (they take the evaluator as an argument; and/or/implies share
  `and-values`/`or-values`/`implies-values`). `tests/evaluator-test.rkt` compares every result, not pass
  counts: 3590 HL7 suite expressions and outputs, 565 ELM-corpus definitions over no data, 2051 eCQM
  definitions over the 76 patients — 0 differ.
- **What depends only on the library or the runtime is computed once** (behaviour-preserving; the
  outcome of every eCQM, ELM-corpus and suite result was checked identical to 29b6bf8's):
  per library (`library-tables`): the function table by name, the first overloads, the definitions,
  the static code system and value set terms (make-rlib used to rebuild them for every patient with a
  quadratic `append`); per runtime (typed caches in the `runtime` struct): a type's resources, a
  code-filtered retrieve (by type and property, then the codes value's identity — a ValueSetRef's value
  is the library's shared term object; a missed identity only recomputes), a value set's `vocabulary`
  (members, and the code-only index built lazily); per rlib: the overload a signature picks;
  per evaluation: includes (`caching-resolver` in run.rkt — `evaluate-measure` and the eCQM harness use
  it; a resolver that re-read and re-parsed every include for every patient was 90% of a measure's
  time); the property path split, `simple-name`, the terminology lookup by url.
- **A retrieve's code property is resolved once against the model** (`code-path.rkt`): the data type and
  the code property fix the path's shape through the ModelInfo, so `resolve-code-path` builds a CodePath
  — a Reader per step (`field` key many?, `choice` of member keys, `coding`, `bare`) — and
  `code-path-codes` reads a resource's codes from its JSON with no model lookups or per-value type tests.
  The generic navigation (`navigate-path` + `node-codes` over `node-property`, exported as `generic-codes`)
  is the reference: no CodePath where the model does not fix the shape (an element it lacks, a System
  type, a `value` step — e.g. DeviceUseStatement.device.code through a Reference), and 'unshaped for a
  resource whose JSON the generic navigation would type differently (a value with its own
  `resourceType`, an object where a Coding's string element is declared, another resource type); both
  read generically. `choice-keys` (representation.rkt) is the one definition of a choice member's JSON keys.
  `tests/code-path-test.rkt`: 65 (type, property) pairs (every retrievable class's primaryCodePath and
  every code-filtered retrieve in the eCQM and ELM-corpus libraries), 64 resolved, over the eCQM data and
  the R4 IG examples in fhir-spec plus mutants of each resource's code element (null, scalars, lists,
  resourceType-bearing values, malformed codings): 19472 compared, 0 differ.
  Measured on the 76 eCQM patients with the data read up front (engine only): the engine before this work (29b6bf8)
  took 3.3 ms/patient with includes re-read per patient and 0.9 with them cached; 0.47 with the caches above,
  0.32 with CodePaths. The closure compiler alone is ~2x on the isolated eval loop,
  ~5% on the eCQMs (their time is retrieval, FHIR navigation and terminology, not dispatch), and
  5-8% slower on the HL7 suite end to end, where each expression is compiled to be run once.
  `tests/bench.rkt` times all three under both evaluators.
- `#lang cql` (`cql/lang/reader.rkt` + `cql/base.rkt`): a `.cql` file is one library; the reader
  parses it and emits `(cql-library-form <ast>)`; the custom `#%module-begin` compiles to ELM and
  provides `library` (CQL AST), `elm` (ELM AST), `elm-json`, and `results` (define-name → interpreted
  value); `main` prints the ELM JSON. `examples/demo.cql` runs it.
- **Operator registry** (`cql/interp.rkt`): the interpreter core is a small structural recursion over
  ELM nodes; operators are DATA in a hash registry (`def-op!`/`apply-op`, O(1) dispatch, `lazy?` flag for
  short-circuit `and`/`or`/`implies`) — the CQL analog of `fhirpath/functions.rkt`. ~150 operators span
  arithmetic, comparison, logical, string, list, aggregate, DateTime (constructors, `<prec> from`,
  duration `+`/`-`, `between`/`difference in`, precision timing `before/after <prec> of`, `same … as`),
  interval (start/end/width/point-from, contains/includes/meets/overlaps/starts/ends, union/intersect/
  except/collapse/expand, precision-qualified timing), and a **query engine** (`from … where/return/sort/
  aggregate` over lists → cartesian tuples). Values reuse the FHIRPath System carriers (`moment`,
  `fp-decimal`, `fp-quantity`, `fp-long`) + CQL's `cql-interval`/`cql-tuple`/`cql-null`. Intervals are
  normalized to closed bounds at construction (open→successor/predecessor); Integer results overflow to
  null (32-bit). `cql/tests/bench.rkt` guards performance.
- Conformance: `cql/tests/harness.rkt` runs the cqframework/cql-tests XML format
  (`<test><expression [invalid=…]/><output/>`) via **compile→run-ELM→compare-expected** (the
  FHIRPath-TCK philosophy: it evaluates the `<output>` literal as CQL and compares values, treating an
  `invalid` expression as expected-to-fail and a `<library>` test as skipped). The **official HL7 suites
  are vendored verbatim** in `cql/tests/vendor/cql-tests/` (from `cqframework/cql-tests`, commit
  `36a47eb…`, see its SOURCE.txt); `raco cql --tck` (→ `cql/tests/run.rkt`, floor-ratcheted) runs
  them: **1820/1823 (99.8%)** — 11 of 16 suites at 100% (incl. Interval 410/411, DateTime 314/317,
  Arithmetic 234/236, List/Comparison/String/Types near-full). Notable semantics implemented:
  **uncertainty as Interval[min,max]** (operands filled to their full MILLISECOND low/high boundaries,
  extremes over the four corners; comparisons do band comparison; uncertainty intervals participate in
  `+`/`-`/`*`); **ratio literals** (`1'cm':2'cm'`, `=` componentwise / `~` cross-multiplied);
  **instance selectors** (`Code{…}`/`Concept{…}`/`Quantity{…}` build their carriers; other classes a
  typed `cql-obj` so `is Vocabulary` sees the ValueSet/CodeSystem hierarchy); **null-typed lists**
  (`null as List<T>` = `cql-null-list`: Length 0, scalar membership false, list-list inclusion null);
  **CQL ms-precision uncertainty** (a second-precision moment vs a ms-precision one agreeing through
  seconds compares as 'empty — deliberately different from FHIRPath's missing-frac=.000, applied only
  in cql/interp's cql-moment-compare, never in the shared fhirpath engine); calendar-duration `~`
  (pairwise 1 year = 12 months AND = 365 days); literal domains enforced at compile (Integer 32-bit,
  Decimal 28/8 digits); `X between A and B` desugars at the comparison level with the unit-word left
  operand recognised as a duration (context-sensitive, like the reference grammar). The **3 remaining
  misses are irreducible corpus edges** (the interval-phrase grammar closed a 4th): `Floor(±2^31)`
  expects out-of-range literals to evaluate while ValueLiteralsAndSelectors requires the SAME literals
  to error (corpus self-contradiction, 2); one standalone uncertainty bound (`[17,44]`) contradicts
  the same corpus's arithmetic convention (`[16,44]`-derived, 1). `cql/tests/coverage.rkt` reports the
  live per-suite/failure-bucket breakdown each iteration; `cql/tests/vendor/cql-smoke.xml` is the
  harness's own self-test (not part of the conformance number). `raco cql <file.cql>` prints ELM JSON.
- **Real-library corpus** (`tests/elm-corpus-test.rkt`, `tests/elm-corpus-harness.rkt`): 32 CQL
  libraries from published packages (fhir.cqf.common 4.0.1, hl7.fhir.us.cqfmeasures 5.0.0,
  hl7.fhir.uv.cql 2.0.0 — `tests/vendor/elm-corpus/SOURCE.txt`), each with the reference cql-to-elm
  translator's ELM; per library: parse, compile, and per-`define` ELM structural equality (translator
  metadata dropped). **32/32 parse; 32/32 compile; 786/803 definitions ELM-equal** — ratcheted. The
  grammar follows cql.g4 for terminology definitions (`code`/`concept`/`codesystems`/`display`, access
  modifiers), retrieves (`[Ctx -> Type: path in "VS"]`), `with`/`without … such that`, `sort by`,
  fluent functions, `Tuple {…}`/`Choice<…>` types, `is true`/`is false`, and the full interval-operator
  phrase grammar (`starts`/`ends`/`occurs` bounds, `3 days or less on or before day of`, `within … of`;
  leading/trailing bounds desugar to Start/End at lowering, offsets/within are `cql-timing-offset`/
  `cql-within`). Keywords are admitted as names after `.`, as tuple keys and as function names
  (`period.start`, `System.Code`, `define fluent function version`). A query may be the RIGHT operand
  of a set operator only (on the left it would end a greedy where/aggregate body early — a TCK test
  caught that). Libraries parse DEFINITION BY DEFINITION (`parse.rkt` splits the token stream before
  each definition keyword in column 0): brag's CFG parser is superlinear, FHIRHelpers took seconds whole
  (descent reads it in 17 ms now; the chunk stays the unit of caching and of an error's wording:
  "the definition ends after …").
- **Typed translation over a data model** (`compile.rkt`, `model/`): `using FHIR version '4.0.1'` loads
  the reference translator's own FHIR ModelInfo (`model/fhir-modelinfo-4.0.1.xml.gz`, cqframework,
  Apache-2.0; `model/gen-modelinfo.rkt` derives the compact `fhir-4.0.1.rktd` that
  `model/modelinfo.rkt` reads: element types, base types, primaryCodePath, profile urls, contexts, and
  the FHIRHelpers conversion table). `compile` returns `(values elm CType)`; a library compiles in an
  `lctx` (every declared name, the model, includes) with definitions compiled ON DEMAND and memoized
  (a reference needs the definition's type). Includes resolve through `current-library-resolver`
  (name version -> library AST; the corpus harness resolves within the package). The translator's
  behaviours implemented: Retrieve (dataType `{url}Type`, templateId, codeProperty = primaryCodePath,
  `in` for a ValueSet, `~` + ToList for a Code); the implicit `context Patient` definition
  (SingletonFrom([Patient])); Property `scope` on query aliases, AliasRef/QueryLetRef/IdentifierRef;
  model->System implicit conversion (FHIRHelpers.ToString/ToConcept/ToInterval/… — only when the library
  includes FHIRHelpers, inherited through base types) at every System-typed operator; System promotions
  (Integer->Decimal, Date->DateTime, Code->Concept); overload resolution by conversion cost with
  argument coercion (incl. a choice argument to a member-typed parameter = implicit As); fluent
  functions; FHIRPath-style methods (`.where(…)` = Query over `$this`, `.first()`, `.single()`,
  lowercase System names); InValueSet/AnyInValueSet; quantity-offset timing phrases (`3 years or less on
  or before` = And(In(A, Interval[B - q, B]), Not(IsNull(B)))); AgeIn*/CalculateAge*At over the model's
  birth-date path; ELM operators with named attributes (First.source, Split.stringToSplit, …). Unqualified
  type names mean the model's type when it has one (`Quantity` in a FHIR library is FHIR.Quantity).
  Also matched to the reference: a choice operand meeting a System-typed one is cast to the member that
  converts (`ToQuantity(O.value as FHIR.Quantity)`, an implicit As written with `asType`); an untyped
  `null` branch of if/case is cast to the other branches' type; a member value passed to a choice-typed
  parameter is cast to the whole choice; instance element values are coerced to the class's element
  types; `union` chains group as the reference parse does (`((A u B) u (C u D)) u E`).
- **Promotions over intervals** (`promotion`/`promote`/`unify-timing` in compile.rkt): an
  Interval<Date> meeting an Interval<DateTime> — a case arm beside one (FHIRCommon's ToInterval), a
  timing operand, the window of `A 30 days or less before Today()` against a DateTime A — is rebuilt
  as the reference writes it: `Interval[ToDateTime(X.low), ToDateTime(X.high)]` with
  `lowClosedExpression`/`highClosedExpression` = `X.lowClosed`/`X.highClosed` (X repeated). The
  `elm-interval` closed fields may be expressions: the emitter writes the `…Expression` keys, the
  interpreter evaluates them, and `.lowClosed`/`.highClosed` navigate an interval value. if/case
  branches meet at the widest promotable type. A member value against an interval whose points are
  a choice (`Interval[C.onset, C.abatement] includes E.period`) is cast to the whole choice
  (`member-of-interval-choice`), not converted to System.
- Remaining ELM differences (17 definitions, ratcheted; `tests/elm-corpus-test.rkt` prints them
  CLASSIFIED by the nodes at the first difference — what the reference wrote and what we wrote there,
  `Union | Retrieve`, `FunctionRef:ToConcept | Property.requestStatusReason` — largest class first,
  with examples: the work list): EXM108's properties of a value typed as a choice of resources, and
  its lists of mixed resource types through `Coalesce` and `in`; `condition.onset during
  encounter.period` where the two packages' translators pick DIFFERENT choice members (CQF Measures:
  Period; the CQL IG: dateTime); `[MedicationAdministration: "VS"]` in the CQL IG's Example, which the
  newer translator unites with the records referencing a coded Medication (2026-11-13 pass, below).
- The corpus harness normalises only translator-VERSION noise, on both sides: empty lists = absent
  (newer translators write `let: []`, `dateFilter: []`), structural element `type` tags
  (InstanceElement, AliasedQuerySource, …), `strict: false` (the schema default), and around value
  sets — ValueSetRef's `preserve`, its `type` under InValueSet's `valueset`/Retrieve's `codes`,
  Retrieve's default `codeComparator` "in", and a FALSE `lowClosed`/`highClosed` (fhir.cqf.common's
  translator leaves it out; ours writes it) — the two packages disagree, so neither form is held;
  likewise an empty String literal's `value`, a Ratio's parts' `type`, and the ORDER of a
  ChoiceTypeSpecifier's choices (the reference's is a Java HashSet's iteration order).
  Includes resolve within the package, else from another corpus package (CQF Measures includes
  FHIRHelpers 4.0.1 but ships only its ELM; the source is in fhir.cqf.common).
- **Execution over a model's data** (`run.rkt`, `representation.rkt`, interp's runtime libraries): data
  are `model-node`s (model + class + JSON, `value.rkt`) navigated through the ModelInfo and the model's
  representation (`node-property`: element types, choice elements by their keys, list elements, a
  primitive's scalar element is the System value) — see "Any data model" below. `load-runtime-library` compiles a library and its includes into `rlib`s (memoised
  definitions, overloads by name, parameters, terminology defs, include aliases); `call-library-function`
  picks the overload by the FunctionRef's `signature` (now emitted), else by the argument values' types.
  A `runtime` carries the data (`resources->data`: type -> resources; patient-context filtering on by
  default), value set expansions (`valuesets->terminology`) and the evaluation timezone offset
  (`current-evaluation-offset`: a DateTime without an offset takes the request's — spec; off for the
  TCK). Retrieve filters by codeProperty against a ValueSet (membership by system+code) or codes (~);
  an unavailable value set is an error, never false. The main library's parameter defaults apply to its
  includes (as a measure evaluator passes them). `measure-populations` = patient-based proportion
  scoring. Also: Code/Concept Equal (all elements, the engine's structural equality) and Equivalent
  (code+system; Concepts by a shared code) — Code equality was simply broken before (the TCK never
  compared Codes); dotted property paths (`birthDate.value`); ToList, Split, Slice, IndexOf, Matches,
  ReplaceMatches, Message (an Error stops evaluation), CalculateAge[At]; `collapse … per`; Coalesce
  converts a FHIR argument among System ones; a choice argument to a parameter one member converts to.
  `raco cql <file.cql> --data <dir|json> [--valuesets dir] [--libraries dir] [--define name]…` runs it.
- **eCQM execution corpus** (`tests/measure-test.rkt`, `tests/measure-harness.rkt`, `tests/vendor/ecqm`):
  4 measures (Breast/Cervical/Colorectal Cancer Screening, Diabetes HbA1c Poor Control) with their own
  12 libraries and 57 value set expansions, 76 test patients from cqframework/ecqm-content-r4-2021
  (CC0). Expected populations: the case's MeasureReport, else the repository's naming convention
  (numer/denom/denomexcl/neg-ip, `-FAIL-`). **71/76 agree** — ratcheted; the 5 disagreements are named in
  the test with the evidence (timezone-problem cases the library itself flags, a case identical to a
  passing one, two MeasureReports inconsistent with the data or with proportion scoring).
- **Not implemented** (the manual's Limits say the user-facing ones): ELM as XML; a retrieve's date
  range and profile conformance (only type and code filter); `collapse … per` applies no `per`; a code
  element followed through a reference (`[MedicationRequest: "VS"]` for a `medicationReference` — the
  2026-11-13 pass, below); FHIR Measures with composite scoring or a subject that is no patient
  (the other scoring types, stratifiers and supplemental data since 2026-12-12: "Measures,
  completed", at the end). (FHIR versions other
  than 4.0.1 were on this list until 2026-12-02: "FHIR R5 and R6", at the end.) (This list once named retrieves, queries, terminology membership and canonical temporal
  literals as deferred: all four are implemented — a `@`-literal has been a Date/DateTime/Time
  constructor node since the HL7 suite work.)
- **Measures as an operation** (`measure.rkt`): `evaluate-measure` runs a Measure over
  `current-data-source` (fhir/data-source: a Bundle in memory, a directory, or fhir-server's store) —
  its Library and includes as Library resources, value sets from the source then
  `current-sd-packages`, each patient's data by reference — and `$evaluate-measure` is the operation
  value (fhir/operation, the R4 OperationDefinition, which returns a MeasureReport):
  `(apply-operation "$evaluate-measure" measure #:periodStart "2021-01-01" #:periodEnd "2021-12-31")`. Moved here from
  fhir-server's store/measure.rkt, which now binds it to the store. `tests/measure-operation-test.rkt`
  applies it by canonical to an eCQM case over an in-memory data source.
- **`#lang cql` as a module other code uses** (base.rkt): it provides `library`, `elm`, `elm-json`,
  `(evaluate resources #:parameters h #:valuesets vss)` — the library over a patient's FHIR data
  (cql/run `evaluate-library`: define-name -> value) — and `(results)` (no data). Nothing runs at
  require time: a library with retrieves used to fail as soon as it was required. fhir-examples'
  screening/ program requires a .cql file and calls `evaluate` per patient.

- **Editor and agent support** (`support.rkt`, through `fhir/lang/support`): diagnostics (parse, then
  every definition translated), the libraries beside a document as its project, the declarations as an
  outline (read from the text), hover, go to definition (an include alias leads to the library's file
  when it is beside; a qualified `C.X` through its alias), completion of declared names and keywords.
  The language server loads it by collection name.

- **Workspace support** (`workspace.rkt`, `fhir/lang/workspace`; served by fhir-mcp): artifacts = a
  Library per `.cql` file (text/cql content) with every translation error, a FHIR-version mismatch at
  the `using` line (the model here is 4.0.1), and a library name declared by two files; `run` = every
  define (or `entry`) for every patient of the data source (`over` Patient/id), values as JSON (a
  resource as "Type/id"), per-define tallies; ad-hoc text that is not a library is wrapped as
  `define "Query"` (FHIRHelpers included); parameters are CQL expressions; `explain` = one patient's
  define, recursively through the defines it references (an included one's value via `rlib-eval`),
  with each retrieve's type, filter, line, how many resources of the type the patient has and which it
  kept. Includes resolve: the workspace's .cql files, then registered/data-source Libraries (searched by
  name on a server), then `libraries/` (run.rkt's `bundled-library`: `<Name>-<version>.cql`, else
  `<Name>.cql` — FHIRHelpers 4.0.1 and 4.4.000, SOURCE.txt). It also provides `guide` (below). Value sets: the
  workspace's (registered; expanded by $expand when not enumerated), then the data source (by url, lazy;
  a server that cannot search ValueSet holds none), then the packages (`measure.rkt`'s
  `packages-valuesets`, now exported). `interp.rkt` exports `rlib-eval` (one ELM node in a library's
  context).

- **Any data model** (2026-11-08). The engine names no model: `tests/model-neutral-test.rkt` fails if
  compile/interp/run/representation/code-path/value or the model modules name FHIR, its elements or
  FHIRHelpers in code. A data model is two pieces of DATA:
  - its **ModelInfo** (`model/modelinfo.rkt`): classes, elements, bases, primaryCodePath, retrievability,
    conversions, contexts, and now the parts the old loader dropped — `requiredModelInfo` (a model built
    on another: classes, conversions and contexts are looked up through it), `contextRelationship` (the
    Patient compartment: FHIR's Observation relates by `subject` and `performer`; a relationship may
    name a search, whose path is used without its `where(...)` filters), element `target` mappings
    (compiled, see "Other models" below; a mapped element read directly from data is still an error,
    since reading nothing would be wrong). `model/modelinfo-xml.rkt` reads any ModelInfo document;
    `gen-modelinfo.rkt` writes it as a ModelForm `.rktd`. A registry finds models: the shipped files
    (`shipped-model-files`: FHIR 4.0.1, model and representation as a runtime-path pair),
    `register-model!`, `current-model-providers` (made on request — the workspace's), and
    `current-model-directories`/`CQL_MODEL_PATH` (ModelInfo `.xml`/`.xml.gz` or `.rktd`). Models are
    equal only to themselves (identity hashing: keying caches by a transparent model made the eCQMs
    46x slower until it was fixed). The FHIR 4.0.0 alias was dropped: nothing used it.
  - its **representation** (`representation.rkt`, a settings list, e.g. `model/fhir-4.0.1.representation.rktd`):
    the type key (FHIR: resourceType), the choice encoding (suffixed, with per-type `choice-suffixes`
    for a logical model's `whenPeriod`/`whenString`/`whenCode`, or plain), the scalar element (FHIR's
    primitive `value`), the reference style (typed "Type/id", or key), and the `shapes` of System values
    written as objects (interval low/high or start/end, a Concept's codes/display or coding/text, a
    Quantity's unit keys). A model without one inherits a required model's, else the default.
  Codes come from the model's conversions: a class converting to System.Code holds a code
  (`code-class?`), one converting to System.Concept lists them in its element that is a list of such a
  class (`concept-codings-element`) — FHIR's Coding and CodeableConcept, derived, not named. A retrieve
  resolves its model from the library's `using` (url and version, `rlib-models`); the retrieve source
  is asked `(class-name model)` (one-argument sources still work); `resources->data` scopes a patient's
  records by the model's Patient compartment (any relationship naming the patient; a record naming no
  patient is everyone's), `patient-data` does so for one known key. `eval-is` now decides
  `Interval<T>`, `List<T>` and choice types (it answered false for every non-named type).
  `model/structure-definitions.rkt` makes a model from logical StructureDefinitions (FSH `Logical:`):
  a class per model, nested classes for BackboneElements, FHIR datatypes as System types (no FHIRHelpers
  needed), `Reference` as `<Model>.Reference`, the Patient context and its relationships from the
  References to the named patient class (matched by canonical or name — FSH writes FHIR's canonical for
  a name it also knows). The workspace makes such models from workspace.yaml's `models`
  (`Clinic: <canonical> patient=Member birthDate=born version=1.0`) and runs over that model's patients.
  Held to: every outcome of the old engine — 3608 suite expressions and outputs, 565 corpus
  definitions, 2051 eCQM definitions, 76 eCQM populations — identical (a canonicalised snapshot,
  diffed); `code-path-test` unchanged (19472 compared, 0 differ); `tests/any-model-test.rkt` (a clinic
  model from logical models and one from a ModelInfo XML in a model directory, each with its own data
  shape); fhir-mcp's workspace test (a model designed in FSH, queried by `using`, explained).

- **Other models: QI-Core, US Core, QDM** (2026-11-08). Shipped (`model/models.rktd`, an index of name,
  version, url, ModelForm file and representation — a model loads only when asked for, by name or by
  url): FHIR 4.0.1; QI-Core 4.1.1/5.0.0/6.0.0 and US Core 3.1.1/6.1.0 (the reference translator's
  ModelInfos, Apache-2.0, `model/SOURCE.txt`); QDM 5.0.2–5.6.
  - **Mapping models** (a ModelInfo with a targetUrl: QI-Core, US Core). A library is typed by the
    profiles and its ELM reads the target model, as the reference translator writes it (compile.rkt,
    "mapping models"): `using` emits the target's url; a retrieve names the target class
    (`{http://hl7.org/fhir}Observation`) with the profile as templateId; a type in the ELM names the
    target's class; an element with a `target` mapping (`mapping.rkt` parses the little language:
    alternatives `Type:term;…`, `Lib.Fn(term)`, `%value`/`%parent` paths, `[cond,…]` filters) is the
    mapping's ELM — a filter is a Query over `$this` with `Equal(FHIRHelpers.ToString($this.url), …)`
    (First at each list step of a condition path), a single element over a list is SingletonFrom, a
    function of a list element maps each item; the same at a sort row (`sort by issued.earliest()`)
    and over a list's items. A code element that maps a System.ValueSet alternative as well
    (QI-Core 4.1.1's NotDone profiles) retrieves as `Union(Retrieve in VS, Retrieve ~ VS)`; at run
    time the `~` half reads the profile's ValueSet alternative — the profile found by templateId among
    the installed mapping models (`find-profile-class`), its path walked over the FHIR record — and
    matches the value set's url (interp.rkt `mapped-value-set-reader`). Typing details the corpus
    drove: a class based on a System type (`QICore.UnitsOfTime` on System.String) is its subtype; a
    System value promotes into a choice parameter (`ToDateTime(As(x, Date))`); a choice argument whose
    members either are parameter members or fit not at all is a Case over the members that are
    (System types only — FHIR members keep the plain cast); a choice compared with a type reads the
    member that IS it; an aggregate's result has its `starting` value's type.
    Language features the corpus needed: `$this` in `sort by`; `X in day of Y` (membership with a
    precision = included-in); a query of sources alone as a closed term (the left operand of `union`);
    `difference/duration in … between` as terms (not primaries: `… and E.f()` read as `(…).f()`); a
    block comment ending at its first `*/` (`/***/` swallowed definitions); `convert X to days` =
    ConvertQuantity(X, 'd') (the interpreter converts through UCUM, calendar words as their units); a
    System Quantity's `value`/`unit` and a Ratio's parts as properties; DateFrom/TimeFrom without a
    precision; sort directions kept as written (`ascending`); DateTime's timezone offset promoted to
    Decimal; model instances equal when of one class with equal data (CQL's structural equality; the
    FHIR snapshot is unchanged).
    `tests/qicore-elm-corpus-test.rkt`: 98 libraries of ecqm-content-qicore-2024 (CC0), 98 compile,
    1854/2144 definitions ELM-equal (was 409 before the mappings; 1932 since the 2026-11-13 pass). `tests/qicore-measure-test.rkt`: 4
    eCQMs over 190 MADiE cases, 188 agree (2 named: values exported as concepts where the case
    describes a percentage). `tests/mapping-model-test.rkt`: NotDone both ways, ConvertQuantity, US Core.
  - **QDM** (cqm-models JSON). `model/qdm.representation.rktd` declares it, with four representation
    settings added for it (representation.rkt, all data): `type-prefix` (`_type` = "QDM::Diagnosis";
    a name that is a System type — QDM::Code — is that System value), `element-keys` (an element's
    keys in order: `code` under `dataElementCodes` else `code`, `id` else mongoose's `_id`; a
    single-valued element written as a list is its first item, while a retrieve's code filter sees
    every item — `node-property-all`, cqm-models' getCode), `code-system-prefix` (bare OIDs read as
    `urn:oid:`), and `profiles` (a record of class B is the model's NegativeB/PositiveB when
    `negationRationale` is present/absent — cqm-models' getByProfile). Records answer retrieves of
    their superclasses. Robustness the data needed: DateTimes with a `+0000` offset; a record of a
    class the model version lacks, where a System type is declared, read as that type (QDM 5.5's
    DiagnosisComponent where 5.3 declares a Code; a Code written as an object holding its code object).
    run.rkt: `valuesets->terminology` takes cqm-models value sets (`{oid, concepts}`, also as one JSON
    array); `resources->data` takes a cqm-models patient document; `read-json-files` takes an array
    file's objects. `cqm.rkt`: `cqm-patient-records`, `cqm-measure-period`, `cqm-measure-populations`
    (proportion, ratio, CV, cohort; patient- or episode-based; strata; CV observations over
    MSRPOPL−MSRPOPLEX in episode order; ratio observations one per observation per IPP episode, null
    outside its population). `rlib-call` (interp.rkt) applies a library function to values.
    `load-runtime-library` translates with `compile-library/partial`: a definition that fails to
    translate raises its error when evaluated, and the rest of the library runs (the reference
    translator's recovery leaves Null there; an error is more honest). `raco cql … --parameter
    "name=<CQL expression>"`.
    `tests/qdm-elm-corpus-test.rkt`: cqm-execution's 42 fixture libraries (Apache-2.0), 41 compile,
    555/723 ELM-equal (the reference ELM is from older translators; 559 since the 2026-11-13 pass). `tests/qdm-measure-test.rkt`: 33
    patients of 19 measures; all 31 of cqm-execution's own enabled assertions hold (transcribed with
    their line numbers); 16/26 agree with the stored expectedValues, the 10 named (QDM 5.3 measures
    reading principalDiagnosis over 5.5 data — cqm-execution disables those tests; stale observations;
    a stored stratum the data contradict; a definition the reference translator could not translate).
  Held to: the FHIR snapshot of every engine outcome (6300) unchanged; the FHIR ELM corpus 770 (+1, the
  DateFrom precision); the HL7 suite 1820/1823.

- **Documentation for users and agents** (2026-11-08; the pattern for the family's languages, see the
  main repo's CLAUDE.md). `guide.md` is the language for agents — cheat sheet, worked example,
  running it, the data models, common problems — provided by `cql/workspace` as `guide` (fhir-mcp's
  `learn://cql`); `tests/guide-test.rkt` translates every ```cql block (with the bundled libraries)
  and checks the claims (the worked example's answer; the choice-timing trap: `O.effective during P`
  is null for an `effectiveDateTime`, as the reference translator casts the choice to Period — the
  guide's first cheat sheet had that very bug, which is why its claims are tested).
  `.claude/skills/cql/SKILL.md` is the workflow without MCP (every command in it was run).
  `scribblings/cql.scrbl` is the manual; `tests/docs-test.rkt` renders it and fails on a broken
  reference to its own sections or `cql/…` bindings (it once stopped reading at a `|` inside
  `@racket`, unnoticed). Writing them fixed: the CLI and a `#lang cql` module now find includes
  beside the file, then the bundled libraries (`directory-resolver`; a module that included
  FHIRHelpers could not run before); `cql-value` (a CQL expression's value, for parameters) backs
  `--parameter`.


- **Claude as the user** (2026-11-09; the main repo's CLAUDE.md). `compile-library/diagnostics`
  returns warnings beside the errors (`warn!`, positioned at the definition): the choice-timing trap
  (`O.effective during P` reads only the Period member — null for an effectiveDateTime) says which
  member to cast to; guide-test pins the warning at its line. Unknown identifiers and functions
  suggest the nearest names (`ctype->string` prints types as CQL writes them).

- **Translated when it compiles** (2026-11-09): the `#lang cql` reader translates every definition
  (includes beside the file, then bundled): an error fails `raco make` at its define, warnings print.
  A module's `evaluate`/`results` raise an `exn:fail` (positioned when the error knows where) instead
  of the raw `cql-error` struct. `render` prints a model's data (a FHIR Quantity, a resource) as JSON.
  guide.md has the latest-value-per-patient recipe, tested.

- **New users, round 3** (2026-11-09): `current-evaluation-time` (cql/value; a DateTime string or a
  moment) is what `Now()`/`Today()` read when set — `evaluate #:now`, `raco cql --now`; `evaluate
  #:define name` answers one define, a missing name with the nearest; a terminology reference to a
  codesystem/code the library does not define is a translation error at its definition (`known-term`;
  the TCK, ELM, eCQM and QDM corpora are unchanged by it). `tests/module-test.rkt`.

- **New users, round 4** (2026-11-09): ad-hoc workspace queries include the workspace's libraries by
  name and report their translation error about the query text (`query-includes`, `query-error`);
  `Combine` joins model primitives by their scalar value (`scalar-of`; the reference translator would
  convert the list elements in the ELM — ours does not yet); the latest-value recipe gained
  `Latest Number`/`Latest Unit`/`Name`, tested.

- **New users, round 6** (2026-11-09): an unknown qualified name suggests the nearest of that library's
  names as written (`` `Diabetes."Latest Value"` ``); a call to a function an included library lacks is
  `unknown function Lib.F (did you mean …)`, not "no overload … matches"; the recipe has "No HbA1c".

- **New users, round 7** (2026-11-10): the workspace's `explain` leaves out a define's `retrieves`
  and `uses` when it has none.

- **New users, round 9** (2026-11-10): `Take`/`Skip` with one argument (a query that read `, 2` as a
  second sort item) is an error that says to parenthesize the query, not a `cadr` crash; guide.md has
  recipe variations (a window, the last two, their mean), tested; explain's `of-type` is `patientHas`.

- **New users, round 10** (2026-11-10): the workspace's `explain` names a retrieve's code filter by its
  codes (`code ~ http://loinc.org|4548-4`, the codes evaluated with `rlib-eval`); guide.md shows a
  `#lang cql` file and the error Racket gives without the line.

- **New users, round 12** (2026-11-10): guide.md's latest-value recipe says how to adapt it to another lab
  (code, comparison, units) and gives the yes/no table a person reads (SQL over the run).

- **New users, round 15** (2026-11-10): a translation error about a name (`unknown function
  'AgeInYear'`, `unknown identifier 'Foo'`) is positioned at the name inside its definition, not at
  `define` (`at-the-name` in error.rkt, from the library text: `raco cql`, the `#lang cql` reader,
  support's diagnostics, the workspace's artifacts); `raco cql --now` takes a date.
  `tests/name-position-test.rkt`.

- **New users, round 16** (2026-11-10): the latest-value recipe has `"Above 9"` (`never tested`/`yes`/`no`,
  the table a person reads, from the library — no SQL CASE); guide-test checks it both ways. `#:now`
  takes a date in the guide's words too.

- **New users, round 17** (2026-11-10): a workspace run lists patients in id order, and a define answering a
  few texts (at most six, besides nulls) is tallied by text (`tally`), not as `other`.

- **New users, round 18** (2026-11-10): a day its month lacks is no date — `@1940-02-30` is a translation
  error at its define (`calendar-day`, compile.rkt), `Date(1940, 2, 30)` a run-time error
  (`check-date-parts`), `ToDate('1940-02-30')` null (`on-calendar`); guide.md has `Ever Above 9`.
  `tests/calendar-test.rkt`. TCK 1820/1823 unchanged.

- **New users, round 19** (2026-11-10): a workspace run summarises a define answering numbers by
  `numbers`/`min`/`max`/`mean` (`tally`); `cql-null` prints as `#<cql:null>` (value.rkt).

- **New users, round 21** (2026-11-11): a model value meeting a System operator when the library does not
  include the library that converts it (`Patient.gender = 'female'` without FHIRHelpers) is a
  translation error naming the include (`to-system*`, compile.rkt); it compared the raw FHIR value and
  answered false for a female patient. Inside the converting library itself nothing is said; the version
  in the message is the model's (model-neutral). `AgeInYears()` needs no include. `tests/helpers-test.rkt`.

- **New users, round 22** (2026-11-11): a workspace run summarises a define answering Quantities by
  `quantities`/`min`/`max`/`mean` and `unit` (`tally`); the latest-value recipe has `Ever Above 9` beside
  `Above 9`, tested both ways.

- **New users, round 23** (2026-11-11): `current-evaluation-time` given something that is not a date or a
  DateTime is a one-line user error; the recipe's `Latest Result` (value and unit as text) replaces
  `Latest Unit`; the workspace's `explain` explains each define once (`explained: "above"`).

- **New users, round 25** (2026-11-11): `current-evaluation-time` given something that is not a date says
  how to write one (`write it as 2026-01-01, or 2026-01-01T12:00:00Z`).


- **New users, round 30** (2026-11-11): a Quantity literal's unit is UCUM or a calendar word, else a
  translation error at its define with what to write (`ucum-unit` in compile.rkt, through fhirpath/ucum's
  `ucum-valid?`/`ucum-suggestion`): `'mL/min/1.73m2'` translated clean and every comparison with it was
  null. The latest-value recipe's `Above 9` says `unknown` for a null comparison (it said `no`).
  TCK 1820/1823 unchanged. guide-test checks both.

- **New users, round 31** (2026-11-11): a workspace run's summary has `notes` naming a define null for
  every patient, with the quantity units its text compares with (`all-null-notes`,
  `define-quantity-units`); guide.md lists the recipe's HbA1c-named defines to rename for another lab.

- **A library states what it needs** (2026-11-13): `requirements.rkt` (`library-requirements`, pure
  over the ELM as JSON) reads a translated library's includes, codesystems and valuesets as
  `depends-on` relatedArtifacts and its retrieves as DataRequirements (type, templateId as profile,
  the code filter by value set or by the code a CodeRef names; statements in order, a node's keys
  by name, so the answer is deterministic). The workspace's Library resource carries them when the
  library translates (`library-resource … elm`); an included library's canonical is the
  workspace's for a workspace file, a stored Library's url, else `<the model's url>/Library/<name>`
  (model-neutral: `http://hl7.org/fhir/Library/FHIRHelpers`). fhir-mcp's dependency tracing and
  `$data-requirements` read them from the resource.

- **New users, round 32** (2026-11-12): a non-UCUM unit's translation error is at the quoted unit
  (`at-the-name` reads `'<u>' is not a UCUM unit`); `mEq/L` suggests `meq/L` (fhirpath/ucum's spellings).
  `tests/name-position-test.rkt`.

- **A subject the data does not hold** (2026-11-13): `evaluate-measure #:subject "Patient/nobody"` is
  a `not-found` operation error; it answered an individual MeasureReport of zeros, which read as
  "evaluated, not in the initial population". `tests/measure-operation-test.rkt`.

- **Quality, performance and spec alignment pass** (2026-11-13). Held to a dump of everything the
  repository produces over its corpora (the ELM, errors and warnings of the 172 corpus libraries; the
  ELM and value of the HL7 suite's 3,608 expressions and outputs; every define of the eCQMs over the
  76 patients; the QI-Core and QDM measure cases): every value, error, warning and population is the
  one it was; the ELM changed only where it is said below. Tests 713 -> 850.
  - **The ELM, aligned with the reference translator** (each shape pinned in
    `tests/elm-shape-test.rkt`; FHIR corpus 770 -> 786/803, QI-Core 1854 -> 1932/2144, QDM 555 ->
    559/723). A union chain of seven or more operands was regrouped a second time on the way down
    (`regrouped`, a weak table marking only the top node): a chain is now made a UnionTree once
    (`union-tree`, `compile-union`, `union-nodes`). `"VS" contains x` compiled to Contains(ValueSetRef, x)
    and FAILED when run ("In: not a list or interval"): it is InValueSet, the value set also as
    `valuesetExpression` (`compile-membership`, `elm-in-valueset`'s `as-expression?`). Expand and
    Collapse are binary (a Null `per`, `with-default-operands`); a point beside an interval under an
    operator that relates intervals is `if P is null then null else Interval[P, P]`
    (`point->interval`); `/` converts Integer and Long operands (ToDecimal); a multi-source query
    without a return returns, distinct, the Tuple of its aliases; an aggregate's accumulator is a
    QueryLetRef; list elements meet at one type as if/case branches do, and `List<T> { … }` holds Ts
    (`cql-typed-list`: the type was dropped); branches of different types meet at their choice, each
    cast to it (`branch-choice`; not among tuples); a choice among Coalesce's arguments is read through
    the member that converts; Combine's list of model strings is converted item by item; Skip, Take
    and Tail are Slices, function or method (`slice`: ELM has no operators of those names — the
    interpreter's are gone, a null count takes nothing either way; a NEGATIVE count is now Slice's
    index from the end, as the HL7 suite defines Slice, where `Take(X, -1)` was empty and
    `Skip(X, -1)` everything — the specification's prose says empty for both).
  - **The ELM JSON, aligned with the schema** (elm/json.rkt): a Quantity's `value` is a JSON number
    (`decimal-json`; the lexeme only where no double holds it — the corpus comparison's number
    normalisation had hidden the string); a Ratio's parts carry no `type`; an operator without
    operands has no `operand` element (`Today`); a Query's `aggregate` clause is written (it was
    dropped: an aggregating query read, in JSON, as one returning its rows).
  - **A unit is a string or a calendar word** (cql.g4's `unit`): `5 mg` was read as `5 'mg'`; it is a
    parse error at the word (`quantity-unit`, `exn:fail:bare-unit`, `bare-unit-token`). guide.md's
    common problems has it, guide-test checks it.
  - **The corpus report says what differs** (`tests/elm-corpus-harness.rkt`): a mismatch is classified
    by the nodes at its first difference (`difference`, `node-name`: `Union | Retrieve`,
    `FunctionRef:ToValue | Property.performed`), keys compared in name order; it was the JSON path.
    Not held, with the reason in the harness: an empty String literal's `value`, a Ratio's parts'
    `type`, the order of a ChoiceTypeSpecifier's choices (the reference's is a Java HashSet's
    iteration order: the bucket of each class name's hash — it fits the six pairs checked).
  - **Parsing** (parser/parse.rkt; it was 95% of translating: 60 µs a token, quadratic in a list's
    elements — until the descent reader, 2026-11-14, below). A definition is parsed once (`chunk-cache`, keyed by its tokens' types and values:
    `chunk-key`, `parsed-chunk`; each use gets fresh definition structs over the shared bodies, so
    each keeps its own position): FHIRHelpers 555 ms, then 8 ms after an edit to one definition or
    under another source name; the QI-Core corpus 16.4 -> 12.5 s. A definition that is one long list
    is parsed element by element (`parse-long-list`, lists of 50 elements and more; any element that
    fails is left to the whole parse, so errors are unchanged): OpioidData's 1,000 tuples 27 -> 5 s,
    the QDM corpus 29.3 -> 6.9 s. The three caches are bounded (`cached`: emptied at their limit) —
    a language server parsed every keystroke's text into a table that only grew.
  - **Translating** (compile.rkt; QI-Core corpus 620 -> 390 ms): `ctype->elm-name` built three regexps
    per type name (a fifth of the time); `parse-mapping` is memoised (mapping.rkt); `make-lctx`'s
    overloads were appended quadratically.
  - **A stale translation, fixed** (run.rkt `translation`, `include-closure`, `same-libraries?`): the
    compiled ELM was cached by the library's AST alone, so in a long-lived process an included
    library edited between two runs left the includer running ELM typed by the old one (a call kept
    naming F(Integer) after the argument became a Decimal). It is reused while the include closure
    is the same objects. workspace.rkt's `built-models` kept a model per edit of a logical model.
  - **Quality**: one reading of a model's conversion (`conversion`, `type-conversion`, `converted`:
    it was written three times), `member-spec`, `assemble/collecting` (the accumulating compiles'
    shared half), one list of calendar units, `system-ops` without its repeated keys, no `set!` of a
    parameter; workspace.rkt's Tally stated and split (`tally`, `number-tally`, `basic-tally`);
    error.rkt's `at-the-name` as `mentioned`, `definition-body`, `line+column`, with the tests it
    lacked; requirements.rkt's code filter written once; interp.rkt's `in-library`/`rlib-env`,
    `run-library` without its dead table; 50 unused imports; stale comments (tests/run.rkt, the
    "reduced Query shape" note, the "Deferred CQL slices" list above).
  - **Decided against / left** (TESTING.md and the manual's Limits say the user-facing ones):
    `[MedicationRequest: "VS"]` followed through a `medicationReference` — the reference translator
    unites the retrieve with `[T] MR with [Medication] M such that M.id = Last(Split(MR.medication.reference, '/'))
    and M.code in "VS"`. Written, model-neutral (a representation setting, `code-references`), and
    measured: QI-Core +28 definitions, FHIR +1 — and one MADiE case (Controlling High Blood Pressure,
    `DENEXPass DementiaMedAsReferenceCQLIT412`) then answers the exclusion its NAME expects and its
    stored report does not (the report was recorded by an engine that did not follow the reference).
    Lowering 188/190 is the owner's call, so it is not in. What it takes: FHIR's representation
    declaring `(code-references ("medication" . "Medication"))`; in `compile-retrieve`, for such an
    element whose choice has a member with a `reference`, the Union with that query (a mapping model
    reads `id.value` and `medication.reference.value`, FHIR converts with FHIRHelpers.ToString; a
    code filter is `Equivalent(ToConcept(M.code), ToConcept(code))`); and the corpus harness comparing
    fhir.cqf.common and CQF Measures 5.0.0, whose translator predates it, without the query.
    A UsingDef's `version` for a mapping model (the reference
    writes the ModelInfo's targetVersion, i.e. none; the runtime reads ours to find the model);
    `includes.path` and `identifier.system` with a namespace (the translator's options, not the
    library's text); a property of a choice of resources resolved per member; `collapse … per`;
    Round/Ln/Ceiling over Integers (Decimal-only in the reference: no corpus evidence); a warning
    when the data's FHIR version is not the library's (FHIR JSON does not state its version; a
    workspace already refuses the mismatch).

- **Read by descent, held to the grammar** (2026-11-14; superseded on 2026-12-07 — descent reads
  every text and brag is loaded by the tests alone: "The parser that runs is written by hand", at
  the end. What follows is as it was then). The owner: keep brag "for testing since it
  helps tie the implementation to the published antlr grammar". So `parser/grammar.rkt` (brag, the
  port of cql.g4) stays the definition of CQL text, and `parser/descent.rkt` (`descend-library`)
  reads it fast: recursive descent over a chunk's tokens, rule by rule, producing EXACTLY the datum
  `g:parse-to-datum` would (rule names, `/` cuts, `@` splices, the closed/-open cascade), so the
  lowering, the chunk cache and the definition splitting are unchanged. It only ever ACCEPTS: on a
  token it does not expect it answers #f and parse.rkt (`read-datum`, `parse-chunk`) hands the same
  tokens to brag, whose datum or positioned error is the one returned — every syntax error is still
  brag's. Where the grammar reads a text two ways brag's choice is its own, and descent leaves the
  text to it (the header of descent.rkt lists each, with the two readings): a query whose clause an
  enclosing query's tail could take (the cursor's `tail?` flag), a comma that may be a query's (let
  items, sort items, `from` sources) or the enclosing list's/tuple's (the `comma` flag: #f, 'list,
  'keyed), `distinct`/`flatten` before a bare query, `return distinct`, a number before
  `as`/`is`/`in`/`contains`/`code`/`concept` unless an operand follows, `in`/`contains` before
  `+`/`-`, `Code 'x' from A.B`, `minimum System.Decimal`, `duration/difference in … between A and B`
  with an operator after B, `starts`/`ends` before an offset without `or less`/`or more`. The
  generated inputs found three of those (the datum differed from brag's) before they were refused:
  the `between` term, the dotted `minimum` type, a let item where a tuple element could stand.
  `parse-cql/brag`, `parse-cql-expr/brag` (brag alone, with caches of their own: each cache is a pair
  of tables) and `current-brag-reader` are exported for the test. `parse-long-list` stays: it is
  only reached for a long list descent leaves to brag (none in the corpora).
  `tests/descent-test.rkt` holds the two to the same Outcome: at the seam, every distinct definition
  chunk of every library the repository holds (the ELM, QI-Core, QDM and eCQM corpora, libraries/,
  examples/, guide.md's blocks: 4,516) gives brag's datum exactly — descent reads 4,474 of the 4,511
  brag reads; whole libraries through `parse-cql` (184), every HL7 suite expression and output (2,161
  distinct; descent reads all 2,160 the grammar reads), 3,000 generated expressions, 600 generated
  libraries and 3,000 token soups (seeded): 0 disagreements. A planted bug (between-tail's operands
  swapped) fails it in five of the six groups. Measured (same machine, medians of 3, wall time with
  the process start): `raco cql --tck` 9.2 -> 0.9 s; tests/elm-corpus-test 7.6 -> 2.0 s;
  qicore-elm-corpus-test 23.6 -> 3.4 s; qdm-elm-corpus-test 12.6 -> 2.0 s; FHIRHelpers parsed cold
  624 -> 14 ms; OpioidData's 93,000-token list 7.5 s -> 150 ms; all 187 .cql files 36.9 -> 2.1 s;
  tests/bench.rkt 14.5 -> 4.3 s; `raco test .` 155 -> 149 s (the descent test itself
  ~85 s of it: brag reads every chunk once there). Floors unchanged: TCK 1820/1823, ELM 786/803,
  QI-Core 1932/2144 and 188/190, QDM 559/723, 31/31, 16/26, eCQM 71/76.

- **File names every system can hold** (2026-11-25): two vendored QDM patients were named with
  `<` and `>` (cqm-execution's own names), and Windows holds no such file: the repository could
  not be checked out or installed there (the first Windows build of the family stopped at it).
  They are `Dependency_lt_60daysSB4_DENEXPop_gt_18StratPass.json` and
  `Therapy_lt_14DaysDx_NUMERPop1_13-18Pass.json` now, contents unchanged; `tests/vendor/qdm/
  SOURCE.txt` says so and `extract.py` writes those names. A vendored file's NAME is the one thing
  that may differ from its source, and only for this reason.

- **A run's translation error at the name** (2026-11-28): `workspace.rkt`'s `prepare` raised a
  library's translation error without its text, so `at-the-name` never ran and the error was at
  the define's first column (`Bad.cql:2:1` for `define A: Lst(1)`); it is `2:11`, as `raco cql`
  says it. Found from Python (fhir-api's `run`, a notebook's `%%cql`). The workspace test has it.

- **Found from Python: a run over many patients, a misspelt element, an inline Coding** (2026-11-28;
  the main repo's CLAUDE.md, "The Python client, third pass"). Held to: every suite (940 tests), the
  floors where they were (ELM 786/803, QI-Core 1932/2144, QDM 559/723, eCQM 71/76, TCK 1820/1823).
  - **A class's records are sorted to their patients once a run** (run.rkt `patients-data`,
    `scope-records`, `scope-ref`, `patient-reach`; workspace.rkt's `prepare` uses it). A workspace
    run made a `patient-data` for each patient, and each held EVERY record of a class to that
    patient by walking its references: 200 patients and 1,000 observations were 200,000 walks,
    1.4 s of a 1.4 s run (7 ms a patient, where the engine takes 0.3). A Scope is a class's
    records by the patient each is in the context of (and those that are everyone's), in the
    records' order; `patient-data` is one patient of it, `in-patient-context` the same reading
    (`patient-reach`: 'everyone, or the patients a record names). The same run: 16 ms. run.rkt's
    test holds `patients-data` to the definition (each record held to each patient) for records
    naming one patient, two, nobody, another type, by an absolute url and by a bare id.
  - **An element its class does not have is a translation error at the element** (compile.rkt
    `no-element!`, `class-element-names`; error.rkt `mentioned`). `Patient.gendr`, `O.statu` in a
    query and `Patient.name.famly` translated and answered null (or nothing) for every patient:
    the one language of the family in which a misspelt element said nothing. Now `Patient has no
    element 'gendr' (did you mean `gender`?)`, as the reference translator refuses it ("Member
    gendr not found for type Patient"). Decided only for a class the model holds (not Any, a
    choice, a tuple, an element the model maps): none of the 172 published libraries of the
    corpora has one. `tests/unknown-element-test.rkt`.
  - **An instance of a model's class** (`FHIR.Coding { system: FHIR.uri { value: … } }`). A
    property of one read as null (interp.rkt `property-step` had no clause for `cql-obj`), so
    FHIRHelpers made a Concept of no code from a well-written Coding and a retrieve filtered by
    it found nothing; and a System value given for an element that is a class of the model
    (`Coding { system: 'http://loinc.org' }`) was taken as it stood. The first is read now; the
    second is a translation error that says what to write (compile.rkt
    `system-value-for-model-element?`, `unfit-element-message`: `Coding.system is a uri, but the
    value given is a String: write system: uri { value: … }`, positioned at the element), as the
    reference refuses it — a model's conversions go from its types to System's, not back.
    `render` prints such an instance as its selector writes it (it was a Racket struct).
    guide.md's common problems have both; `tests/instance-test.rkt`.

- **A built module runs from the translation its build made** (2026-11-29; the main repo's CLAUDE.md,
  "Modules that keep what their build computed"). A `#lang cql` module was translated three times:
  by the reader (to check it, the result thrown away), when the module was loaded, and again at its
  first `evaluate` (run.rkt translated from the AST, not from the module's `elm`). Now once, when it
  is built:
  - **lang/reader.rkt** emits `(cql-library-form ast text elm ((name version elm) …) (file …))`: the
    library's translation, the translation of every library its includes reach (run.rkt
    `library-translation`: each (name, version) asked for once, translated as a run translates it —
    `compile-library/partial`), and the files those were read from (`library-file`: beside the
    file, else bundled).
  - **base.rkt** keeps the translations as literals in the compiled module (`shared-translation`:
    equal translations are one object in a process, so two modules that each keep FHIRHelpers run
    one copy), registers the files with the compilation manager (`register-external-file`, at
    expansion: `raco make` rebuilds the module when an included file changes — its `.dep` lists them),
    and `evaluate` is `evaluate-translated`. The module no longer requires the translator.
  - **run.rkt** is linking apart from translating: `link` (an ELM library and what answers each of
    its includes -> the runtime library; the includes are read from the ELM's own `includes`),
    under `load-runtime-library` (from text: `translator`, the old `compile1`) and
    `link-runtime-library` (from kept translations). The parser and the translator are loaded when
    a text is first read or translated (`lazy-require`; `current-library-resolver` lives in
    resolver.rkt so the runner names it without them).
  `tests/kept-translation-test.rkt`: every definition of the four eCQMs over the 76 patients, from
  text and from kept translations (written out and read back): 2,051, 0 differ; a built module
  loads with neither `cql/compile` nor `cql/parser/parse` declared, names its included files as
  dependencies, and is built again when one changes. Measured (one machine, best of 5, whole
  process): a program that only runs a small library 474 -> 302 ms; a measure library with eight
  included libraries loads in 8 ms (130-150) and its first `evaluate` takes 36 ms (51); its
  compiled file is 138 KB (49). Staleness is Racket's own: a program run over compiled files without
  `raco make` runs what was last built (consistently: the module holds its includes' translations
  too). The bundled FHIRHelpers was still parsed and translated in every process that ran CQL
  from TEXT: since the same day it is translated when the engine is built (below, "The libraries
  the engine ships").

- **The grammar's parser loads when a chunk needs it** (2026-11-29; since 2026-12-07 no program
  loads it at all): parser/parse.rkt required
  brag's parser of grammar.rkt with the module, though descent reads all but a few forms and
  every text without a mistake in them: 76 ms of each process that reads CQL text (`raco cql`,
  the workspace, fhir-api). It is `lazy-require`d (`g:parse-to-datum`), as fhirpath's is; the two
  bundled FHIRHelpers parse without it. Found measuring what precompiling the bundled FHIRHelpers
  would save (parse 11 ms + translation, about 25 ms a process): not built then ("a second
  kept form and its staleness rules"); built the same day, the owner's way — no second form is
  STORED (next).

- **The libraries the engine ships are translated when the engine is built** (2026-11-29; the
  owner: "FHIRHelpers could be precompiled in the engine … No need for it to be stored as ELM or
  CQL? Just the source can be. I want to do a pass on the quality of the implementation of this
  idea"). `libraries/*.cql` are the only source in the repository. **bundled.rkt** (new) holds a
  macro, `translated-libraries`, that parses and translates each file it names WHILE bundled.rkt
  IS COMPILED — it loads the parser and the translator with `dynamic-require` inside the macro,
  so a program that loads the engine declares neither — registers each `.cql` with the
  compilation manager (an edit rebuilds the engine's module; the parser and the translator are
  its build's dependencies, recorded by the manager), fails the build on a file that does not
  parse or a definition that does not translate, and leaves in the compiled module the two forms
  of each library as bytes (racket/fasl), read back the first time one is asked for and the same
  object ever after: `bundled-library` (the AST: an includer is typed by it), `bundled-elm` (what
  runs), `bundled-file`. Its test is the law: what the build kept is what the source parses and
  translates to now, for every `.cql` file of `libraries/` (which catches the one thing the
  build cannot name: a regenerated ModelInfo).
  - **run.rkt**: `bundled-library` answers the engine's object and remembers its kept translation
    as its translation (`compiled-libraries`, with the include closure among the shipped
    libraries — `include-closure` is a function of the resolver now), so `translator` answers it
    for every resolver and translates nothing; `link-runtime-library` finds an include that is
    not among a module's kept ones in the engine (`bundled-elm`); `library-translation` leaves a
    shipped library out of what a `#lang cql` module keeps (told by identity: a shipped library is
    the same object whoever asks) and still lists its `.cql` as the module's dependency (the
    module's own translation was typed by it). A `FHIRHelpers.cql` BESIDE a file takes the
    shipped one's place, as before, and is then kept by the module. `file-beside` is the one
    reading of "<Name>.cql in the directory"; `library-file`, `bundled-file`'s directory scan and
    `shared-translation` are gone (the last interned equal translations so that modules which
    each kept FHIRHelpers ran one copy: none keeps it now).
  - **lang/reader.rkt** reads the includes once (one resolver for the checked translation and
    for `library-translation`); **base.rkt** lost the branches for "no form" (an empty file is
    an empty library: the reader always writes one), writes `elm-json` when it is first asked
    for (`define-forced`; it was written at every load), and takes `define-forced` and
    `define-reader-form` from `fhir/lang/kept`, the foundation's one statement of the rule the
    four module languages follow (with the helpers their build tests share: `(submod
    fhir/lang/kept testing)`).
  Measured (one machine, back to back): including FHIRHelpers in a process that has the
  translator loaded 19.5 -> 2.7 ms; a `#lang cql` module that includes it is 33 KB compiled (58)
  and loads and runs in the same time (the kept translation was a literal of the module, it is a
  read of the engine's bytes: about 1 ms either way); `raco cql` over a small library 567 ->
  551-561 ms, inside the noise of a process start. So this is the right shape more than a
  speed-up: one stored form, and no process translates the helpers.
  "As native code": what is kept is the translated library (ELM) inside the engine's compiled
  file, run by the same closure-compiling evaluator as any library. Machine code for each CQL
  function would need an ELM -> Racket generator (a third evaluator to hold equal to two).
  Measured, to size it: a call of `FHIRHelpers.ToString` costs about 2 µs over the comparison
  it serves (4.9 against 2.8 µs for `Patient.gender = 'female'`), `ToConcept` about 8 µs a
  record. Not built. Suite 950 -> 981 tests; every floor where it was.

- **FHIR R5 and R6: models made from the core packages** (2026-12-02; the owner: "Can I get FHIR r6
  to work with mapping language cql and the agent workspace?"). The reference translator ships a
  FHIR ModelInfo for 4.0.1 and none later (asked of cqframework's repository that day: no 5.0.0 or
  6.0.0 document), so there is nothing to vendor. A FHIR ModelInfo is itself generated from a
  release's StructureDefinitions, and `model/core-package.rkt` (`core-package->form`) does that for
  any release, by the rules the 4.0.1 document shows: a class per type (a backbone element a class
  named by its path, a `contentReference` the class it names), element types (a choice, a list, a
  Quantity profiled SimpleQuantity), a primitive's `value` as its System type, retrievability,
  the Patient/Practitioner/Encounter/Device/RelatedPerson compartments from the package's
  CompartmentDefinitions (each parameter as the element paths its SearchParameter walks), the
  FHIRHelpers conversions. Two things are not in a core package: the primary code paths (taken from
  the 4.0.1 document for a class of the same name while its element is still there, through
  `.concept` where the element became a CodeableReference — `MedicationRequest`: `medication.concept`
  —; `code` or `type` for a new class that has one holding codes) and the reference's classes for
  required value sets (`FHIR.AdministrativeGender`, 247 of them), which are NOT made: such an
  element is `FHIR.code`. That is the one stated departure.
  - **The generator's oracle** (`tests/core-model-test.rkt`): made from the R4 core package, the
    model is the reference's 4.0.1 document — the same 684 classes, and for each the same base,
    identifier, primary code path, retrievability and elements in order (value-set classes read as
    `code`); the same conversions plus one for each primitive that narrows another; the same
    compartment paths but for eleven classes, each the reference's own slip (nine: a fragment of a
    FHIRPath filter as the key, `where(resolve() is Patient)`; two: one path of a parameter's
    four). First measured 624 of 684 classes the same; the differences were this generator's
    (the code-path fallback applied to classes 4.0.1 gives none, `Extension.url` as text, the
    compartment key) and were fixed against the document.
  - **Shipped**: `model/fhir-5.0.0.rktd` (863 classes), `model/fhir-6.0.0-ballot4.rktd` (710), listed
    in `models.rktd` with FHIR's one representation; `libraries/FHIRHelpers-5.0.0.cql` and
    `-6.0.0-ballot4.cql` (4.0.1's, its `using` changed, a conversion per primitive — integer64 is
    `ToLong` —, without the value-set ToString overloads; translated when the engine is built, as
    every shipped library). The test holds each shipped file to what the generator makes from the
    installed core package.
  - **`using FHIR` with no version still means 4.0.1** (`models.rktd`'s `default` flag,
    `default-versions` in modelinfo.rkt): the registry answered the newest version of a name, which
    would now be the ballot. A mapping model's target, found by url, is still 4.0.1 (listed first).
  - **The workspace** (`workspace.rkt` `fhir-model-version`, `model-of-workspace?`): a workspace's
    data is read by the model of its release (R4: 4.0.1, R5: 5.0.0, R6: 6.0.0-ballot4); an ad-hoc
    query is wrapped with that `using` and that FHIRHelpers; a library over another FHIR version
    is told at its `using` line which one reads the workspace (it used to say CQL runs against
    4.0.1 only, for every R5 workspace).
  - `modelinfo.rkt` exports `search-path->paths` (the generator states compartment paths with it).
  - What is NOT held: the ELM of an R5 or R6 library against a reference translator's (none has a
    model), measures (none are published for these versions). The engine, the 4.0.1 model and
    every corpus are untouched: TCK 1820/1823, ELM 786/803, QI-Core 1932/2144 and 188/190, QDM
    559/723, eCQM 71/76; suite 981 -> 1,006 tests.


- **A measure over a store, in every version** (2026-12-02; the main repo's CLAUDE.md, "Every
  version from every route"). `measure.rkt`'s `include-resolver` finds a shipped library (FHIRHelpers
  of each version) when the data source holds none, as every other route does: a measure evaluated
  from `raco fhir-server evaluate-measure` failed with "library FHIRHelpers not found". Its report
  writes the score where the release in force has it (`score-key`: R4's `measureScore`, from R5 on
  the choice `measureScoreQuantity`): it was R4's shape under every version. `workspace.rkt`'s
  `fhir-model-version` and `model/core-package.rkt`'s core package come from `fhir/release`.

- **A population at scale** (2026-12-04; the owner, after fhir-examples' comparison with fhir4ds,
  `compare/fhir4ds/RESULTS.md`: "I think I can even make my cql engine faster to beat the fhir4ds
  one"). Measured first: on Breast Cancer Screening over 11,600 patients cql took 6.63 s on one
  thread, fhir4ds (CQL as SQL in DuckDB, four cores) 4.28 s. Profiled, a third of cql's time was
  work that depends only on the library, done again for every patient. Now, behaviour held by every
  gate (TCK 1820/1823, QI-Core 188/190, eCQM 71/76, evaluator and kept-translation 0 differ, QDM,
  the workspace, fhir-server's measure server 60/65):
  - **`library-linker`** (run.rkt): the library over each data given, translating, finding each
    include's library, the main library's parameter defaults and one table of value-set members
    (`runtime #:vocabularies`, shared by the runtimes it makes) worked out once.
    `load-runtime-library` and `link-runtime-library` are one use of it; `$evaluate-measure`
    (measure.rkt) and the workspace's run (workspace.rkt) link each patient with one.
  - **A runtime library's tables are made when asked** (interp.rkt `lazy-table`, `table-ref`):
    a definition's, parameter's or term's promise is made the first time its name is looked up
    (library-tables indexes them by name, once a library), not every one of every included
    library for every patient. A link: 0.05 -> 0.027 ms.
  - **The model's answers are remembered** (model/modelinfo.rkt): `model-element-type`,
    `model-relationships` (it re-parsed each relationship's search path for every record) and
    `model-required-models`, per model — an answer of none only once the models it builds on are
    all found (one registered later could change it). A retrieve's `{url}Type` is read once a
    string (interp.rkt `type-reference`).
  - **`cql/population`** (new): `population-populations spec patients #:workers n` — a proportion
    measure's populations for every patient, on worker processes (fhir/parallel's pool; patients
    sent 64 to a message), the Spec plain data each worker reads once (the Measure, the library's
    name and directory, a value-set directory, parameters as CQL text, the offset). With one
    worker it runs here. `tests/population-test.rkt`: Breast's 58 cases here and on two workers
    are the one-patient route's answers and every case's MeasureReport.
  Measured again (fhir-examples' comparison, all four measures): Breast 6.63 -> 4.31 s on one
  thread, 2.53 s on four workers (their start and each translating the libraries inside the
  time), against fhir4ds's 4.28; Cervical 1.62 against 1.96, Diabetes 2.66 against 4.96; every
  copy right. What a worker run still pays: about 0.85 s to start four workers, and the parent
  writing every patient's records as fasl (0.36 s for 11,600), one thread. Not done: a worker
  reading its patients itself (from a directory or a store) instead of being sent them.
  `resources->data` (what a worker scopes each patient's records with) finds the patient and makes
  its "is this record theirs" test once a model, not once a class asked (11,600 patients: 5.0 ->
  4.2 s, the sorted route `patients-data` 3.8-4.1). Parallel threads (`thread #:pool 'own`) were
  tried in place of processes and lose: two threads no faster than one, four six times slower —
  one heap, so the evaluator's allocation and the shared caches serialise them. Use processes.
  **What a patient's evaluation costs** (2026-12-05; the owner asked whether macros or fewer
  objects would help, the garbage collector in mind). Measured first, Breast's 11,600 patients one
  at a time in one process: garbage collection is 1-2% of the time (about 260 KB allocated a
  patient, nearly all of it short-lived), so allocation is not what limits a process — it is what
  limits parallel threads, which share one heap. The time is look-ups the library already fixes,
  made again at run time: a definition, parameter or term found by its name (an equal-hash of a
  string) at every use, a retrieve's model found from its `{url}Type` text, a choice element's JSON
  keys made by appending strings and interning a symbol at every read. Moved to when the closure
  is built or remembered per library (interp.rkt `table-reader`: a compiled reference keeps the
  promise it found with the table it came from; `retrieve-class` by the library's models table and
  the ELM string's identity; representation.rkt `choice-keys` per representation; an operand
  look-up makes no failure closure): back to back on one machine, median of three, 4.47 -> 4.18 s
  and 260 -> 231 KB a patient. Every gate as it was. What is left in the profile is the same kind,
  larger: operands and query aliases kept in immutable string-keyed hashes (a slot per name,
  resolved when the closure is built, would replace them), a property read through the model at
  every access (a reader per Property node, as CodePaths are per retrieve), and each patient's
  records wrapped as nodes and filtered by code. Together perhaps a third; not a different order.

- **Interpreter experiments** (2026-12-05; `EXPERIMENTS.md`, the research log). The owner: "I still
  want to apply many of the ideas from programming languages. This is partially for fun and for
  research." Each technique a hypothesis, a fixed benchmark and a result, kept whether it wins or
  loses. Two benchmarks: `tests/population-bench.rkt` (MADiE cases, a handful of records a patient:
  the fixed cost) and `tests/cds-bench/` (decision-support rules, `CdsRules.cql`, over three WHOLE
  MIMIC patients — 3,398 to 54,427 records; `extract.rkt` makes them, MIMIC is not vendored). Kept:
  an inline cache on property reads (`step-reader`); a polymorphic inline cache on overload dispatch
  (`fitting-overload`: FHIRHelpers' implicit conversions carry no signature and tested every
  overload at every call — 450 µs an Observation); a record's class remembered by its type name and
  references scanned, not matched (representation.rkt `record-classes`, `typed-reference`, held to
  the old expression in its test); records partitioned by class once a model (`resources->data`);
  one `Now()` an evaluation (`runtime-now`: CQL's definition; each library read the clock). Reverted
  or not built, with the measurements: names as symbols (no difference), binding-time analysis (1 of
  37 definitions patient-independent), hashed record de-duplication (no pairs to compare). Whole
  patient 23.2 s -> 0.61 s (38x), the population bench -5%. `CQL_EXPERIMENT_OFF=PROPERTY_CACHE,
  DISPATCH_CACHE` switches the two caches off in a process, so arms are timed in one build. The
  lesson: tiny inputs measure fixed costs and hide per-record ones; the 100x was invisible on MADiE.
  Round 2 (same day; the next steps the log named): a record's patient references read from its
  JSON by a reader resolved once per class (representation.rkt `json-path-reader`, run.rkt
  `patient-reach`, held to the generic reading by `tests/patient-reach-test.rkt`); an index of a
  class's records by code (interp.rkt `code-groups`, `current-code-index?`; `tests/code-index-test.rkt`
  holds it to filtering, with a constructed patient whose retrieves match several groups); a
  single-source query compiled to one loop (`compile-query`); a monomorphic inline cache at each
  function call site (`site-overload`, `chosen-overload`). `exists` fusion not built (it would skip
  errors the tree walker raises). Whole patients −19% to −34%, the population bench −6 to −11%.
  Switches: `CODE_INDEX`, `QUERY_LOOP`, `CALL_SITE_CACHE`.
  Then an element's reading resolved once per class at the Property node (representation.rkt
  `node-property-reader` -> `class-reader`, `element-reader`, `wrapper`, `system-reader`; `wrap`
  ran a regular expression over every value's type name): the population bench −15%, `Lab Count`
  −55%; `read-property` stays the reference, `tests/property-reader-test.rkt` holds the two to the
  same values over 12 million reads of FHIR and QDM records. Switch: `ELEMENT_READER`.

- **A data model derived from a guide's profiles** (2026-12-07; the owner, on the language derived
  from a guide — `#lang fhir/ig`, the fhir repository: "deriving the cql model could also be
  valuable"). The reference translator ships a ModelInfo for QI-Core and US Core, each made from
  the guide's StructureDefinitions by its own tool. `model/guide-package.rkt` (`guide->form package
  name [#:url]`; `racket -l- cql/model/guide-package <package.tgz> <Name> <out.rktd>`, which
  `CQL_MODEL_PATH` then finds) does it for ANY guide's package, a published one or an FSH folder
  packed (`raco fsh <dir> --pack`): a MAPPING model over FHIR; a class for each resource profile
  (its name without the model's before it, its title as label, its canonical as identifier, FHIR's
  primary code path and patient relationships for its type, its target the FHIR type); its
  elements in the profile's order, the extensions it slices first, each by its slice's name
  (`%parent.extension[url='…']`, through FHIRHelpers where the value converts), each element's
  type the System type its FHIR type converts to with the conversion as its mapping, a `code`
  under a required binding a string class named by its value set, a choice sliced by one type
  that type, a datatype or backbone element the model's class of it (made from FHIR's definition
  on demand), and after an element its named slices. A profile with no snapshot gets one
  generated.
  - **Held to the reference's documents** (`tests/guide-model-test.rkt`; where the package is
    installed): from US Core 6.1.0, all 49 profile classes of the reference's `uscore-6.1.0`
    document under the same names, 48 with the same elements in the same order, 1,045 of its 1,071
    elements with the same type and mapping (1,042 with other US Core versions' packages in
    context); from QI-Core 6.0.0, 57 of 57 classes, 57 in order, 1,163 of 1,198 elements. What
    differs is listed in the test by kind: the reference's special cases (a code that may be a
    value set in the "not done" profiles; a class for a datatype one profile constrains inside;
    slices below the first level; an extension of another FHIR version nothing here defines), and
    primary code paths (QI-Core's document has a table of its own, US Core's none).
  - **One departure, on purpose: a named slice is read as the entries that hold what the slicing
    tells it by** (`slice-form`, `slice-pins`: the values the slice fixes at its value and pattern
    discriminators, as conditions of the mapping: `%parent.component[code.coding.system='…',
    code.coding.code='8480-6']`, `%parent.identifier[system='…']`). The reference filters only a
    category whose coding is fixed part by part and reads every other slice as the whole element
    or as nothing (`systolic` has no mapping there). The first cut filtered by everything a slice
    fixes and read nothing (a unit under a choice is no condition path).
  - **By use** (the same test; fhir-examples' `examples/guide-language/Diary.cql`): `[HomeReading] R
    where (R.systolic.value as Quantity) > 130 'mm[Hg]'`, `R.arm`, `Patient.clinicNumber.value`,
    `B.VSCat` (the one category, where `B.category` holds two).
  - **An element inside an extension** (2026-12-07; `Patient.race.text`, `Patient.race.ombCategory`:
    the reference's own mappings, `%parent.extension[url='text'].value.value`). It read nothing,
    under the derived model AND under the shipped US Core model, and the cause was not the one
    first named ("a mapping whose `%parent` is itself a mapped value" is applied): the class
    (`RaceExtension`) names no target and is no FHIR class, and `physical-name` (compile.rkt) took
    it for a FHIR class of its own name. Its elements then had no type, the mapping's condition
    compared `url` unconverted (no `FHIRHelpers.ToString`), and nothing matched. A class with no
    target that is no class of the target model is the class it is built on (its base, followed
    up; a base the model names without declaring — the derived model's `Derived.Extension` — is
    the target's class of that name). `tests/mapping-model-test.rkt` (the shipped model: the
    text, the category code, the conversion in the ELM), `tests/guide-model-test.rkt` (the
    derived one). The QI-Core and QDM corpora are where they were.
  - Named, not done: the classes of the guides a guide depends on (the reference's QI-Core
    document has US Core's vital signs); the workspace does not derive a model from its FSH
    profiles yet (it makes one from logical models).

- **The parser that runs is written by hand; the brag grammar publishes what it reads**
  (2026-12-07; the owner, of sql-on-fhir and then of every language: "I want the actual parse to
  be based on the hand written one for performance. Antlr and brag are means as ways to publish
  the grammar and should be shown as equivalent to the faster parser"). descent.rkt only ACCEPTED:
  a text with a mistake in it, and every text of a form the grammar read two ways, went to brag.
  - **descent.rkt reads every text, and says which token it refuses.** `descend-library` answers
    the grammar's tree or `(refused at)`: the index of the first token no CQL text could hold
    where it stands, the number of tokens when the text ends too soon. Nearly every choice is
    decided by the next token or two. Where the grammar is not decided so, the parser chooses and
    can come back (`either`: the first reading, and the second when the text cannot be finished
    with the first), a closing bracket settles the choices made inside it (`settled`), and the
    token refused is the farthest one any reading reached (`refuse`, `note!` for a reading ruled
    out by looking ahead: `1 :` ends too soon, a ratio wants its number). One parse returns to a
    choice at most `current-returns` times (10,000: a text with forty unsettled choices and a
    mistake after them all takes 0.1 s; no text of the corpora or of the test needs fifty).
  - **parse.rkt** makes the diagnostic from that token with the foundation's `refusal-diagnostic`
    (`refusal`: `unexpected `)``, `the definition ends after `+``). Gone: the brag fallback
    (`read-datum`'s second half, `parse-cql/brag`, `parse-cql-expr/brag`, `current-brag-reader`),
    `parse-long-list`, the lazy require of grammar.rkt, the ran-out probe. Its `grammar-tree`
    submodule is the only place grammar.rkt is required: `brag-answer` is what the published
    grammar says of the same tokens — its tree, or the token brag stops at, with "the last token
    cannot stand" told from "more is needed" exactly (one more token after the last: more was
    needed when brag then reads the text or stops at the added token).
  - **The grammar, narrowed where one rule could say what was read two ways** (the coordinator's
    rule for the family: cql.g4's reading, by the grammar, not brag's scheduling imitated).
    `unit : IDENTIFIER | STRING` and `alias : IDENTIFIER` (cql.g4: a keyword is no unit and no
    alias — `5 in X` and `X in Y` are membership and nothing else; they were `identifier`, which
    takes `as` `is` `in` `contains` `code` `concept`). `minmax` and `code-selector` are
    unary-expr alternatives, not primaries: a dot after the type or the code system continues
    its NAME (`minimum System.Decimal`, `Code '1' from Lib."CS"`: cql.g4's namedTypeSpecifier
    and codesystemIdentifier) and nothing is called on one without brackets. `aliased-set-op`
    (`distinct (Q) q`) is a postfix-expr only with a tail after it (`.f()`, `[i]`); alone it is
    the operator over the query, the same value. The last operand of `duration in … between A
    and B` / `difference in … between A and B` is one term (`unary-expr`), so an operator after
    B applies to the whole — what brag read, now by rule.
  - **Still read two ways by the grammar; the parser takes cql.g4's reading** (the first
    alternative that reads the text; descent.rkt's head lists them): a query clause after a
    query at the end of an enclosing query's clause is the INNER query's (`[A] a where exists
    [B] b return 1`: the return is B's); a comma after a let item, a `sort by` item or a `from`
    source continues that clause before it separates the enclosing list's or tuple's elements;
    `return distinct X` (the modifier); `starts`/`ends` before a quantity and a relation (the
    lead and the offset); a colon and a number after a number (a ratio). brag's parser takes
    whichever of its parallel attempts finishes first, which follows no rule of the grammar:
    it answers otherwise on 227 of the test's 89,876 texts (222 a clause after a nested query,
    2 a let item's comma, 1 a sort item's, 2 a from source's), on none of the libraries'
    definitions and none of the HL7 suites' expressions. For those texts the test checks the
    parser's tree against the grammar file itself (`derives?`).
  - **Held** (`tests/descent-test.rkt`, 147 s; brag takes 1 to 2 ms a text): the parser brag
    builds from grammar.rkt gives the same tree, or refuses at the same token, over every
    distinct definition chunk of every library (4,538; five longer than 400 tokens are read by
    the parser in use alone), the HL7 suites' 2,161 expressions and outputs, 2,770 generated
    expressions, 1,591 chunks of generated libraries, 4,709 token soups, a generated group for
    each form above (2,725), 3,221 mutants (a token removed, doubled, swapped, replaced), EVERY
    sequence of up to two tokens of the 138 kinds of token (19,182), every
    three of thirty kinds (27,000) and every four of eleven (14,641), and 7,338 short sequences
    as a library: 89,876 texts, 11,514 the same tree, 78,135 refused at the same token, 0
    against the law. Two token kinds have no rule (`;`, `|`): brag refuses a text that holds one
    before it reads, with no place; there the law asks only that both refuse. In a fresh
    namespace, parsing right and wrong texts leaves grammar.rkt, brag and its parser generator
    undeclared. A planted slip (the two operands of `between` swapped) put 367 texts against
    the law in five groups and failed one of descent.rkt's own tests. The short sequences found
    the real ones: a ratio's colon, a tuple element's, `before or`, a code path's comparator
    and `[distinct` each refused one token early until `note!`.
  - **What changed for a user** (every answer of the old and the new parser over the 190
    library files and 84,624 test texts was compared: 77,465 the same; no library file's AST
    changed). Messages: an expression that ends too soon says so (`1 +`: "the expression ends
    after `+`"; it was "unexpected `+`" — the probe never ran for expressions: 4,484 texts); an
    empty expression is "the expression is empty" (it was "<input>:1:1: unexpected `:`", the
    colon of the wrapper); a text with `;` or `|` is refused at the first token that cannot
    stand, with its place (it was "unexpected |;| `;`" with none); a number before a keyword
    name (`5 is`) is an ordinary refusal, not the bare-unit message. A refusal's place moved on
    451 texts, always EARLIER: where the old, wider grammar read on (through a keyword as an
    alias, mostly). Readings: 1,009 generated texts that were read are refused (946 a keyword as an
    alias: `from A.b.c in where …`; 22 `distinct X in`; 17 a tail after `minimum T`; 12 after a
    code selector; 7 an operator after `between … and B` inside a cast or a sort item; 5
    several of these), 283 are read otherwise (225 by the choice between two readings, where
    brag's was not cql.g4's; 25 `maximum FHIR.Quantity` — it was the property `Quantity` of
    `maximum FHIR`; 22 `Code '1' from L."CS"` — it was the property `CS` of a code in system
    `L`; 11 `[A] in + 1`, now membership), 4 that were the bare-unit error are read (`5 in - 1
    is null`).
  - **Measured** (one machine, the two parsers in alternate processes, the least of five; cold
    caches): all 190 `.cql` files 1,603 -> 781 ms; the suites' 2,161 expressions 71 -> 65 ms;
    433 expressions with a mistake 1,190 -> 18 ms; the first mistake in a process 76 ms (it
    loaded brag's tables) -> under 1 ms; loading the parser 83 ms either way. `raco test .`
    3 min 03 s -> 3 min 57 s (the law reads 89,876 texts with brag, where the old test read
    about 12,900). Every floor where it was: TCK 1820/1823, ELM 786/803, QI-Core 1938/2144 and
    188/190, QDM 559/723, 31/31, 16/26, eCQM 71/76, the evaluators 0 differ; suite 1,047 ->
    1,110 tests.
  - **Found, left as they are** (each is the grammar's, older than this work, and changing it
    changes values): `difference in days between A and B + 1` adds 1 to the difference, where
    cql.g4 adds it to B (and where `days between A and B + 1`, the same thing without
    `difference in`, already does); `1 + 2 is null` is `1 + (2 is null)` (the cascade has the
    type operators below arithmetic; cql.g4 has them above); a chunk is read as several
    definitions, so `define X: 5 code "C" …` goes on into a code definition and a mistake after
    a stray `code` or `concept` is said of the token after it. A change to the language is now
    made twice, in descent.rkt and in grammar.rkt; the test fails until they agree.

- **cql.g4 itself, given to ANTLR; its two levels followed; a tokenizer written by hand**
  (2026-12-07; the owner: "Antlr and brag are means as ways to publish the grammar and should be
  shown as equivalent to the faster parser"). Until now brag's port was equal to the official
  grammar by reading only, and the port departed from it where it mattered (the "Found, left as
  they are" items above are fixed below).
  - **The official grammar, vendored** (`tests/vendor/grammar/`: cql.g4 and the fhirpath.g4 it
    imports, cqframework/clinical_quality_language tag v3.25.0, commit cb99267 — the release of the
    translator that wrote the QI-Core corpus's ELM; SOURCE.txt). **tests/antlr-test.rkt** gives the
    two files, unchanged (cql.g4's `library` already ends with EOF), to ANTLR 4.13.2 with `-Werror`,
    compiles what it generates with `tests/antlr/Check.java` (a bridge that only calls and prints:
    tokens, the syntax errors, where the first one is and the farthest token looked at, the tree),
    and decides in Racket. It runs where `CQL_ANTLR` names the jar (java and javac present), else is
    skipped with a note; the docs workflow fetches the jar from Maven Central pinned by SHA-256 and
    runs it. Held over tests/grammar-corpus.rkt's 92,465 distinct texts (every library definition,
    the suites, generated groups, mutants, short sequences) and every string of up to three of 40
    characters (65,640): the same tokens; the same verdict; the same refused token; and, for a text
    both read, the same nesting (each ANTLR context covers one node of ours; each operator
    application, query and clause of ours is an ANTLR context). Every difference is in a named
    class, counted: `;` (a token here so the parser can say where it stands; none there: 3,914
    texts), `%` (FHIRPath's external constants there, nothing CQL gives a meaning: 3,784), a quote
    closed only by an escaped one (ANTLR's rule falls back to reading the backslash: 3),
    definitions in any order (cql.g4 puts using … parameter before the first define; a library is
    read a definition at a time here: 1,008), refused inside ANTLR's lookahead (ANTLR reports at
    the token where the decision it could not make began; ours names the first token no text could
    hold, which descent-test holds to brag's: 501). The rest: same tokens 92,117, read with the
    same nesting 10,474, refused at the same token 80,134, character strings 25,679 the same tokens
    and 32,608 no token at the same character. 0 against. 46 s.
  - **The grammar follows cql.g4's two levels** (grammar.rkt, descent.rkt and ast.rkt together;
    the stopped agent's draft, finished and checked here). `expression` and `expressionTerm` are
    two cascades, lowest binding first as ANTLR reads cql.g4's left-recursive alternatives:
    implies < or xor < and < in contains < = != ~ !~ < the timing phrases < <= < > >= < | union
    intersect except < between < not exists < is as, over an expressionTerm, a retrieve, a query,
    cast, duration/difference between; and + - & < * / div mod < ^ < the prefixes < .member .f()
    [i], over a term. A form that ends with a whole expression (a query's last clause,
    if-then-else, distinct/flatten, expand/collapse) is OPEN, and an operator of expressionTerm
    after one whose last expression does not end in a term (`X is null`, a retrieve, a query) is
    applied to the whole (-sealed forms: `if a then b else c is null + 1` is `(if … is null) + 1`).
    The lowering reads a -sealed or -dir node as the form it is a kind of (ast.rkt `canonical`).
    The draft lowered neither: `sort asc` sorted nothing and 22 QI-Core definitions lost their sort
    (TCK 1810, QI-Core 1916 until fixed). Also fixed here: a retrieve's terminology is any
    expression (`[T: (a) in b]`; the draft refused what a path could not begin); the names a
    retrieve begins with are read a name at a time, as a context's or a type's (`context-ahead?`),
    so `[ starts.x = 2` is refused at `=`; a qualifier's dot with no name after it is not the token
    refused (`List<FHIR.>` at `>`); `Code '1' from A.code` in a term is the member `code` of the
    selector (cql.g4's code system name is an identifier), in a definition or a Concept the token
    after the dot is refused. The cascade's names in grammar.rkt are cql.g4's: `kw-id` is
    keywordIdentifier, `fn-kw` functionIdentifier less those, `type-kw` Code and Concept, `unit`
    a precision, plural or string.
  - **Texts read differently** (the parser at the last commit against this one, over every text
    of the corpus): every `.cql` file and every suite expression gives the same AST but `per day`
    in `expand`/`collapse`, now the quantity `1 'day'` where it was a reference to `day` that
    compile.rkt turned into that quantity (CumulativeMedicationDuration, 8 suite expressions: the
    same ELM). Of the generated texts, 218 read otherwise, 1,680 are refused that were read, 1,567
    are read that were refused, 21,267 refused with other words or at another token. The readings,
    each cql.g4's (and each nesting held to ANTLR's): `1 + 2 is null` is `(1 + 2) is null` (it was
    `1 + (2 is null)`); `not X is null` is `not (X is null)` (it was `(not X) is null`), and `not A
    = B` stays `(not A) = B`; `distinct 1 in X` is `distinct (1 in X)` — distinct, flatten, expand
    and collapse take a whole expression; `difference in days between A and B + 1` is the
    difference of A and `B + 1`, `days between A and B is null` is `(days between A and B) is
    null`; `A before B < C` is `A before (B < C)` (it was `(A before B) < C`: the inequalities bind
    more tightly than the timing phrases, `=` as before less); `3 days after X between E and Y` is
    `3 days after (X between E and Y)`; `if c then a else Q q mod 2` is `(if … else Q q) mod 2` (it
    was the else's `(Q q) mod 2`, which cql.g4 cannot read: a query takes no `mod`). Now refused: a keyword cql.g4's keywordIdentifier does not list, as a name (`in`,
    `is`, `as`, `from`: `X in + 1` had `in` a name; `define code: 1`); an operator of a term after
    a retrieve, a query, a cast or an `is` (`[A] + 1`, `X x - 1`, `(X) as T * 2`); `Concept { }`
    (an instance needs `:` or an element). Now read: the keywords keywordIdentifier lists, as
    names (`where + 1`, `parameter X define`), a query of several sources before an operator, and
    the readings above.
  - **The tokenizer, written by hand** (parser/lexer.rkt; job 2). It scans the string and cuts a
    token with one `substring`; a Token is its own struct (`tok type val line column position
    span`), no skipped tokens, so parse.rkt and descent.rkt read a list. The br-parser-tools lexer
    is `parser/lexer-rules.rkt`, the published token rules, loaded by tests alone.
    **tests/lexer-test.rkt** holds the two to the same tokens (type, value, line, column,
    position, span) or the same error at the same place: 91,244 corpus texts, 107,653 sequences of
    three keyword words with seven kinds of space between, EVERY string of up to four of 31
    characters (954,304) and of up to six of the nine a date, a time or a number turns on
    (597,870): 0 differ, 37 s. Reading CQL right or wrong leaves lexer-rules.rkt, br-parser-tools'
    lexer and brag/support undeclared. The tokens are cql.g4's, and so read otherwise than the
    old lexer's: a keyword of several words is one token with exactly one blank (`such  that` is
    two names), and `or before`, `or after`, `or on`, `on or`, `included in` are single tokens
    like `or less` — matching wherever the text begins with them, as ANTLR's longest match does:
    `A or onsetDate` is `or on` and `setDate`, refused (it read before; the reference translator
    refuses it too); letters and digits are ASCII's (`café` is no name); a form feed is no space;
    backquoted names are read. tests/antlr-test.rkt holds these tokens to ANTLR's lexer.
  - **tests/descent-test.rkt** reads tests/grammar-corpus.rkt (one place for the texts the three
    tests share): 94,463 texts, 11,486 the same tree, 82,775 refused at the same token, 0 against
    the law; on 202 the grammar reads two ways and brag's parser took the other reading (named,
    counted: a clause after a nested query 124, `per` after nested expand/collapse 31, a dotted
    type or code-system name or a member 20, `and` after an open term in between's first operand
    8, `as` in a cast's operand 7, a comma after a sort item, let item or source 9, a retrieve's
    path or expression 1, start/end after a phrase 1, `return distinct` 1 — there brag's parser
    refused `X x return distinct Y y [0]` outright: it keeps the reading that ends the return
    first and does not go back), the parser's tree checked against the grammar file each time.
    descent.rkt's test module is back (61 checks: refused tokens, readings, bounded returns).
  - **The returns**: no definition of the libraries goes back to a choice (`current-returns` 0
    reads all 4,537 the same); the generated texts need at most five. The bound stays at 10,000,
    for a text built to make every choice wrong.
  - **Measured** (one machine, the two alternated, the least of five, compiled): the 190 `.cql`
    files cut into tokens 450 -> 42 ms; parsed (tokens, tree, AST, cold caches) 815 -> 329 ms; a
    process that parses them all 1.22 -> 0.76 s. `raco test .` 3 min 57 s -> 6 min 1 s (the law
    asks brag 94,463 texts).
  - **Held, every floor where it was**: TCK 1820/1823, ELM 786/803, QI-Core 1938/2144 (its test's
    floor raised from 1932 to what it was) and 188/190, QDM 559/723, 31/31, 16/26, eCQM 71/76, the
    evaluators 0 differ over 6,206 results, kept translations 0 of 2,051. Suite 1,110 -> 1,131
    tests. A slip planted in the tokenizer (`3.`
    read as a number) failed lexer-test (3 of 6 cases; 14,803 texts) and antlr-test (69 texts); one
    in the parser (between's operands swapped) failed descent-test (11 of 39 checks, 84 texts in 10
    groups) and antlr-test (84 texts, nesting). Both restored.
  - Left: cql.g4 reads definitions in order and this parser in any order (said, counted);
    `%name` is not read (cql.g4 v3.27.0 adds it to CQL proper); a chunk is still read as several
    definitions (`define X: 5 code "C" …`). A change to the language is made in descent.rkt and
    grammar.rkt; descent-test and antlr-test fail until they agree with each other and with cql.g4.

- **The grammar is the one HL7 posts: CQL 2.0.0** (2026-12-07; the owner: "the cql and fhirpath and
  other grammars are posted. These should be the same."). The cql.g4 vendored by the entry above came
  from the reference TRANSLATOR's repository (cqframework v3.25.0), which is not the specification's:
  against 1.5.3's it reads `using A.B called M`, keeps a `timezone` keyword "for 1.3 compatibility",
  and makes `fluent` a rule. Now `tests/vendor/grammar/` holds HL7/cql's `input/images/cql/cql.g4` and
  `fhirpath.g4` (the files the specification's grammar page includes) at tag 2.0.0 (commit 2e191f8,
  "R2 STU 1", trial-use, "no breaking changes"), and `1.5.3/` the previous release's (tag v1.5.3,
  9c8135a); fhirpath.g4 is FHIRPath N1, the same file in all three. SOURCE.txt has the commits,
  SHA-256s, the three differences and what 2.0 adds; cql.hl7.org is refused by this environment's
  proxy and hl7.org/cql answers with a browser challenge, so the tags were cloned.
  - **What changed in the parser** (lexer.rkt and lexer-rules.rkt, descent.rkt and grammar.rkt
    together): 2.0's keywords are keyword tokens — `bind conversion explicit extends identifier
    implicit key label ordered path primary related retrievable type` — and names wherever 2.0's
    keywordIdentifier stands (a member, an operand, a tuple element, a code path, a function name);
    `ordered` is a function's name only (functionIdentifier). `#`, `~in` and `~contains` are tokens
    (`~in` wherever the text begins with it, as ANTLR's longest match: `~inside` is `~in` `side`).
    `Concept { }`, `concept "K": { }` and the Tuple type `Tuple { }` are read (no codes, no
    elements); compile.rkt and the evaluator needed nothing: an empty Concept is a Concept with no
    codes (`code: []` in the ELM; `Concept { } ~ Concept { }` is false: no code is shared).
    Checked before adopting the keywords: every `.cql` file of the repository and every suite
    expression parses to the same AST as at 3b92b75 (a dump of all 196 library texts and 2,161
    suite texts, byte for byte); the published uses (`ofType(identifier String)` in FHIRHelpers,
    `Payer.type`, `[Coverage: type in …]`, `EncDRC.type`) are all where 2.0 allows a keyword.
  - **Kept, named**: CQL 1.3's `timezone` (a keyword here, a name in both posted grammars; FHIRHelpers'
    `ToDate` writes `timezone from Value`, so it must keep reading). **Not read**, of 2.0's trial-use
    content: directives, `define context|type|implicit conversion|explicit conversion`, `include …
    bind`, `~in`/`~contains`, `union|intersect|except all [ordered]`, `%name` (the manual's Limits
    say so).
  - **Texts read differently** (the parser at 3b92b75 against this one, over the 100,997 texts of
    tests/grammar-corpus.rkt): no library definition or suite expression. Now refused, 1,049, each
    at a word 2.0 makes a keyword where only an identifier stands (an alias, a definition's name:
    `mod primary < type` was a query aliased `primary`; `define type: 1`; `X.ordered = 2`, where
    `ordered` can only be called) — 65 to 104 a word — or at `~contains` (81). Now read, 43: an
    empty Concept (32) or Tuple type (11). Refused with other words or at another token, 1,657 (e.g. at
    `~contains` where it was at `~`, or past an empty Concept where it was at its `}`).
  - **tests/antlr-test.rkt**, against both releases (`compare!` per Edition): **2.0.0** — 98,975
    texts and 70,643 strings of up to three of 41 characters (`#` added), 0 against: same tokens
    98,554; same nesting 10,885 (6,700 of them the libraries' definitions and the suites'
    expressions); refused at the same token 85,623; inside ANTLR's lookahead 509; definitions in any
    order 1,132; `;` 4,163; `%` 4,032 (now a CQL term there); escaped closing quote 3; `timezone-1.3`
    107 (2 published: FHIRHelpers' ToDate, read here, refused there); and the trial-use forms, the
    token refused here being where each begins (`trial-use-form`): directive 5, `~in`/`~contains`
    204, set operator `all` 56, `define context|type|…conversion` 30, `include … bind` 3. **1.5.3**,
    the same corpus, also held to 0 against (it costs 35 s more, and is clean): 2.0's keywords as
    names there 1,243, 2.0's marks 4,781, 2.0's forms refused there (`using A.B`/`called`, empty
    braces: at their token or inside ANTLR's lookahead) 86, `timezone-1.3` 123; same nesting 10,827.
    `timezone` is compared as an identifier with both (and the 2.0 words with 1.5.3), so a text
    that holds one is still held to the verdict and nesting; a class is a difference that remains.
    Each class reports how many published texts are in it; the test checks the corpus meets every
    class. 80 s for both.
  - tests/grammar-corpus.rkt: the new kinds of token, two expression groups (2.0's keywords as names
    and as aliases, its trial-use expressions, empty braces, `timezone`) and a library group (its
    definitions). tests/descent-test.rkt: 100,997 texts, 11,937 the same tree, 88,856 refused at the
    same token, 0 against the law, 204 read otherwise by brag's parser (the named forms); `#`, `~in`
    and `~contains` join `;` as kinds the port has no rule for (both must refuse). tests/lexer-test.rkt:
    32 characters (`#`), 1,082,400 strings of up to four, 97,811 corpus texts, 0 differ.
    descent.rkt's and lexer.rkt's test modules have the new cases (72 and 17 checks).
  - **Planted slips**: `type` left out of the tokenizer's keywords failed lexer-test (474 corpus
    texts differ) and antlr-test (470 texts, tokens); `Concept { }` reading one token too many
    failed descent-test (4 of 42 checks, 43 texts in 4 groups) and antlr-test (42 texts). Restored.
  - **Held**: TCK 1820/1823, ELM 786/803, QI-Core 1938/2144 and 188/190, QDM 559/723, 31/31, 16/26,
    eCQM 71/76, the evaluators 0 differ (6,206), kept translations 0 of 2,051. `raco test .` with
    `CQL_ANTLR` set: 1,166 tests pass (antlr-test 20 of them). Tokenizing the 190 `.cql` files: 39
    -> 38 ms, the least of five (no change).
  - Left: the trial-use forms above are not implemented (parse, ELM and evaluation each); `%name`
    likewise; `timezone` stays a keyword (a name in 2.0 where an identifier is required — `define
    timezone: 1` — is refused here, counted in `timezone-1.3`).

- **CQL through the Core IR** (2026-12-11; the fhir repository's `docs/core-ir.md`, phase 6;
  EXPERIMENTS.md, "The Core IR … the profile first" and "… as built and measured"). Opt-in:
  `CQL_ELM_EVALUATOR=ir` (`current-elm-evaluator` 'ir; the default since later the same day: the last section), with
  `CQL_IR_BACKEND=tree|closure` (default closure) and `CQL_IR_PASSES=all|none|decorrelate,sort-keys`
  (default all). The parameters `current-ir-backend` and `current-ir-passes` are cql/ir/run's.
  - **Measured first.** On the population route (the four QI-Core measures' MADiE cases) nothing an IR
    pass does on query shapes can show: none of the four holds a `with`/`without`, and their sorts are
    over one to three items. On a whole patient (the MIMIC demo is not on the machine: synthetic
    patients in its shape) two query shapes were most of the time: a sort's key evaluated at every
    comparison, and a `with`'s whole condition (and its source) for every pair of an outer row and an
    inner item. The census of the corpora's 172 libraries and 408 `with`/`without`: no correlated
    equality a hash semijoin could key on (0), and 385 with a part of the condition that reads one
    side only.
  - **What was built.** `fhir/fhir/ir/library.rkt` (the foundation: `lib-def`, `lib-function`,
    `lib-param` and `verify-library`, the fields of ir/ast's `library-program`). `ir/catalogue.rkt`:
    the registry's operators as `cql.<Name>` with interp.rkt's own implementations (the algebra is
    called, not copied), the forms interp.rkt evaluates itself as operations of their own (literals and
    selectors, properties, references to definitions, parameters, terms and functions, retrieves,
    terminology, a query's rows, `cql.fail`), `cql.is-true` the truth op, `cql-dialect`.
    `ir/lower.rkt`: ELM -> Expr, clause for clause with interp.rkt's `compile-node`; a query is nested
    `each` loops in its phases (sources and their null check, lets, each relationship an `any` over its
    source for each row, where, an aggregate as `ir-aggregate`, return, dedup, an `ir-sort` whose keys
    read the focus); a name a query binds is an IR variable, one bound elsewhere (a function's operand,
    an enclosing evaluation's alias) is read from the environment as interp.rkt reads it. Lowering
    never raises: an operator the registry lacks, a node it does not know, are `cql.fail` with the
    evaluators' own messages, raised where they would raise. `ir/tree.rkt` (`cql-tree`, the reference)
    and `ir/closure.rkt` (`cql-closure`, staged: lexical frames as vectors by address, registry
    operators called with their operands' values as one list as interp.rkt's compiled evaluator calls
    them, a call site keeping the overload it chose, the truth inlined). `ir/run.rkt`: a node lowered,
    verified with the dialect and the back end, passed (each pass's output verified) and compiled once
    per node and (back end, passes), kept by the node's identity. interp.rkt: the `ir` evaluator (its
    runner `elm-runner/ir` of ir/run.rkt, which interp.rkt names by a runtime module path — loaded the first time,
    and carried by a standalone build), a
    `(module+ ir …)` of its internals, uncontracted, for the back ends, and two node caches so that a
    node interp.rkt makes for terminology is the same object at every patient (`elm-code-def-codesystem*`
    per code definition, `code-ref-node` per concept reference): the back ends' compile caches are by
    identity, and a new node a patient was a new compilation a patient.
  - **The passes** (`ir/passes.rkt`), both exact by first use: a part is computed where and when the
    evaluators compute it first; an error stores nothing, so it is raised there and again at the next
    use. `decorrelate`: for each loop O and each loop I in O's body, a costly part of O's body that reads
    nothing O binds is kept for O's run (`cql.once`); a part of I's body that reads I's item and nothing
    else is kept for that item (`cql.per`, keyed by the item, and only when I's items are the same at
    every row of O — else no item recurs and the table only costs: `Lab Count` was slower until that
    rule); a part that reads O's names and not the item is kept for I's run; the tables are made by a
    `cql.cells` frame around the loop. `sort-keys`: a costly sort key kept for each item. Kept only what
    is safe (reads no focus, sort row or memo frame, holds no nested sort or aggregate, is no truth
    test) and costly (a call other than a read or a constructor).
  - **Held.** `tests/ir-evaluator-test.rkt`: the HL7 suite's 3,590 expressions and outputs (through
    fhir/ir/harness), the ELM corpus's 565 definitions and the eCQMs' 2,051 over the 76 patients, on six
    arms (compiled, tree, ir-tree, ir-closure, each IR back end with the passes), every lowered program
    verified: 0 differ. `tests/ir-generated-test.rkt`: seeded queries over CQL values (sources with
    duplicates, nulls, empty and null lists; lets; with/without; where; return and return distinct;
    sort by; aggregate; operations that raise) and FHIR joins over the eCQM data, a difference shrunk;
    600 in the suite (`CQL_IR_GENERATED`, `CQL_IR_SEED`), one-off 32,000 over three seeds: 0 differ.
    Under `CQL_ELM_EVALUATOR=ir`: `raco test -p cql`, the TCK 1820/1823 (also tree and no passes),
    eCQM 71/76, QI-Core 188/190, QDM 31/31 and 16/26, kept translations 0 of 2,051, the population
    test here and on workers; fhir-server's measure server 60/65; fhir-mcp's workspace, versions,
    dependencies and artifacts tests.
  - **Speed** (EXPERIMENTS.md has the tables; a shared machine): whole patients, the route alone level
    with the compiled evaluator and with the passes 3.5x faster (54,427 records: 1,007 -> 965 -> 289 ms;
    a sort by a converted time 304 -> 27, a `with` 481 -> 42); the population route 3 to 8% slower,
    the passes changing nothing. So the default stays.
  - **Not built**: a hash semijoin (no corpus `with` has a key); constant folding and the Boolean
    rewrites (in a loop `decorrelate` already keeps constant parts once a run, out of one they are
    computed once a definition, and no `and`/`or` has two constant operands); mutation analysis
    (stopped by the owner).

- **FHIRHelpers native in the engine** (2026-12-11; the owner: "FHIRHelpers should be integrated into
  the engine natively. It is used a lot in many CQL Libraries and there is no need to interpret it
  every time"). Measured first (temporary counters, Breast Cancer Screening's MADiE patients): about
  680 closure calls a patient in ~290 µs, so dispatch was 1–2% and machine code per node would not
  pay; FHIRHelpers' calls were ~8 a patient at 8.4 µs each, 23% — `ToValue` (a `case` of ~30 `is`
  tests) most of it, and each call bound its operands in a hash and copied the environment.
  - **The engine, model-neutral** (interp.rkt, "native functions"): `call-library-function`, which
    the tree walker, the closure compiler and the IR route all call, applies a function's Native to
    the argument values when it has one, else runs the body (`call-body`). A Native is decided once
    per definition: an ACCESSOR (one operand, the body a property read of it — FHIRHelpers' ~250
    `ToString(value X): value.value`, in any library) is the engine's property reader; a REFERENCE
    definition registered with a Builder (`register-native-provider!`) is used when the library's
    definition is `equal?` to it, its body reads nothing of its library but its own functions, and
    every function it calls resolves in the CALLING library to a definition that has a native too
    (`callee-native`) — a library's own variant of a callee is never bypassed. A native may answer
    `declined` (an argument of a shape it does not take), and the body runs. `current-natives?`
    (CQL_EXPERIMENT_OFF=NATIVES) runs every body. `instance-maker` (an instance's class read once:
    `build-instance` ran a regular expression on it at every call) is the constructors' one form.
  - **FHIRHelpers** (native/fhirhelpers.rkt, FHIR's, so outside the engine): a Builder per conversion
    (`ToCode`, `ToConcept`, `ToCalendarUnit`, `ToQuantity`, `ToQuantityIgnoringComparator`,
    `ToRatio`, the three `ToInterval`s, `ToValue`, `ToValueSet`, `reference`), each MATCHING the
    whole definition and reading its constants from it (class names, literals, the types of `as`),
    answering by the engine's primitives (`property-accessor`, `instance-maker`, `make-interval-value`,
    `as-value`, `node-is?`). `ToValue` chooses its arm once per class (`record-class`). Every path on
    which the body raises (a comparator, a system that is not UCUM's or the calendar's) is declined,
    so the CQL raises its own `Message` error. cql/bundled registers the shipped versions' definitions
    (4.0.1, 4.4.000, 5.0.0, 6.0.0-ballot4): every conversion of each is recognised, and a FHIRHelpers
    of the same text beside a library (the QI-Core corpus's) is answered too.
  - **A date is parsed once a text** (representation.rkt `parsed-date`, `parsed-datetime`: a weak table
    by the string; the evaluation offset applied after, at every read): reading a dateTime was 3.5 µs,
    0.5 now — the rest of `ToInterval(Period)`'s cost, and every library's date reads.
  - **Held** (`tests/native-test.rkt`, 10 s): every one-operand function of every FHIRHelpers here
    (the four shipped, the QI-Core corpus's, the eCQM corpus's 4.0.001, the CQL IG's, CQF Common's)
    called with its own signature (`rlib-call #:signature`) on the corpora's values of its type
    (each element of the QI-Core cases, the eCQM patients and US Core's examples read through the
    model), changed copies (an element removed, a primitive given by its extensions alone, values
    from other records, comparators, systems, units, partial dates), Ratios and Ranges made of the
    corpora's Quantities, null and values that are no model's: 95,602 calls, natives on and off, 0
    differ; each conversion of 4.4.000 ran natively (did not decline) at least 31 times; whole
    programs on and off: eCQM 2,051 definitions, QI-Core 190 cases, ELM corpus 565 definitions, 0
    differ. The model-neutral test passes. Every floor where it was (TCK 1820/1823, eCQM 71/76,
    QI-Core 188/190, the IR route's), fhir-server's measure server 60/65, fhir-api 488.
  - **Measured** (tests/population-bench.rkt, least CPU of seven rounds, two alternations, one
    machine; "before" the committed code in a worktree shadowing the package): Breast 278–287 ->
    213–223 µs a patient (natives alone 256–261 -> 213–223), Controlling High Blood Pressure 460 ->
    310–329 (natives alone 421–429 -> 310–329). The population at 200 copies (fhir-examples'
    compare/fhir4ds, one run each, one thread): blood pressure 6.36 -> 4.93 s, Diabetes 4.40 ->
    3.04, Cervical 1.53 -> 1.20, Breast level within that run's noise.
  - The population bench cannot time Cervical or Diabetes: it requires every copy to match its
    case's MeasureReport, and 11 Cervical cases point to MADiE's pre-export patient id (the compare
    harness repairs that) and 2 Diabetes cases are the known disagreements.

- **Names and keys resolved once a library** (2026-12-11; EXPERIMENTS.md, the section of that name;
  the fhir repository's `docs/ir-optimization-plan.md`, M3). Measured first: on the population
  route (four records a patient, 26 retrieves, 54 references) the time was look-ups by TEXT redone
  for every patient, not operators or calls.
  - **interp.rkt**: a library's definitions, parameters and terms are a `slot-index` (name -> slot,
    and what stands there) made once in `library-tables`; a runtime library's table is
    `(lazy-table index make)` over a vector; `table-reader` keeps a reference's slot with the
    library's index, `target-reader` an alias's slot among the includes (`make-rlib #:included`:
    run.rkt gives the included runtime libraries in the library's own order). `table-ref` and
    `target-lib` still answer by name (the tree walker, `rlib-value`).
  - A call site's cache is keyed by the library's function table (`rlib-funcs`, shared by every
    patient's runtime library), and `rlib-overloads` is the library's shared table.
  - **A retrieve has a plan** (`retrieve-plan`, a weak table by the node): class, `code-reader`,
    the mapped value sets' reader, and its Keys — `class-key`, `property-key`: opaque objects
    standing for (model, class) and (model, class, property, kind) in `runtime-typed` and
    `runtime-retrieves`, which hash them by identity. `runtime-resources` takes the class Key
    (made from the model and name when not given). No record of the class: the codes are
    evaluated (their error is raised) and nothing is filtered. A retrieve with codes and no code
    property is a `fail` naming it (it was a contract violation of `string-split`).
  - run.rkt's linker knows a library by an object standing for its name and version
    (`linked-name`), found from the library by identity.
  - Measured: Controlling High Blood Pressure 305–322 -> 215–218 µs a patient, Breast Cancer
    Screening 216–243 -> 148–155. The IR route is now 0 to 5% behind the default on those
    (it reads the same slots), and still 3.5x ahead on a whole patient: which is the default is
    the owner's to decide.
  - Not built, by count: function inlining (4% of a patient), typed operators; a retrieve's date
    filter from an index has no workload here to be measured on.

- **The IR route is the default evaluator** (2026-12-11; the owner, of the two decisions the
  optimization plan left: "Yes do these next"). `current-elm-evaluator` is `'ir` unless
  `CQL_ELM_EVALUATOR` names `compiled` (interp.rkt's closure compiler) or `tree` (the walker, the
  reference). interp.rkt names ir/run.rkt by a runtime module path
  (`define-runtime-module-path-index`) and keeps its `elm-runner/ir` in a variable at the first
  evaluation: a standalone build carries the module without a `++lib`. (For some hours it was a
  `lazy-require`; a procedure reached that way costs about 140 ns at EVERY call, and a runner is
  asked for per definition.)
  - **What it costs and buys, measured before the switch** (one machine, the arms alternated): a
    process loads 40 ms more (268 -> 308 ms for cql/interp with ir/run); `raco cql --tck`, 3,600
    expressions each run once, 645 -> 781 ms (lowering, passes and verifying: about 28 µs an
    expression); one measure over one patient from the command line level (918 and 932 ms). On
    populations of small patients Controlling High Blood Pressure 225-231 -> 232-244 µs a patient
    (3 to 6% slower), Breast Cancer Screening level (152-160 and 155-161). On a whole patient of
    54,427 records the route with its passes was 3.5 times faster when it was built (1,007 -> 289
    ms): that is what the switch is for.
  - **Held with the new default**: `raco test -p cql` 1,526; the TCK 1820/1823 under the default,
    `compiled` and `tree`; the measure, population, native and kept-translation tests also under
    `CQL_ELM_EVALUATOR=compiled`; fhir-server 121,561 (the measure server 60/65), fhir-mcp 1,545,
    fhir-api 488, fhir-examples 5,209. tests/ir-evaluator-test.rkt still holds the three
    evaluators to the same results on six arms.

- **Walked first, the Core IR when it has earned it** (2026-12-11; EXPERIMENTS.md, "A tier before
  the IR"; the fhir repository's CLAUDE.md, "Preparing only what earns it"). `current-elm-evaluator`
  is `'tiered` by default (interp.rkt, "the tier"). Lowering, passing and verifying a node costs
  about 28 µs, and for a node evaluated a few times the walker is as quick as anything: `raco cql
  --tck`, 3,600 expressions each run once, took 704 ms by the IR at once and 552 by the walker.
  What the IR's route buys is in queries over data (3.5 times on a whole patient). So:
  - a node that holds a query AND reads something its own text does not state (a retrieve, a
    definition, a parameter, a function, an operand: `query-over-data?`) is the IR's at once; a
    query over literals alone is as large as its text and is walked like any other node;
  - any other node is walked (`eval-elm`, the reference) until its walks have visited
    `current-compile-after` nodes (1,000; `CQL_COMPILE_AFTER`) — a count of work, `visits`, the
    same from run to run — and is the IR's from then on;
  - a function's body called from a walk of the tier's is asked of the tier too (the walker's
    FunctionRef clause reads the continuation mark `callee-run-key`, which only the tier sets:
    the `'tree` evaluator stays the walker throughout);
  - the state is a box per node (`spent-of`, an ephemeron table by identity) that holds, once the
    node is the IR's, its compiled form (`elm-compiler/ir`, new in ir/run.rkt): a node the IR
    has taken costs one look-up, as it did before the tier.
  `CQL_ELM_EVALUATOR=ir` is the IR for every node at once (the default of some hours earlier),
  `compiled` and `tree` as before. interp.rkt loads ir/run.rkt in its own namespace (`from-ir`).
  Held: tests/ir-evaluator-test.rkt has the arms `tiered` and `tiered-1` (a budget of one node:
  whatever an earlier arm walked is the IR's): the HL7 suite's 3,590 expressions, the ELM
  corpus's 565 definitions and the eCQMs' 2,051, 8 arms, 0 differ; `raco test -p cql` 1,526.
  Measured (one machine, alternated): `raco cql --tck` 704 -> 545-563 ms (the baseline of
  2026-12-09, before the IR: 551-556); populations level within this machine's noise (Controlling
  High Blood Pressure 218.6-221.7 µs a patient tiered against 215.8-221.7 at once, Breast Cancer
  Screening 150.0-152.3 against 145.1-153.4), whole patients level (20.3 / 36.3 / 390 ms).

- **CQL asked through FHIR's Expression datatype** (2026-12-12; the fhir repository's
  `docs/ecosystem-alignment-plan.md`, phase B). `expression.rkt` registers CQL's evaluator with the
  foundation's seam (`fhir/expression`), which loads it by name: `text/cql-identifier` (a definition
  by its name; a parameter's or a term's name reads as that too; a function's name is known and has
  a value only when applied; `Lib.Name` a definition of another Library the holder lists),
  `text/cql-expression` (CQL read IN the Library: `library-expression-compiler`, new in compile.rkt,
  translates an expression in a library's context, made once a library), and FHIR R4's `text/cql`
  (the definition of that name when there is one, else an expression). The Library is the
  Expression's own `reference`, else the first the holder names; found in the Context's content
  (`fhir/context`) by canonical, then by name; its includes the content's Libraries by name, then
  the shipped ones; its value sets the content's, the packages', then `current-fallback-valuesets`.
  A Held (the Library read, its resolver, value sets, expression compiler, and a linker per
  evaluation parameters and time zone) is made once a preparing Context; one evaluation's Context
  links the Library once over its subject's records (its memo), so the definitions an evaluation
  asks share what they compute. No reading of a value as FHIR JSON yet (phase C: the CQL IG's
  mapping to Parameters); `library-problems` translates a Library whole and answers its errors.
  - **measure.rkt reads a population's criteria through the seam** (`group-populations/by` in
    run.rkt: proportion scoring with the criteria asked of a callback; `truthy?` exported). What
    found and read a Library there (`find-library`, `include-resolver`, `library-cql`,
    `packages-valuesets`) is expression.rkt's now (`context-library`). A criteria that names no
    language names a definition. Held: the 80 reports of the four eCQMs over their 76 patients
    (a summary a measure, an individual report a patient) are byte-identical before and after
    (scratch `mbench.rkt`, a digest of every report); fhir-server's measure server 60/65.
  - **Measured**, the same 80 evaluations, least CPU of seven rounds, old and new alternated:
    193-246 ms before, 138-153 ms after. The first cut was SLOWER (256-264 ms): a profile put 58%
    in decoding each Library's base64 CQL, twice an include at every call. `library-source`
    decodes once a resource (a weak table by the resource's identity), which is also what made it
    faster than before.
  - **Over other people's libraries** (fhir-examples' `ecosystem/`, seven published guides): 2,249
    of 2,393 expressions prepared (every one of WHO's 1,844, 959 of them inline expressions read in
    their libraries); 359 of the 363 Libraries that carry their CQL translate with no error. The
    four are THIS translator's, and are the next work here (phase C): `context Immunization` (a
    context the ModelInfo does not declare: two of WHO's measure libraries), and a
    `Choice<CodeableConcept, Reference>` argument given to a function that takes a `Concept`
    (`OMTKLogic.GetMedicationCode`; and a list of tuples to `CalculateMMEs`: two of CDC's).
  - tests/expression-test.rkt (36 checks: the foundation finds this package by the language's
    name; nothing of cql/expression is required by the test).

- **The Library as the module** (2026-12-12; the fhir repository's `docs/ecosystem-alignment-plan.md`,
  phase C). A FHIR Library is what a CQL library is published as: its CQL, its ELM, what it takes and
  answers, what it depends on and the data it reads. This package now writes all of that, reads the
  ELM back, and serves the two operations the guide "Using CQL with FHIR" (CQL IG 2.0.0) defines.
  Every part is held to other people's content (fhir-examples' `ecosystem/`).
  - **The four published Libraries the translator refused** (`tests/published-forms-test.rkt`).
    `context Immunization`: a context the ModelInfo does not declare, named after a class of the
    model, is the context of that class, keyed by its `id` (`model/modelinfo.rkt` `class-context`;
    WHO). A value of the CALLER's model given to a function of a library that uses no model
    (CDC's OMTKLogic takes a `Concept`): the argument is converted by the caller's conversions
    (`compile.rkt` `argument-model`). All 363 published Libraries that carry their CQL translate.
  - **What a library takes and answers** (`compile.rkt` `library-signature`: a Signature is
    `(list use name CType access)` entries, parameters `in` and definitions `out` — the context's
    own definition among them —, kept beside the ELM by its identity). `requirements.rkt`:
    `library-parameters` (the Signature as `Library.parameter`: private left out, a list `max *`,
    a type by `parameter-type` — a System type by a table, a Long a string in R4, a model's type by
    its name, a nested class `BackboneElement`, an interval of dates a Period and of quantities a
    Range, and anything FHIR has no type for `Resource`, as the published libraries say it),
    `library-requirements` now resolves a code or value set declared in an INCLUDED library
    (`library-terminology` reads an AST's terminology with nothing translated). `library.rkt`
    `computable-library`: the Library with its ELM beside its CQL (`application/elm+json`, one
    content, replaced when made again), `parameter`, `relatedArtifact` and `dataRequirement`; what
    its author wrote besides stays. The workspace's Libraries are made by it.
    Held to the 363 published Libraries, entry by entry (fhir-examples
    `ecosystem/libraries-test.rkt`): `parameter` 5,609 the same and 35 in three named classes
    (24 wider there: CDC's `if … else {}`; 2 narrower; 9 not in the CQL: stale resources);
    `dataRequirement` 300 the same; `relatedArtifact` 1,659; nothing under no class. Found by it:
    `expand X per day` of one interval was typed as the interval (it is a list).
  - **CQL values as FHIR** (`fhir-values.rkt`: `value->parameters`, `parameters->values`,
    `value->fhir-json`, `ctype->cql-type`), by the guide's mapping (its conformance requirement
    4.3): a list is the parameter repeated (a list inside a list a `part` of `element`s), a tuple
    and a backbone element are `part`s, an interval of Dates or DateTimes a Period, of Quantities
    or numbers a Range, any other interval parts `low`/`high`, null `_valueBoolean` with a
    data-absent-reason, an empty list and an empty tuple the guide's `cqf-isEmptyList` /
    `cqf-isEmptyTuple`, and the `cqf-cqlType` extension where the FHIR form does not say the CQL
    type (`plain?`). Decided where the guide is silent, each tested: a string with no characters
    is `_valueString` typed `System.String` (FHIR has no empty string; it was written `""`, which
    is no FHIR); a null ITEM of a list carries the list's type (a list of one null was written as
    a null is); a decimal's digits are kept by `quantity-precision` where the JSON number would
    show fewer; a profile of Quantity that `value[x]` does not name is a Quantity. The seam's
    reading of a value as FHIR JSON (`cql/expression`) is `value->fhir-json`.
    The guide's own example (`tests/vendor/cql-ig/`: TypeMappingExample.cql and its published
    result): of 46 definitions 39 are identical to the published Parameters, one differs only in
    which entries carry the type, and six are named as the published result's own
    (`tests/evaluate-operation-test.rkt` says each: partial times written without seconds, a
    definition's name misspelt there, an extension the example Patient does not hold).
  - **`Library/$evaluate` and `$cql`** (`operations.rkt`, on the guide's OperationDefinitions —
    generated from its package since 2026-12-13, the last section; registered, loaded by name by fhir-mcp, fhir-server and the tools). The
    Library by `url`, `library` or as the subject; `subject`, `expression` (names), `parameters`,
    `data` (a Bundle read before the data source: the foundation's `layered-data-source`),
    `useServerData`, `includePrivate`; the endpoints and `prefetchData` are refused by name. A
    definition that fails holds an OperationOutcome, the rest are answered. A DateTime written
    without a zone takes the caller's (`current-evaluation-offset`), else UTC. `$cql` builds a
    library around the expression (the libraries given included, each parameter declared from its
    value's type, `context Patient`). Through the seam: `cql/expression` `library-results`,
    `library-computed`.
  - **Held to the reference engine** (fhir-examples `ecosystem/library-evaluate.rkt`, its truth
    asked of `cqf-fhir-cr` 4.17.0 and committed BEFORE the operation was run on a case: 594 cases,
    every Library of the CQL IG, CDC's opioid guide and WHO's immunization guide for the guide's
    example patients). As first measured, unread: 8,530 of 9,051 values the same. Read by cause,
    ten things were this toolkit's, each fixed with a test. Five of the new mapping and operation:
    the empty string (470 of the differences in one stroke), a list of one null, FHIR's CodeSystem
    and ValueSet RESOURCES built by a selector taken for System's vocabulary references, a
    SimpleQuantity written under a key FHIR does not have, and no time zone for a DateTime written
    without one. Four defects of the ENGINE: (1) an included library's OWN parameter default
    stands before the main library's (`run.rkt` `linker`, `interp.rkt` `make-rlib #:fallbacks`:
    WHO's indicator library computed ages at another library's period end); (2) an instance a
    selector built of a model's class is of its type and of the types it is built on
    (`representation.rkt` `class-is?`: `FHIRHelpers.ToString` of a `FHIR.canonical { … }` found
    no overload); (3) `Ratio { numerator: …, denominator: … }` of System is a Ratio value (it was
    an object that equalled no ratio); (4) two intervals whose CLOSED bound is not there have the
    same bound there, the type's least or greatest value (`interp/compare.rkt` `interval-equal`:
    `Interval[null, 5) = Interval[null, 5)` was null; an open one stays unknown). And one of
    fhirpath: `=` of two dates of different precision is false when a component both have
    differs (it was empty whatever they held). After: 8,557 the same, and the other 494 each a
    named difference of ENCODING or of the clock, the engine's own: '' written as null (470), an
    Interval<Date> as a Period of midnights (15), a Time as `@T10:00` (6), an empty list inside
    a tuple as a bare part (1), Now() read some seconds apart (2). None is an error here, none
    under no class (`ecosystem/library-evaluate-test.rkt`). Four cases the engine itself could
    not evaluate.
  - **A primitive's own extensions are read** (`Patient.birthDate.extension`; found by the
    guide's example, which reads a birth time there): the representation's new `scalar-sibling`
    setting (FHIR's `_name`), the sibling kept beside the scalar's node by identity
    (`representation.rkt` `sibling-of`, `beside`). It costs nothing measurable: 175-203 µs a
    patient against 185-201 on `tests/population-bench.rkt`, the two alternated.
  - **A reader of ELM JSON** (`elm/read.rkt`: `json->elm`, `jsexpr->elm`,
    `jsexpr->elm-expression`; `tests/elm-read-test.rkt`, 8 s). json.rkt read backwards, clause for
    clause, and the reference translator's own forms; a node type or an attribute it does not
    know is `exn:fail:elm-read` naming it — nothing is passed over in silence, and what is (the
    annotations) is listed in its header. Three laws. Round trip over this translator's own ELM:
    5,646 statements of 190 libraries and 3,590 suite expressions, `equal?` but for four named
    cases where json.rkt writes two structs as one shape, the JSON identical when written again,
    and no suite value changed. The reference's ELM: all 172 files of the three corpora read
    (4,508 statements). Running from the reference's ELM: the four QI-Core measures over their
    190 cases, 3,020 definitions, 0 differ from the CQL route (and the same 188 of 190
    populations). That last law found a defect of the TRANSLATOR: a property of a list of tuples
    (`(… return all { period: … }).period`) was written as a Property of the list, null for any
    list; it is the Query the reference writes (`compile-property`).
  - **A Library held by its ELM alone runs** (`expression.rkt`: a Held has `ast` or, with no
    `text/cql`, the ELM read; `run.rkt` `elm-linker`). Its definitions are asked by name through
    the seam and `$evaluate`; its includes are the content's Libraries of those names, each by its
    CQL or its ELM, else the shipped ones; an include path with a namespace
    (`<uri>/<name>`, as the reference translator writes one) is the Library at
    `<uri>/Library/<name>`. No expression is read in such a Library (said), and its definitions
    carry no CQL types. `tests/elm-library-test.rkt`; and over published content (fhir-examples
    `ecosystem/library-elm-test.rkt`): the CQL IG's and CDC's 36 Libraries run from their
    PUBLISHED ELM, with every include held by ELM too, answer the same 534 definitions as from
    their CQL — no translator of this package in that route.
  - **The profiles a Library is published under** (fhir-examples
    `ecosystem/library-profiles-test.rkt`): every computed Library of the 363 against the CQL
    IG's cql-library, cql-module and elm-json-library and CRMI's computable and shareable Library.
    Nothing this package writes is an error; all 363 hold one CQL and one ELM content (75 as
    published); 59 have no error at all against 50 as published (what is left is the published
    resources' own: a title or description, and WHO's 279 that state `computable` alone while
    claiming the shareable and publishable profiles). It found two slips in `parameter-type`
    before anything was committed (`Patient.Contact` and `integer64` as type codes).
  - Smaller, from the reader's laws: `convert @2014-01-01 to String` is `2014-01-01` (it kept the
    `@`, which `ToString` did not); json.rkt writes InCodeSystem's code system as `codesystem`
    (the schema's name; it wrote `valueset`, and both are read).
  - **A retrieve that names codes asks the data for them** (the plan's "a DataRequirement answered
    by the store"; `interp.rkt` `coded-data`, `asked-by-code`, `asked-codes`). A Data may also
    answer "the records of this class that hold one of these codes at this property, and possibly
    others". A retrieve with a code filter asks it, when the class has not been read yet in the
    evaluation, and filters what comes back exactly as it filters a class's records: the answer
    is the one reading the class gives, in the records' order. A record's coding with no system
    holds the code in any system, so the data is asked by the codes alone. A value set that is
    not available, or of more than 500 codes, is not asked. The seam (`expression.rkt`
    `subject-data`) asks a data source that offers it (the foundation's `data-source-coded`):
    fhir-server's store, by its token index and the patient parameter, where the patient holds
    more than 2,000 resources of the type.
    Measured FIRST, on the MIMIC-IV demo store (928,935 resources, loaded here in 2 min 2 s):
    reading the 48,554 Observations of one patient takes 1.3 to 1.6 s, those of one code 50 to
    200 ms. After: `Library/$evaluate` of a library with two coded retrieves for that patient
    1.3-2.1 s -> 0.21-0.26 s, the same answers; all 100 patients under a library of TWELVE coded
    retrieves of one type (the case that favours reading the class once) 22.8-23.7 s -> 13.4-14.0
    s of CPU, and 14.2-14.9 s when every retrieve is a search whatever the patient holds: hence
    the threshold.
    Held: `tests/coded-data-test.rkt` reads the corpora's data as CodedData three ways (the
    records that hold a code anywhere; every record; never answered): 2,051 eCQM definitions and
    190 QI-Core cases the same as read whole, 1,606 retrieves answered by code; and a constructed
    patient (the order, a coding with no system, the class read between two retrieves, a value
    set that is not there). fhir-server's `tests/coded-source-test.rkt` holds the store's answer
    to `of-patient` filtered, and `Library/$evaluate` over a store with the threshold at 0 and
    out of reach.
  - **Not done, named.** A retrieve's DATE is not asked of the data (CQL states it in a `where`,
    not in the retrieve: asking it means reading the query's condition), nor a value set of more
    than 500 codes (`code:in` would need the store to hold the expansion). A CQL library that
    includes a Library published as ELM alone does not translate (the include's declarations
    would have to be read from ELM). A `#lang cql` module's registered Library and fhir-server's
    `.cql` loader still make Libraries with the CQL alone. json.rkt loses a Quantity's trailing
    zero (`1.50` is written 1.5); the n-ary `In` and the timing `in` answer differently of a null
    interval (false and null), and the reader tells them apart only by json.rkt's own
    `resultTypeName`. `current-evaluation-time` given to the second makes `Now()` a
    second-precision DateTime (the reference's has milliseconds).
  - Method: (1) the comparison's first tally put an error of MINE in the reference's column
    until each class was read (a profile run that said "all clean" compared severities as
    symbols where they are strings: a result too good is a result to check); (2) a guide's
    content is 16 s to build for WHO and must be built once a guide, not once a Library (a test
    of 363 Libraries took half an hour before that, one minute after); (3) the reference
    engine's answer is the reference only where its ENCODING is not the question — the CQL IG's
    published example and the guide's text decide encoding, the engine decides values.

- **Measures, completed** (2026-12-12; the fhir repository's `docs/ecosystem-alignment-plan.md`,
  phase E). `evaluate-measure` computed patient-based proportion measures. It now computes what the
  Quality Measure guide (hl7.fhir.us.cqfmeasures 5.0.0, "Measure Conformance") defines, and is held
  to other people's measures with other people's expected results (fhir-examples' `ecosystem/`).
  - **scoring.rkt** (new; no expression is evaluated in it: a criteria's value is asked of a
    callback) is the arithmetic of populations: a Measure's groups read as definitions
    (`measure-groups`: scoring, population basis — `boolean` or a type's name, the group's own or
    the measure's —, populations, measure observations with the population each observes and its
    aggregate method, stratifiers by criteria or by components), what they say of ONE subject
    (`group-subject-result`: the members of each population by the membership formulas of
    proportion, ratio, continuous variable and cohort — an exclusion's members are taken from the
    population it excludes from, members are distinct; each observation a function of the library
    applied to a member; the strata the subject is in), and many subjects added up (`add-subject`,
    `tally-score`: (numerator − its exclusions) / (denominator − exclusions − exceptions); a
    ratio's aggregated observations divided, else its counts; a continuous variable's aggregate).
  - **measure.rkt**: `evaluate-measure … #:report-type "subject" | "subject-list" | "population"`
    (the R4 operation's `reportType`; an individual report when a subject is given), every group of
    the Measure with its id and code, each scored, each stratifier's strata with their own counts
    and scores, a subject list as contained Lists, and in an individual report the subject's
    SUPPLEMENTAL DATA as contained Observations (`sde-<i>-<k>`: the `cqf-measureInfo` extension
    naming the measure and the supplementalData's id, the value as a CodeableConcept), each among
    `evaluatedResource`. `measure-results` is the same evaluation without the report (the groups
    and each subject's results). A measure observation that is an Observation RESOURCE counts as
    its value (`observed-value`: CPG's "metric" measures name the Observation itself and publish
    its quantity as the score). The aggregates are CQL's own operators (`aggregate-values`,
    interp.rkt).
  - **Three more operations**, each on FHIR R4's own OperationDefinition and registered with
    `$evaluate-measure`: `$measure-data-requirements` (`Measure/$data-requirements`:
    `measure-data-requirements`, a module-definition Library — the Measure's Library and what it
    depends on, its `in` parameters, and the EFFECTIVE data requirements: `requirements.rkt`
    `effective-requirements` walks only the definitions the criteria, stratifiers and supplemental
    data name, through references and function calls into included libraries, each definition
    once), `$collect-data` (`collect-data`: a `data-collection` MeasureReport and the subject's
    resources of the required TYPES; `practitioner` and `lastReceivedOn` refused by name) and
    `$care-gaps` (`care-gaps`: for each Measure on the topic a document Bundle — a Composition
    whose section says open, closed or not applicable, the individual MeasureReport, and a
    DetectedIssue for an open gap). `$care-gaps` is the R4 base operation, not the Da Vinci DEQM
    one. tests/measure-operation-test.rkt applies all three.
  - **Held** (fhir-examples; numbers there): MADiE's expected populations and observations for
    3,509 test cases of the 71 eCQMs of ecqm-content-qicore-2024 — 2,906 the same as first
    measured, 3,378 now, 59 measures with every case; each Measure's published effective data
    requirements (1,407 the same, the rest two named rules, none on one side only); WHO's 41
    measures against the reference engine (160 of 164 questions); CPG's nine published reports (6).
  - **What that found in the ENGINE and the TRANSLATOR** — the vendored corpora (four measures,
    190 cases, 188 agreeing) had shown none of it. Each has a case in
    `tests/ecqm-findings-test.rkt` or its module:
    - **A query's `return` is distinct unless it says `all`** (ELM's ReturnClause; `distinct-return?`
      in interp.rkt, read by the IR lowering too). It was distinct only when written `distinct`.
      De-duplication is by key (`interp/compare.rkt` `dedup`, `dedup-key`, held to
      `dedup/pairwise`, the definition), so a default-distinct return stays linear.
    - **A query whose sources are all single values answers one value**, not a list of one.
    - **A precision applies to `overlaps`, `meets`, `starts` and `ends`** (`overlaps day of`:
      `interp/interval.rkt` `interval-timing` truncates both operands; it was applied to the
      membership and inclusion phrases only).
    - **A quantity whose unit is a calendar word is a calendar duration however it was made**
      (`as-written`, compare.rkt: `Quantity { value: 1, unit: 'year' }` against `1 year`).
    - **A retrieve by profile keeps the records that hold what the profile FIXES**
      (`model/profile-pins.rkt`: `racket -l- cql/model/profile-pins <package.tgz> <out.pins.rktd>`
      reads, from a guide's package, each profile's top-level elements fixed to a boolean or a
      text; shipped for QI-Core 4.1.1, 5.0.0 and 6.0.0 as `model/qicore-*.pins.rktd`, loaded with
      the model — `model-profile-pins`; interp.rkt `profile-conformer`). QI-Core's
      `[MedicationRequest]` is a request to GIVE (doNotPerform false or absent), its
      `[MedicationNotRequested]` one not to; the retrieve answered both for either. US Core's
      profiles fix nothing of the kind.
    - **A property of a value typed as a CHOICE of classes** that each map the element the same
      way is read through that mapping (`choice-holder`, compile.rkt), and **a mapped element of a
      list** is each item's (QI-Core's `Timing.event`).
    - **An interval closed at a bound that is not there** has the type's least or greatest value
      there for `in` and the relations too (`extreme-like`, interval.rkt).
    - **`Avg` and `Median` of Quantities are Quantities** (they raised "not numeric").
    - **An arithmetic operator between two choices** (`A.value - B.value`) raised at run time; each
      operand is read as the operator's first overload both can be cast to (Integer before Long,
      Decimal, Quantity), which is what the reference translator writes, with a WARNING saying so
      and how to choose (`arithmetic-of-choices`).
    - `expression.rkt`: a criteria that names a FUNCTION answers a procedure of values (the
      measure observation).
  - **One rule left as it was, behind a parameter: the owner's to decide** (decided 2026-12-14:
    the specification's rule is the default, the last entry of this file).
    `current-subsecond-precision` (interp/compare.rkt; `CQL_SUBSECOND=combined` for a process).
    A time written to the second compared with one written to the millisecond: CQL's text says
    seconds and milliseconds are one precision (the comparison is decided); HL7's test suite and
    the reference engine answer null; MADiE's engine decides. The default is the suite's
    (`'distinct`): 75 of the eCQM cases agree with MADiE only under `'combined`, and the HL7 suite
    loses tests under it.
  - **Not followed, named**: CQL's `Message` of severity Error stops an evaluation here (MADiE's
    engine goes on: one case); four cases of one measure expect a numerator exclusion outside
    the numerator (the guide: "that subset of the Numerator"); a medication given by reference
    is still not followed (as before); 43 cases need two value sets the content does not carry
    (an unavailable value set is an error, never "no member").
  - ELM floors raised with it: FHIR 786 -> 788 of 803, QI-Core 1938 -> 1965 of 2144. TCK
    1820/1823, eCQM 71/76, QI-Core 188/190, QDM as they were.
  - Not done: composite scoring; a `subject` that is a Group or a Practitioner; a measure whose
    subject is no Patient (WHO's IMMZIND44, a library in `context Immunization`, is evaluated once
    a patient); `$collect-data` narrows by type, not by code; `$care-gaps` takes no `status`
    filter and no program; cumulative ("summary of summaries") reports.

- **What the two guides' packages state is generated, not typed** (2026-12-13; the owner, of the
  forms work in the fhir repository: "Is the spec being implemented by hand? I thought the IG
  packages should be downloaded and used to generate the implementation?"). Phases C and E had
  done by hand what a package carries: two OperationDefinitions copied into `definitions/`, and
  the urls and `value[x]` keys of eleven extensions typed as strings in three modules.
  - **target.rkt** (`racket -l cql/target` regenerates, `racket -l cql/target check` checks): two
    targets of the foundation's `fhir/codegen/guide`. `guides/cql/` from "Using CQL with FHIR"
    2.0.0 (`operations.rkt`: `evaluate-definition`, `cql-definition`; `extensions.rkt`: the 22
    extensions its profiles use, with `quantity-precision`, which the value mapping writes).
    `guides/cqfm/` from the Quality Measure guide 5.0.0 (its `$package` definition; 33
    extensions: its own cqfm-*, and `cqf-measureInfo` and `cqf-criteriaReference` from the
    extensions package). The packages are fhir-spec's (`inputs/` for the CQL guide and the
    extensions package). Generated files carry the banner and are never edited.
  - **The hand-written code names a definition, never a url**: operations.rkt takes the two
    OperationDefinitions from the generated module (`definitions/` is gone); fhir-values.rkt
    writes and reads `cqf-cqlType`, `cqf-isEmptyList`, `cqf-isEmptyTuple`, `data-absent-reason`
    and `quantity-precision` by their definitions (`extension-json`, `extension-value`,
    `extensions-of` of fhir/kernel/extension-definition: the value key is the definition's
    type); measure.rkt builds a supplemental Observation's `cqf-measureInfo` from its parts;
    scoring.rkt reads `cqfm-scoring`, `cqfm-populationBasis`, `cqfm-aggregateMethod` and a
    criteria reference under either spelling a package defines.
  - **One reading dropped, said**: scoring.rkt had also accepted `cqf-scoring`,
    `cqf-populationBasis` and `cqf-aggregateMethod` under `http://hl7.org/fhir/StructureDefinition/`
    — urls typed by guess, which no package here defines and no content uses (the 71 eCQMs and the vendored corpora write the four `cqfm-` urls 214 times and the others
    never).
    When an extensions package that defines them is an input, they are an `also` of the target.
  - `tests/guides-generated-test.rkt`: guides/ is a fresh generation (skipped with a note where a
    package is not installed); the four modules hold no extension url as text.
  - Every answer is what it was: the modules' own tests, the evaluate-operation test (the guide's
    published example), the measure tests and fhir-examples' ecosystem tests.


- **What the engine raises when a definition runs is an exception of the seam** (2026-12-13; found
  by the fhir repository's `PlanDefinition/$apply` over CPG's scenarios). The engine raises its own
  error value (a `cql-error`, no `exn`), and `expression.rkt` handed back `prepare`'s procedure as
  it was: an applicability condition that failed on a patient's data (`singleton from` of two)
  escaped every `exn:fail?` handler of the operation that asked it and ended the process.
  `prepared` wraps the run: a `cql-error` is an `exn:fail:expression` of kind `cannot-run` with
  the engine's words. `tests/expression-test.rkt`.

- **A choice member that is a profile of a datatype is read under the datatype's key** (2026-12-13;
  found calling CDC's opioid rules through CDS Hooks: fhir-examples' `ecosystem/hooks.rkt`). FHIR's
  `Dosage.doseAndRate.dose[x]` is a Range or a SimpleQuantity, and FHIR JSON writes the second as
  `doseQuantity`; `choice-keys` made the key from the member's own name (`doseSimpleQuantity`),
  which no resource holds. Every dose read as null — and CDC's morphine-equivalent calculation with
  it — in every corpus here without a word (none computes from a dose). The representation says it
  (`model/fhir-4.0.1.representation.rktd`, `choice-suffixes`: `FHIR.SimpleQuantity` is written
  `Quantity`; the model's eight such choices, R5's and R6's models through the same file).
  `tests/choice-profile-key-test.rkt` (fails without the line).

- **Codes from the guides' code sets, not typed** (2026-12-13; the fhir repository's CLAUDE.md, "The
  rule: everything is spec driven" and "Spec driven, all of it"). `target.rkt`'s two targets name
  the value sets the code writes codes of (`#:codes`), and `racket -l cql/target` generates
  `guides/cqfm/codes.rkt` (15 sets: a measure's population codes, report types and statuses, an
  Observation's, a List's, a Composition's and a Library's, a Bundle's type, issue types and
  severities) and `guides/cql/codes.rkt` (issue types and severities). measure.rkt, scoring.rkt
  and operations.rkt write a code as `(code:<set> "x")`, which does not compile when the set
  lacks it; scoring.rkt's nine population codes are constants made so (`pop:numerator`,
  `pop:denominator-exclusion`, … — provided, and measure.rkt reads them).
  `tests/spec-driven-test.rkt` (the foundation's `fhir/kernel/spec-driven`) reads the three
  modules' sources and fails on a published url or a code of those sets typed as text; its listed
  exceptions: `subject-list` (the operation's own `reportType` word), the v3-ActCode system url
  (CAREGAP is not in the R4 core package's copy of that code system, and no terminology package
  is vendored), and `boolean` as a population basis (a type's name). No answer changed: the
  measure and Library operation tests, the guides' generated-tree test and every floor are where
  they were.

- **Beside the other open-source CQL engines; a measure asked a patient at a time** (2026-12-13; the
  owner: performance of measures against the other open-source engines, and how compiling makes
  ours better). fhir-examples' `compare/cql-engines/` (README.md the method, committed first;
  RESULTS.md) runs the 71 eCQMs over their 3,509 MADiE cases in this package, cqf-fhir-cr 4.17.0
  (Java) and cql-execution 3.3.2 (JavaScript, given the published ELM), and the four fhir4ds
  measures at 200 copies.
  - Right: 3,378, 2,528 and 3,375 cases (3,452 for cql since the specification's seconds rule is
    its default, the next entry).
  - Warm median per case: 0.8, 8.6 and 70.6 ms.
  - At scale (Breast, 11,600 patients): 1.96 s on one thread, fhir4ds 4.5 s on four cores,
    cql-execution 766 s.
  - Attribution (`attribution.rkt`; the switches above): walked with every technique off 2.87 ms,
    walked 1.37, compiled to closures 0.79, the default 0.92 (level with closures on small
    patients). Even walked, this engine is 3 times cqf-fhir-cr: most of the lead is the engine
    being machine code and preparing a measure once. TESTING.md, "Measures, beside the other
    open-source CQL engines", has the tables.
  - **Found first, and fixed** (run.rkt, expression.rkt): `measure-results` with a `#:subject`
    (one `$evaluate-measure` a patient) took 55 ms a case. Each call built the member table of
    every ValueSet the content carries (hundreds, with large expansions), prepared the Library
    and made a new linker. Now:
    - `valuesets->terminology` reads a value set's members when it is first asked for;
    - a Held is kept by its Library resource for the next Context whose Libraries, ValueSets,
      fallback and packages are the same objects (`kept-held`, `content-snapshot`);
    - a linker is reused for EQUAL parameters, not only the same hash.

    Result: 0.5 ms a case. The population route had never shown it (one Context for every patient).

- **The seconds-and-milliseconds rule, measured both ways** (2026-12-13; the owner asked what
  following HL7's suite gives).

  The specification (CQL 2.0.0; clarified in STU4B#53/54, STU4#1912, FHIR-48482, FHIR-48867,
  FHIR-56137) says:
  - seconds and milliseconds are ONE decimal precision, a missing millisecond `.0`;
  - this holds for every comparison, interval relation, duration and difference;
  - EXCEPT "when explicitly comparing or calculating at the millisecond precision" (Authors'
    Guide), when the two are separate.

  FHIRPath made the same choice ("Defined seconds as a decimal rather than having a separate
  millisecond precision"), and this repository's FHIRPath engine follows it.

  `CQL_SUBSECOND=combined` now implements exactly that: `current-millisecond-named?`, set by
  `timing-op-eval` when the operator names millisecond.

  | | the default (`distinct`, HL7's suite) | `combined` (the specification) |
  |---|---|---|
  | HL7's suite | 1,820 of 1,823 | 1,817 |
  | the 71 eCQMs | 3,378 of 3,509 | 3,452 |

  - The 3 suite tests that move are the unqualified `…Null` tests. Their expected null
    contradicts the specification's sentence. Their `…PrecisionNull` twins, which name
    millisecond, pass under both rules.
  - Every millisecond value in the 74 eCQM cases that move is `.000`: serialization padding.
    One Observation writes one instant both ways.
  - Under `combined` the only unit test that fails is the one pinning `distinct`, which now
    parameterizes its rule.
  - **It is the default now** (2026-12-14; the owner: "Do this"). `current-subsecond-precision`
    is `'combined` unless `CQL_SUBSECOND=distinct`. The suite's floor is 1817 (the three named in
    TESTING.md), the eCQM floor in fhir-examples 3,452 and 60 measures whole. Every other floor
    where it was; `raco test -p cql` 1,909.
  - Reading the cases that moved found that cql-execution (MADiE's engine) is mixed: it reads
    seconds as a decimal in a DURATION (`durationBetween`, its comment citing the specification:
    the 75 cases are CMS1028's and CMS334's `difference in days between` in PCMaternal) and as
    separate precisions in a COMPARISON (`sameOrAfter` and the rest answer null when one side has
    a field the other lacks). One case goes the other way under the specification's rule:
    HFBetaBlocker `NUMERFail MedOrderCancelledDuringEnc`, a heart rate at 14:40:00 `during` an
    encounter from 14:40:00.000 (at its start here, a denominator exception; unknown there).
    The specification's text decides it as this engine now does: the case is classed `subsecond`.

- **A define of the Unfiltered context reads the records it is given** (2026-12-14, named, not
  changed). The engine links a library over ONE set of records (`library-linker` over the seam's
  `subject-data`), so through `cql/expression` with a subject, a define after `context Unfiltered`
  sees that patient's records, not every record. fhir-server's build (`store/build.rkt`, CQL rules) asks such a
  define with no subject instead. What a fix takes: the runtime carrying the unscoped data beside
  the patient's, and a retrieve reading by its enclosing definition's context, in all three
  evaluators.
