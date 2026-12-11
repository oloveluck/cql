# Interpreter experiments

Ideas from programming-language implementation applied to this CQL engine, one at a time, each
stated as a hypothesis, measured, and kept here whether it won or lost. The engine is a closure
compiler over ELM (`interp.rkt`, "Two evaluators, one semantics" in CLAUDE.md); what is measured is
one patient's evaluation, the case clinical decision support and policies care about.

## The benchmarks

- **`tests/population-bench.rkt`** — Breast Cancer Screening's 58 MADiE test cases (QI-Core 2024),
  each copied 200 times, evaluated one patient at a time through one `library-linker`. A MADiE
  case holds a handful of records, so this measures the engine's fixed cost per patient: linking
  the libraries and running the logic over almost no data.
- **`tests/cds-bench/`** — decision-support rules (`CdsRules.cql`: the latest potassium, any high
  one, the stays with a high one — a `with … such that` join —, counts, low haemoglobin, the
  laboratory results) over three whole patients of the MIMIC-IV demo on FHIR (`extract.rkt`: the
  patients at the 10th percentile, the median and the maximum of records: 3,398, 6,180 and 54,427
  records, the last with 48,554 Observations). This is what a rule meets in a hospital.

Both check every round's answers against the first (and the population bench against the cases'
own MeasureReports), so a change that is fast and wrong fails the run.

**How to compare.** This machine's run-to-run spread is ±5–15% (it has neighbours). Two builds are
compared back to back, several pairs, the arms alternating; an experiment that can be switched off
at run time (`CQL_EXPERIMENT_OFF=NAME`, read once by `interp.rkt`) is compared within one build
with no recompilation between arms. An effect under ~5% on the population bench is below what
this machine can show and is reported as such. Racket CS's sampling profiler charges a closure
with no name to its caller's frame, so a profile points where to look and the benchmark decides.

## Results

| # | technique | hypothesis | result | kept |
|---|---|---|---|---|
| 1 | inline cache on property reads (`step-reader`, `node-property-reader`) | a compiled Property node looks the element up in the model at every read; keeping the last (model, class) → element answer at the node removes it | population bench: on faster in 5 of 6 pairs, ~4% by the best runs | yes (`PROPERTY_CACHE`) |
| 2 | names as interned symbols in a `hasheq` (the first step of lexical addressing) | the profiler charged 8.5% to looking operands up in a string-keyed hash | no difference (best runs 2597 vs 2617 ms; on won 2 of 6) — the 8.5% was the profiler's smearing | no: reverted |
| 3 | binding-time analysis: patient-independent definitions once per link | definitions that read no data could be computed once for all patients | not built: an analysis of Breast Cancer Screening's 10 libraries finds 1 of 37 definitions independent of the patient, and its 44 invariant subexpressions are mostly `null as Interval<DateTime>` casts | no (measured, not built) |
| 4 | one `Now()` per evaluation (the runtime reads the clock once) | each library of an evaluation read the clock for its own `Now()` (2.7% in the profile) | no measurable speed difference; kept because CQL defines `Now()` as the time the evaluation request started, which two libraries reading the clock can disagree on | yes (correctness) |
| 5 | record de-duplication by hash (CQL `union`) | `union` compares records pairwise and deeply | a MADiE patient sends 3.9 records a patient through it and never a pair: nothing to gain there | no |
| 6 | **polymorphic inline cache on overload dispatch** (`fitting-overload`) | a call the translator wrote without a signature (FHIRHelpers' implicit conversions: `ToString` has one overload per string type) tests every overload's operand types at every call; the winner depends only on the arguments' classes | **cds bench, largest patient: `Lab Count` 21,847 → 217 ms (100×), all rules 22.4 s → 0.78 s** | yes (`DISPATCH_CACHE`) |
| 7 | a record's class by its type name; references scanned, not matched | scoping a record to its patient ran a regular expression for its class and one for each reference | first code-filtered retrieve over 48,554 Observations 416 → 295 ms | yes |
| 8 | records partitioned by class once (`resources->data`) | each type asked filtered every record of the patient (54,427) again | the join's `[Encounter]` 56 → 4.6 ms; the first retrieve 295 → 243 ms; all rules 0.78 → 0.50 s | yes |
| 9 | a record's patient references read from its JSON by a reader resolved once per class (`json-path-reader`, as a retrieve's CodePath is) | scoping read each relationship path through the generic navigation, behind contract wrappers: ~5 µs a record | scoping the largest patient's 54,427 records ~200 → ~130 ms; held to the generic reading on 1,210 vendored records and 10,548 changed copies (`tests/patient-reach-test.rkt`) | yes |
| 10 | **an index of a class's records by code** (`code-groups`: records grouped by their (system, code) pairs at the code property, once a runtime) — indexing by the library's data requirements | each code-filtered retrieve tested every record of its class (~0.75 µs a record); whether a record matches depends only on its pairs, and 48,554 Observations hold a few hundred | every code-filtered retrieve after a class's first: `Creatinine Count` 48 → 0.4 ms, `Low Hemoglobin` 51 → 0.7 ms; building the index costs the first about 15 ms more | yes (`CODE_INDEX`) |
| 11 | a single-source query compiled to one loop (`compile-query`) | a compiled query handed its parts back to the shared query engine, which made a hash per row, copied it into the environment and found each part's closure again | with 12: `Lab Count` (two nested queries an Observation) 221 → 150 ms; each about half | yes (`QUERY_LOOP`) |
| 12 | a monomorphic inline cache at each function call site | a call without a signature built a key of its arguments' classes and looked the overload up in a table at every call | see 11 | yes (`CALL_SITE_CACHE`) |
| 14 | **an element's reading resolved once per class at the Property node** (`node-property-reader`: `class-reader`, `element-reader`, `wrapper`, `system-reader`) | a property read asked the model for the element, then `wrap` ran a regular expression over the type's name to tell a model class from a System type, and a primitive's value was converted after testing its type against ten names; all of that depends only on (class, element) | `Lab Count` 162–192 → 80 ms; the largest patient's rules 375–461 → 320 ms; the population bench 2,571 → 2,176 ms (−15%, faster in 4 of 4 pairs). Held to `read-property` over 12 million reads of every element of the vendored FHIR and QDM records and changed copies (`tests/property-reader-test.rkt`) | yes (`ELEMENT_READER`) |
| 13 | `exists` fused with its query (stop at the first row that holds) | `exists (X where …)` builds the whole filtered list | not built: what is left in `Lab Count` is reading properties, not building lists, and a fused `exists` would skip errors in later rows that the tree walker raises (the two evaluators must agree) | no (not built) |

**Together** (rows 1, 4, 6, 7 and 8 against the commit before them, three pairs of alternating
builds, medians):

| | before | after | |
|---|---|---|---|
| population bench, 11,600 patients | 2,832 ms | 2,689 ms | −5%, faster in 3 of 3 pairs |
| one whole patient, 3,398 records: all rules | 648 ms | 15.3 ms | 42× |
| 6,180 records | 1,778 ms | 42.3 ms | 42× |
| 54,427 records | 23,209 ms | 614 ms | 38× |

Every answer the same (the benchmarks check), and every gate of the package: 1,029 tests, the HL7
suite 1820/1823, the corpora's floors, the evaluator and kept-translation comparisons; fhir-server's
measure server 60/65.

**Round 2** (rows 9–12 against the commit before them, three pairs of alternating builds, medians):

| | before | after | |
|---|---|---|---|
| population bench, 11,600 patients | 2,874 ms | 2,572 ms | −11%, faster in 2 of 3 pairs, level in 1; rows 10–12 alone faster in 4 of 4 pairs (−6%) |
| one whole patient, 3,398 records: all rules | 15.4 ms | 11.4 ms | −26% |
| 6,180 records | 41.7 ms | 27.6 ms | −34% |
| 54,427 records | 615 ms | 496 ms | −19% |

Every answer the same, and every gate: 1,033 tests (with `tests/code-index-test.rkt`: the eCQM
definitions, the QI-Core cases and a constructed patient whose retrieves match several code groups,
each with and without the index; a planted slip in the index's ordering fails it), the evaluator
differential 0 differ, the HL7 suite 1820/1823; fhir-server's measure server 60/65. The first
retrieve of the largest patient did not get measurably faster (scoping gained, the index's build
spent it): what is left there is wrapping each record as a node and reading its properties.

**What the two benchmarks taught.** On the MADiE cases the profile is flat — about 190 operations a
patient (10 runtime libraries, 12 definitions, 24 function calls, 56 property reads, 22
retrieves, 27 queries) in ~230 µs, none dominant — and nothing tried there moved it by more than
the machine's noise. The pathology that mattered (#6: 450 µs an Observation, from overload
dispatch) was invisible there because no MADiE patient has enough records for it to add up; it
showed at the first whole patient. A benchmark of tiny inputs measures the fixed costs and hides
the per-record ones.

## Next, named

- The first retrieve of a class (the largest patient's `Potassium Results`, ~210 ms of its ~320)
  is scoping 48,554 records to the patient, wrapping each as a node and grouping them by code: the
  three are separate passes over the same records, and could be one.
- An evaluation links its libraries and wraps its records afresh; a patient asked several rules in
  succession (decision support at the point of care) pays it each time.

## The Core IR (phase 6 of fhir/docs/core-ir.md): the profile first (2026-12-11)

Measured before anything was built, to decide whether lowering ELM to the Core IR can pay. The
machine was shared (other agents' builds and tests): CPU time outside collection, the least of 7
rounds. The MIMIC-IV demo is NOT on this machine, so the whole patients are SYNTHETIC, in its shape
(a Patient, Encounters with periods, Observations of laboratory and chart items, potassium,
creatinine and haemoglobin among them, seeded random — scratch `synth.rkt`): 3,398 records (20
encounters), 6,180 (35) and 54,427 (120); 40% of the Observations laboratory, potassium values
uniform on 0–10 (so half are "high": the real share is far lower, which makes a nested loop longer).

**Where a whole patient's time goes** (`cds-bench.rkt` over the synthetic patients, 54,427 records,
all rules 1,219 ms): the first code-filtered retrieve (`Potassium Results`: scoping, wrapping and
grouping 48,554 Observations) 182 ms; `Latest Potassium Value` (a sort by `effective as dateTime`
over 2,182 results) 363 ms; `Stays With High Potassium` (Encounters `with` potassium results `such
that` value > 5.1 and the time `during` the stay) 566 ms; `Lab Count` (two nested `exists` queries
an Observation) 88 ms; the rest under 7 ms each. Two of the four are query shapes:
- **a sort re-evaluates its key at every comparison** (`sort-by-items`: ~24,000 comparisons, two key
  evaluations each, each a FHIRHelpers conversion that parses the dateTime again). The same sort with
  the key computed once an item (written by hand: `return Tuple { k: K, t: … } sort by t`): 324 ->
  11 ms.
- **a `with` evaluates its whole condition for every (outer, inner) pair**, and its inner source for
  every outer row. Written by hand: the inner-only conjunct (`value > 5.1`) applied once an item and
  the source kept, 465 -> 247 ms; with, besides, the inner-only part of the other conjunct (`K.effective`
  converted) once an item and the outer-only part (`E.period` converted) once a row, 465 -> 28 ms (17x).
On the MADiE cases (`population-bench.rkt`, Breast Cancer Screening, 2,900 patients, ~200 µs a patient)
the profile is as row 14 left it: retrieves and code filtering (code-filter-parts resolving a
CodePath per patient, membership) about a fifth, function calls a tenth, scoping a tenth, the rest
flat. None of the four measures with test cases (Breast, Cervical, Controlling Blood Pressure,
Diabetes > 9%) holds a `with` or `without`, and their sorts are over one to three items: **nothing an
IR pass does on query shapes can show on the population route.**

**The census** (scratch `census.rkt`: every library of the FHIR, QI-Core 2024, eCQM 2021 and QDM
corpora that translates, 172; every `with`/`without`, 408):
- a correlated EQUALITY conjunct a hash semijoin could key on (one side reads only the inner alias,
  the other only outer names): **0 of 408**. The joins on ids the corpora do write are inequalities
  (`Encounter2.id !~ Encounter1.id`) or a function (`references(M)`); 161 have a conjunct that reads
  the inner alias alone (`OralAnticoagulant.status = 'active'`: a filter on the inner source).
- a maximal part of the condition that reads only the inner alias and holds a call (a function, an
  operator, a conversion): 313; one that reads only outer names: 336; either: **385 of 408**.
- an inner source that reads no alias of the query: 408 of 408 (it is evaluated again for every row).
So the semijoin the research survey names cannot pay on any published library here; what can is the
general case it rests on — decorrelation of a `with`'s condition by keeping, at first use, each part
that depends on one side only (per inner item, per outer row), and the inner source once a query
evaluation — and a sort's key kept once an item. Both are exact under CQL's semantics by first use
(the value, and an error raised where and as it is raised now: below). Neither shows on the
population route; both show on a whole patient. Built on that measurement: CLAUDE.md, "CQL through the Core
IR"; measured: below.

## The Core IR: as built and measured (2026-12-11)

What was built on the profile above is in CLAUDE.md, "CQL through the Core IR". The arms: `compiled`
(interp.rkt's closure compiler, the default), `ir-closure` (ELM lowered to the Core IR and run by the
staged back end, no pass), `ir-closure+passes` (with `decorrelate` and `sort-keys`). CPU time outside
collection, the least of 25 rounds, the arms alternated 5 times in one process; the machine shared
with other agents' builds and tests (1-minute load 2 to 4.7 throughout: it never fell under 1.5 while
these were taken), so a few percent is noise. Every round's answers compared between the arms.

**Whole patients** (the synthetic MIMIC-shaped patients of the profile; scratch `irbench.rkt`, ms):

| records | compiled | ir-closure | ir-closure+passes |
|---|---|---|---|
| 3,398 | 39 | 37 | 11 |
| 6,180 | 84 | 84 | 24 |
| 54,427 | 1,007 | 965 | 289 |

Per rule on 54,427: `Latest Potassium Value` 304 / 303 / 27 (`sort-keys`: the key converted once an
item); `Stays With High Potassium` 481 / 456 / 42 (`decorrelate`: the potassium results' value test
and effective time once an item, the stay's period once a row, the inner source once a query);
`Potassium Results` 138 / 135 / 145 and `Lab Count` 73 / 61 / 64 (a retrieve and two `exists` the passes
cannot help: no part of them is evaluated twice). So the passes take a whole patient 3.5x; the route
without them is level with the compiled evaluator.

**The population route** (the four QI-Core measures' MADiE cases, copied; scratch `popbench.rkt`,
µs a patient; populations equal arm to arm):

| measure | patients | compiled | ir-closure | ir-closure+passes |
|---|---|---|---|---|
| Breast Cancer Screening | 1,740 | 169 | 182 | 184 |
| Cervical Cancer Screening | 2,900 | 88 | 92 | 91 |
| Controlling High Blood Pressure | 900 | 279 | 289 | 297 |
| Diabetes Glycemic Status > 9% | 1,075 | 235 | 249 | 247 |

3 to 8% slower, the passes changing nothing, as the profile said they could not (no `with`, sorts of
one to three items). A sampled profile of each route (Breast) shows the same functions in the same
proportions (retrieval, terminology, conversions, overload dispatch): the difference is spread thin
over the IR's frames (a vector a `let` and a loop item, where interp.rkt extends an immutable hash)
and the runner's look-up of a node's compiled closure. Not chased further: it is within what the
route costs, and the route is opt-in.

**Constant folding: measured, not built** (scratch `fold-census.rkt`). Calls the lowered corpus
libraries make of constants alone (no variable, data, clock, parameter or call of a library function),
not already constants (literals and quantities are computed when compiled): FHIR corpus 292 (24 in a
loop body), QI-Core 645 (294), eCQM 80 (29), QDM 137 (7), FHIRHelpers and the shipped libraries 93
(0) — lists of literal codes and strings, constant intervals, `ToDecimal` of an integer literal. Out
of a loop each is evaluated once a definition; in a loop, `decorrelate` already keeps every
loop-invariant costly part once a loop run (a constant list among them), and on the population route
the passes arm is level with the arm without them. There is nothing left for a fold to win. No call
of `and`/`or`/`implies` has two constant operands, so the Boolean rewrites have nothing to rewrite;
not built, so not checked exhaustively.

**Held** (the details in CLAUDE.md): the IR differential (HL7 suite 3,590, ELM corpus 565, eCQMs
2,051, six arms, every lowered program verified) 0 differ; generated queries 32,000 asked over three
seeds, 0 differ. The TCK 1820/1823 under every IR configuration.

## FHIRHelpers native (2026-12-11)

Hypothesis (the owner's): interpreting FHIRHelpers at every call is a large share of a measure's
time, and the library should be part of the engine. Measured first, Breast Cancer Screening's MADiE
patients copied 100 times, temporary counters in `call-library-function`:

| | a patient |
|---|---|
| closure calls (any node) | ~680, a few ns each: dispatch 1–2% |
| FHIRHelpers calls | ~8, 8.4 µs each: 69 µs, 23% |
| `ToValue` alone (11,680 calls of Breast's 1,160 patients) | 104 ms of 836 |

So not machine code per node (FHIRPath's ir-chez said the same), but the library's functions done
natively: the call's operand hash and environment copy, the `case` of thirty `is` tests in `ToValue`
(now chosen once per class), the query in `ToConcept`. Then `ToInterval(Period)` stayed at ~8 µs
with or without a native: reading a dateTime parsed its text every time (3.5 µs), now remembered by
the text (0.5 µs).

Result (least CPU of seven rounds, two alternations; "before" = the committed code):

| measure | before | natives off (dates cached) | natives on |
|---|---|---|---|
| Breast Cancer Screening | 278–287 µs | 256–261 | 213–223 |
| Controlling High Blood Pressure | 460–462 | 421–429 | 310–329 |

Kept. Held by tests/native-test.rkt (CLAUDE.md, "FHIRHelpers native in the engine").

## Names and keys resolved once, not hashed for every patient (2026-12-11; the fhir repository's docs/ir-optimization-plan.md, M3)

The plan's CQL milestone named four ideas (nullness and typed operators, function inlining, a
retrieve's date filter answered from an index). Measured first, the population route's time was
none of them.

**The profile** (`ControllingHighBloodPressureFHIR`, 60 MADiE cases, the default evaluator; a
sampling profile, then counters in an instrumented copy of the engine, then the unit costs timed):
a patient has 4.3 records and runs 25.6 retrieves, 22.8 of them filtered by code; 54 references to
definitions, parameters and terms; 45 function calls (20 of them a body run); 10 runtime libraries
are made. And nearly every one of those looked something up by hashing TEXT, again for every
patient, because the tables are the patient's own:
- a reference found its definition by name in the patient's runtime library: the statement by
  name, the promise by name, the promise stored by name (three look-ups of ~100 ns);
- a retrieve asked the runtime's caches with keys built for the call — `(cons model type)`,
  `(cons (cons model type) property)`, `(vector 'code-groups model type property)`, `(list model
  type property)` for the code path — 200 to 280 ns each to hash (timed: 211, 199, 282 ns; a
  value-set url 105), four or five a retrieve, and split its property's text at the dots each time
  (a regular expression: ~1 µs);
- a call chose its overload again (the call site's cache was keyed by the PATIENT's runtime
  library), a qualified reference found its library by alias, and each include of each library
  was looked up by `(cons name version)`.
With four records a patient, most retrieves find no record of their class and did all of it anyway.

**Built** (the plan's "a slot per name, resolved when the closure is built", applied to a
library's own names; exact — the same values, errors and order of evaluation):
- *Slots* (interp.rkt `slot-index`, `lazy-table`, `table-reader`, `target-reader`): a library's
  definitions, parameters, terms and include aliases are numbered once (library-tables); a
  runtime library holds a vector for each; a compiled reference keeps its slot with the library's
  index (the same object for every patient).
- *A call site's choice is the library's* (`site-overload` keyed by the library's function table,
  the `(name . signature)` table shared by its runtime libraries).
- *A retrieve's plan* (`retrieve-plan`, per node): its class, how its code property is read
  (`code-reader`), the mapped value sets' reader, and the KEYS of its answers in a runtime's caches —
  one opaque object each (`class-key`, `property-key`), hashed by identity. A retrieve of a class
  the patient has no record of answers nothing once its codes are evaluated.
- *A library is linked by an object standing for its name and version* (run.rkt `linked-name`).
- The IR route's back end reads the same slots (ir/closure.rkt).

| measure, µs a patient (the least CPU round of 7; two alternations with the committed code shadowing the package) | before (99c8afe) | slots and call sites | all |
|---|---|---|---|
| Controlling High Blood Pressure | 305–322 | 283–312 | 215–218 |
| Breast Cancer Screening | 216–243 | 196–199 | 148–155 |

The IR route against the default after it (least CPU of 7 rounds, two alternations): blood
pressure 1,378–1,426 against 1,346–1,359 ms for 6,000 patients (2 to 5% slower; it was 3 to 8%),
breast 894–908 against 880–911 (level).

**The plan's own four, by what was counted:**
- *Function inlining* (H): 20 bodies a patient at about 0.4 µs of binding each, 4% of a patient.
  Under its 10%: not built.
- *Typed operators, nullness* (A, B): operators are not in the profile's first thirty lines
  beyond one closure at 4.6%; no workload here spends its time in them. Not built.
- *A date filter from an index* (I): shows only on a patient with thousands of records under a
  measure that filters by its period; the MADiE cases hold four records and the whole-patient
  rules (tests/cds-bench) filter by no period. No workload to measure it on: not built, not
  refuted.
What is left a patient, counted: ~700 look-ups by identity (25 ns each), 74 operand look-ups by
name and 20 operand tables built (the IR route has frames for these), 21 value-set memberships at
about 0.4 µs (a url and a `(system . code)` pair hashed), 10 runtime libraries made.

Held: the evaluators' differential (3,590 suite results, 565 ELM-corpus, 2,051 eCQM: 0 differ),
the IR route's six arms (0 differ), kept translations 0 of 2,051, natives on and off 0 differ, code
paths 19,472 compared, every measure floor (eCQM 71/76, QI-Core 188/190, QDM 31/31 and 16/26).

## The IR route as the default (2026-12-11)

The owner's decision, after "Names and keys resolved once" brought the route to within a few percent
of the closure compiler on populations. Measured before the switch, the arms alternated on one
machine: loading 268 -> 308 ms a process; `raco cql --tck` 645 -> 781 ms (every expression lowered,
passed, verified and run once: the worst case for a route that compiles more); a measure over one
patient from the command line 918 and 932 ms; Controlling High Blood Pressure 225-231 -> 232-244 µs
a patient, Breast Cancer Screening 152-160 and 155-161. A whole patient (54,427 records) 1,007 ->
289 ms, measured when the passes were built. Kept: `CQL_ELM_EVALUATOR=compiled|tree`.

## A tier before the IR (2026-12-11)
**Hypothesis.** The route through the Core IR costs every node its lowering (about 28 µs) and a
process its modules (40 ms), and repays it only in queries over data and in nodes evaluated many
times; the walker in front of it gives one-shot work its old speed and costs populations nothing.

**Measured first.** `raco cql --tck` (3,600 expressions, each run once), least of six runs: the
IR at once 704 ms, the walker 552, the baseline of 2026-12-09 551. Of the suite's 1,835
expressions 44 are queries, all over literals.

**Built** (interp.rkt, "the tier"; CLAUDE.md has the rules): `'tiered` is the default evaluator —
a node that holds a query over data is the IR's at once; any other is walked until its walks have
visited 1,000 nodes; a function body called from a tiered walk is asked of the tier.

**Three cuts.** (1) Every query to the IR at once: the suite 603-610 ms (the 44 literal queries
load the IR's modules and are lowered). (2) A query that reads nothing but its own text is walked
like any other node: 545-563 ms. (3) The promoted path made two look-ups a node (the tier's box,
then the IR's own table): the box now holds the node's compiled form.

**Result** (alternated on one machine; four alternations for the populations):

| | IR at once | tiered |
|---|---|---|
| `raco cql --tck` | 686-704 ms | 545-563 ms |
| Controlling High Blood Pressure, a patient | 215.8-221.7 µs | 218.6-221.7 (one run 228) |
| Breast Cancer Screening, a patient | 145.1-153.4 µs | 150.0-152.3 |
| eight rules over a patient of 3,398 / 6,180 / 54,427 records | 20.1 / 36.5 / 385 ms | 20.3 / 36.3 / 390 |

Kept: the one-shot command is the baseline's again, and the rest is inside this machine's noise.
