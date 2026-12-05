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
