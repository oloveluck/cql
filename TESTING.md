# Testing cql

Every suite is vendored with its source and license (`tests/vendor/*/SOURCE.txt`) and gated by a floor
that only rises. `raco test .` runs them all; the commands below run one with its report.

## Results

| Suite | What it checks | Result |
|---|---|---|
| HL7 CQL suite (cqframework/cql-tests) | each expression compiled to ELM, run, and compared with the expected value | 1820/1823 |
| Published libraries (FHIRHelpers, CQF Measures, the CQL IG) | each of 32 libraries parses and compiles; each definition's ELM compared with the reference translator's | 32/32 compile; 786/803 definitions ELM-identical |
| QI-Core libraries (cqframework/ecqm-content-qicore-2024, `tests/qicore-elm-corpus-test.rkt`) | the 98 libraries of the 2024 eCQMs, written against QI-Core 4.1.1: each parses and compiles to ELM over FHIR; each definition's ELM compared with the reference translator's (3.25.0) | 98/98 compile; 1938/2144 definitions ELM-identical |
| QI-Core eCQMs (`tests/qicore-measure-test.rkt`) | Breast and Cervical Cancer Screening, Controlling High Blood Pressure, Diabetes Glycemic Status > 9%, over their 190 MADiE test cases: populations against each case's MeasureReport | 188/190 |
| QDM libraries (cqm-execution's fixtures, `tests/qdm-elm-corpus-test.rkt`) | 42 libraries (QDM 5.0.2 to 5.6) and the ELM their measure documents carry | 41/42 compile; 559/723 definitions ELM-identical (older translators) |
| QDM measures (`tests/qdm-measure-test.rkt`) | 19 measures over 33 cqm-models patients: cqm-execution's own assertions (proportion, several population sets with strata, continuous-variable and ratio observations), then the expected values stored in the patients | all 31 assertions; 16/26 stored |
| ELM shapes (`tests/elm-shape-test.rkt`) | construct by construct, the ELM the corpora made this translator write (a union chain's grouping, `ValueSet contains x`, a point beside an interval, a multi-source query's return, an aggregate, typed lists, branches of different types, Skip/Take/Tail as Slice …), each with the value it evaluates to | passes |
| Mapping models (`tests/mapping-model-test.rkt`) | QI-Core and US Core over FHIR JSON: profile retrieves, mapped elements, QI-Core's NotDone value set, `convert … to days` | passes |
| eCQMs (cqframework/ecqm-content-r4-2021) | four measures over their 76 test patients: populations against the expected results | 71/76 |
| Evaluator differential | the compiled evaluator against the tree walker, result by result, over the three corpora above | 0 of 6,206 results differ |
| The parser and the published grammar (`tests/descent-test.rkt`) | the parser in use (`parser/descent.rkt`, written by hand) against the parser brag builds from the published grammar (`parser/grammar.rkt`, a port of the cql.g4 HL7 posts for CQL 2.0.0, loaded by this test alone): the same tree, or a refusal at the same token, for every distinct definition of every library the repository holds, every HL7 suite expression and output, generated expressions, libraries and token soups (seeded), a generated group for each form where cql.g4's reading is decided by more than the next token and for 2.0's new keywords and trial-use forms, mutants, and every sequence of up to two tokens of every kind (three of thirty kinds, four of eleven) | 0 of 100,997 texts against the law (11,937 the same tree, 88,856 refused at the same token); on 204 generated texts the grammar reads two ways brag's parser takes the other reading (or, at one, none), and the parser's tree is checked against the grammar's rules; none of those is a library's definition or a suite's expression. A text holding a token the port has no rule for (`;`, and 2.0's `#`, `~in`, `~contains`) need only be refused by both |
| The parser and the tokenizer against the grammar HL7 posts (`tests/antlr-test.rkt`, where `CQL_ANTLR` names the ANTLR 4.13.2 jar) | HL7's cql.g4 and fhirpath.g4 as posted with the specification (CQL 2.0.0, `tests/vendor/grammar`; then 1.5.3, `tests/vendor/grammar/1.5.3`), unchanged, given to ANTLR: its lexer and parser against the tokenizer and parser in use over the same texts as above (98,975 distinct), and its lexer over every string of up to three of 41 characters (70,643) | CQL 2.0.0, the gate: the same tokens on every text but those holding `;` (a token here, none there: 4,163), `%` (`%name`, not read here: 4,032) or a quote closed only by an escaped one (3); the same verdict on every text but 1,132 that put a definition after a statement (cql.g4 has them in order), 107 holding CQL 1.3's `timezone` (read here, a name there; 2 are FHIRHelpers' own definitions) and 298 that reach 2.0's trial-use forms this parser does not read (directives 5, `~in`/`~contains` 204, `union all` 56, `define context`/`type`/conversion 30, `include … bind` 3); the same refused token on 85,623, inside ANTLR's lookahead on 509 more; the same nesting on all 10,885 both read (6,700 of them the libraries' definitions and the suites' expressions). CQL 1.5.3, also held: the same, but for what 2.0 changed (its keywords, names there: 1,243; its marks: 4,781; `using A.B called M` and empty braces, refused there: 86); same nesting on 10,827 |
| The tokenizer and the published token rules (`tests/lexer-test.rkt`) | the tokenizer in use (`parser/lexer.rkt`, written by hand) against `parser/lexer-rules.rkt` (a br-parser-tools lexer of cql.g4's tokens, loaded by this test alone): the same tokens — type, value, line, column, position, span — or the same error at the same place | 0 differ over 97,811 corpus texts, 107,653 sequences of the keyword words with every kind of space between, every string of up to four of 32 characters (1,082,400) and of up to six of the 9 a date, a time or a number turns on (597,870) |
| Code paths | a retrieve's statically resolved code path against the generic navigation, over 65 (type, property) pairs, the eCQM data, the R4 IG examples in fhir-spec and mutants of each resource's code element | 0 of 19,472 differ |
| Any data model (`tests/any-model-test.rkt`) | a model made from logical models, and one from a ModelInfo document in a model directory, each with data in its own JSON shape: retrieves by value set and code, the Patient context through the model's relationships, ages, choices, lists, nested classes | passes |
| The guide (`tests/guide-test.rkt`) | every CQL example in guide.md translates; the worked example and the common problems it describes behave as written | passes |
| The manual (`tests/docs-test.rkt`) | scribblings/cql.scrbl renders with no broken reference to its own sections or bindings | passes |
| Model neutrality (`tests/model-neutral-test.rkt`) | the engine's modules name no data model (no FHIR, its elements or FHIRHelpers) in their code | passes |

When FHIR became one model among others (2026-11-08), every outcome of the previous engine was
recorded and compared with the new one, value by value: 3,608 suite expressions and outputs, 565 corpus
definitions, 2,051 eCQM definitions and 76 eCQM population results. None differ.

## The misses, named

**QI-Core eCQMs, 2:** two Diabetes > 9% cases (`NUMPass HbA1cGreaterThan9`, `NUMPass GMIGreaterThan9`)
describe a 9.1% result, but their exported Observation's value is a SNOMED concept; the expected
reports follow the description, not the data.

**QDM stored values, 10**, each named in `tests/qdm-measure-test.rkt`: QDM 5.3 measures that read
`principalDiagnosis` over QDM 5.5 data, which no longer has it (cqm-execution disables its own tests
of these cases); stored observations that predate cqm-execution's current results, which this engine
gives; a stored stratum the patient's data contradict; and one library definition the reference
translator could not translate either.

**HL7 suite, 3:**
- `Floor(2147483648)` and `Floor(-2147483649)` expect out-of-range Integer literals to evaluate,
  while `ValueLiteralsAndSelectors` requires the same literals to be errors. The corpus contradicts
  itself; this engine follows the literal rule.
- `days between DateTime(2014, 1, 15) and DateTime(2014, 2)` expects the uncertainty interval
  `[17, 44]`, against the `[16, 44]` the same corpus's arithmetic gives.

**eCQMs, 5**, each a problem in the corpus's expectations rather than the engine (`tests/measure-test.rkt`
names them):
- two colorectal timezone cases, `…-FAIL-…-TZoffset-07`, that are screened at every offset east of
  −09:00, so their "FAIL" labels hold only for a period anchored at −10:00 or further west;
- `numer-EXM130-FitDNA-FAIL-category-laboratory`, identical to the passing `FitDNA-3yr` case apart
  from its ids;
- `denomexcl-CMS122-Patient`, whose MeasureReport gives initial population 1 and denominator 0, while
  the measure defines its denominator as its initial population;
- `no-ip-CMS122-Patient`, whose MeasureReport leaves out a patient that meets every initial-population
  criterion.

**Published libraries:** the 17 definitions whose ELM differs are printed by
`tests/elm-corpus-test.rkt` (and the QI-Core and QDM ones by their tests), classified by the nodes
at the first difference — what the reference wrote and what this translator wrote there
(`Union | Retrieve`, `FunctionRef:ToConcept | Property.code`). The largest classes left:
- `Union | Retrieve` (QI-Core, 56): the reference translator follows a code element through a
  reference — `[MedicationRequest: "VS"]` is also the requests whose `medication` references a
  Medication coded in the value set. Not written here yet (the manual's Limits say so).
- a property of a value typed as a choice of resources (`ToValue | Property.performed`): the reference
  resolves the property on each member.
- EXM108's lists of mixed resource types passed through `Coalesce` and `in`.
- `Example/includesOrStartsDuring`: the two packages' translators pick different choice members.

What the comparison leaves out, because the corpus packages' translators disagree with each other
or because it carries no meaning: translator metadata (localId, locator, annotations, result types,
signatures), empty lists, structural `type` tags, `strict: false`, the forms around value sets, a
false `lowClosed`/`highClosed`, an empty String literal's `value`, a Ratio's parts' `type`, and the
order of a ChoiceTypeSpecifier's choices (in the reference, a hash set's iteration order).
`tests/elm-shape-test.rkt` pins, construct by construct, the shapes the corpora made this
translator write.

## Running them

```sh
raco test .                          # everything, with the floors
raco cql --tck [-v]                  # the HL7 suite; -v lists every failure
raco test tests/elm-corpus-test.rkt  # the published libraries, with the differences classified
raco test tests/measure-test.rkt     # the eCQMs
raco test tests/evaluator-test.rkt   # the evaluator differential
raco test tests/code-path-test.rkt   # the code-path differential
racket tests/coverage.rkt            # the HL7 suite by suite and by failure kind
racket tests/bench.rkt               # timings under both evaluators
```

## Performance

`tests/bench.rkt` times the HL7 suite end to end, an evaluation loop, and the eCQM corpus, each under
the tree walker and the closure compiler (`CQL_ELM_EVALUATOR=tree|compiled` selects one for a process; the default walks a definition first and takes the route through the Core IR once it has earned it, `tests/ir-evaluator-test.rkt`). On the 76 eCQM patients, with
their data read up front, one patient takes about 0.32 ms.

Translating used to be parsing, mostly: brag's parser of the grammar cost about 60 µs a token, and
translating the 98 QI-Core libraries was 13 s of parsing and 0.4 s of everything else. A definition is
parsed once (the same definition met again — in another library, under another file name, in a
document being edited — is not parsed again). Since 2026-11-14 a parser written by hand reads every
text, and since 2026-12-07 a tokenizer written by hand too: every `.cql` file of the repository (190)
is cut into tokens in 42 ms (450 with the br-parser-tools lexer) and parsed in 329 ms, cold (815 with
the parser and lexer before that day).
