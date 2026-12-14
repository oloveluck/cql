#lang scribble/manual
@(require (for-label racket/base racket/contract
                     cql/parser/parse cql/compile cql/elm/json cql/elm/read cql/interp cql/run cql/measure
                     cql/operations cql/fhir-values
                     cql/value cql/error cql/model/modelinfo cql/cqm cql/workspace cql/population
                     (only-in fhir/parallel default-workers)))

@; tt : code inside a sentence, exactly as typed (scribble's own tt would turn -- into a dash and
@; 'x' into curly quotes)
@(require (only-in scribble/core element))
@(define (tt . text) (element 'tt text))

@title{cql: Clinical Quality Language}

@hyperlink["https://cql.hl7.org/"]{Clinical Quality Language} (CQL) is how health care writes down
clinical logic so that a computer can run it and a clinician can still read it: "women aged 50 to
74 with no mammogram in the last two years", "patients whose latest HbA1c is above 9 %". It is the
language quality measures and decision-support rules are published in.

This package runs CQL. You write a @italic{library}, a file of named definitions, and run it over a
patient's record. Each definition gets a value for that patient: true or false, a number, a date, a
list of the records that matched. A mistake in the library is reported at its line before anything
runs.

Part of the @hyperlink["https://oloveluck.github.io/fhir/"]{fhir} family of FHIR languages and tools.

@table-of-contents[]

@section{What you can do with it}

@itemlist[
@item{@bold{Ask a question of one patient's record}: @secref["first"].}
@item{@bold{Check a library as you write it}: every definition is checked against the shape of the
data, and a misspelt name is reported with the one you probably meant.}
@item{@bold{Compute a quality measure}: which patients count in the denominator and the numerator
(@secref["measures"]).}
@item{@bold{Use a library from a program}: as a function from a patient's data to answers
(@secref["module"]).}
@item{@bold{Work over data that is not FHIR}: QI-Core, US Core, QDM, or a model of your own
(@secref["models"]).}]

@section[#:tag "first"]{A first example}

@bold{1. Install} the tools as the @hyperlink["https://oloveluck.github.io/fhir/"]{family's front
page} describes. The command is then @tt{raco cql} (or @tt{cql}, if you built the standalone tools).

@bold{2. Have a patient.} A patient's record is a folder of FHIR resources as JSON files. Here it is
three files in @tt{patient/}: the patient, and two HbA1c results (a blood test used to follow
diabetes), each naming the patient it belongs to.

@verbatim|{
{"resourceType": "Patient", "id": "ann", "gender": "female",
 "birthDate": "1974-12-25"}

{"resourceType": "Observation", "id": "a1c-1", "status": "final",
 "code": {"coding": [{"system": "http://loinc.org", "code": "4548-4"}]},
 "subject": {"reference": "Patient/ann"}, "effectiveDateTime": "2025-03-01",
 "valueQuantity": {"value": 7.2, "unit": "%",
                   "system": "http://unitsofmeasure.org", "code": "%"}}
}|

The second result is the same with id @tt{a1c-2}, date @tt{2025-09-01} and value @tt{9.4}.

@bold{3. Write a library}, @tt{adults.cql}:

@verbatim|{library Adults version '1.0.0'
using FHIR version '4.0.1'
include FHIRHelpers version '4.0.1'

codesystem "LOINC": 'http://loinc.org'
code "HbA1c": '4548-4' from "LOINC"

context Patient

define "Female": Patient.gender = 'female'
define "Age": AgeInYears()
define "Adult Female": "Female" and "Age" >= 18

define "HbA1c Results": [Observation: "HbA1c"]
define "Tested": exists "HbA1c Results"
define "Highest HbA1c": Max("HbA1c Results" O return (O.value as Quantity).value)}|

Reading it from the top:

@itemlist[
@item{@tt{using FHIR} says the data is FHIR, so the library can talk about @tt{Patient} and
@tt{Observation}. @tt{include FHIRHelpers} brings in the standard helper library that lets you
compare FHIR values with plain ones (@tt{Patient.gender = 'female'}). It comes with this package.}
@item{@tt{codesystem} and @tt{code} give a name to the code for an HbA1c test, so the logic below can
say @tt{"HbA1c"} instead of a number.}
@item{@tt{context Patient} means every definition is about one patient at a time.}
@item{Each @tt{define} names an answer. A definition can use the ones above it:
@tt{"Adult Female"} is built from @tt{"Female"} and @tt{"Age"}.}
@item{@tt{[Observation: "HbA1c"]} is a @italic{retrieve}: the patient's Observations with that
code. The last line takes the number out of each and keeps the largest.}]

@bold{4. Run it} over the patient:

@verbatim{
$ raco cql adults.cql --data patient/ --now 2026-01-01 \
    --define "Adult Female" --define "Tested" --define "Highest HbA1c"
Adult Female: true
Tested: true
Highest HbA1c: 9.4
}

@litchar{--define} picks the answers to print; without it you get every definition, including the
two matching Observations in full. @litchar{--now} fixes today's date, which @tt{AgeInYears} needs:
leave it out and the age is as of today.

@bold{5. Make a mistake.} Write @tt{AgeInYear()} and the library is refused, at the place:

@verbatim{
$ raco cql adults.cql
adults.cql:11:15: cql compile error: in define "Age": unknown function 'AgeInYear'
  (did you mean `AgeInYears` or `AgeInYearsAt`?)
 11 | define "Age": AgeInYear()
    |               ^^^^^^^^^
}

Run without @litchar{--data}, a correct library prints its @italic{ELM}: the form CQL is translated
into before it runs, which is what other CQL engines exchange (@secref["words"]).

@section{Writing a library}

A file is one library: a header, then definitions.

@itemlist[
@item{@bold{The data model.} @tt{using FHIR version '4.0.1'} is what makes @tt{[Observation]} and
@tt{O.code} mean something. Other models are in @secref["models"].}
@item{@bold{Names.} A name with spaces is written in double quotes (@tt{"Adult Female"}); text is
written in single quotes (@tt{'female'}).}
@item{@bold{Retrieves.} @tt{[Observation]} is all of the patient's Observations;
@tt{[Observation: "HbA1c"]} only those with that code; @tt{[Observation: "Diabetes Labs"]} those
whose code is in a value set you named with @tt{valueset "Diabetes Labs": '<its url>'}.}
@item{@bold{Queries.} @tt{"HbA1c Results" O where O.status = 'final' return O.value} reads "for each
result O, keep the final ones, give its value". @tt{sort by}, @tt{First}, @tt{Last}, @tt{Count},
@tt{Max} and the rest work on the list.}
@item{@bold{Parameters.} @tt{parameter "Measurement Period" Interval<DateTime>} declares an input
that is given when the library runs.}
@item{@bold{Other libraries.} @tt{include Common version '1.0.0' called C} lets you write
@tt{C."Some Definition"}. An included library is looked for beside the file.}
@item{@bold{Nothing there.} A missing value is @tt{null}, and most operations on null give null:
comparing a result with no value to 9 is neither true nor false. @tt{Coalesce}, @tt{exists} and
@tt{is null} are how you say what should happen then.}]

Two things catch most newcomers:

@itemlist[
@item{@bold{Forgetting FHIRHelpers.} Without @tt{include FHIRHelpers}, @tt{Patient.gender = 'female'}
compares a FHIR value with a plain one. The library is refused with a message naming the include to
add.}
@item{@bold{Dates that can be written two ways.} An Observation's time is either one moment
(@tt{effectiveDateTime}) or a span (@tt{effectivePeriod}). @tt{O.effective during "Measurement
Period"} reads only the span, so a result with a single moment gives null. Say which you mean:
@tt{(O.effective as dateTime) during "Measurement Period"}. The translator warns about this, with
the cast to write.}]

The language itself is described at @hyperlink["https://cql.hl7.org/"]{cql.hl7.org}. The
repository's @tt{guide.md} has a cheat sheet and worked recipes (the latest value per patient, a
time window, "never tested"), each one run by the tests.

@section{Running it}

@subsection{Command line}

@tabular[#:style 'boxed #:sep @hspace[2]
(list (list @tt{raco cql lib.cql} "the ELM JSON")
      (list @tt{raco cql lib.cql --data patient/} "run it; every definition as name: value")
      (list @tt{raco cql lib.cql --data bundle.json --define Tested} "just the named definitions; repeat it")
      (list @tt{raco cql lib.cql --data p/ --now 2026-01-01} @elem{what @tt{Today()} and @tt{Now()} answer, so a result can be repeated})
      (list @tt{raco cql lib.cql --data p/ --valuesets vs/} "ValueSet resources (with expansions) for the library's value sets")
      (list @tt{raco cql measure.cql --data p/ --libraries libs/} @elem{includes found as @tt{libs/<Name>.cql}; else beside the file; else the bundled FHIRHelpers 4.0.1 and 4.4.000})
      (list @tt{raco cql lib.cql --data p/ --parameter "Measurement Period=Interval[…]"} "a parameter as a CQL expression; repeat it")
      (list @tt{raco cql lib.cql --data patient.json} "a QDM patient document (cqm-models) is one patient's record too")
      (list @tt{raco cql --tck [-v]} "the cqframework/cql-tests suite, floor-ratcheted"))]

@litchar{--data} is one patient's record: a folder of JSON files, one file, or a Bundle. Every
mistake in a library is reported, not just the first; @litchar{--format text|json|outcome} chooses
the form (text for a person, JSON or a FHIR OperationOutcome for a program). The command exits with
0 when all is well, 1 on a CQL error and 2 when it was called wrongly.

@subsection[#:tag "module"]{As a module, from Racket}

A CQL file whose first line is @tt{#lang cql} is a Racket module, so a program can require it and
call it. The library is checked and translated when the program is built: a mistake in the CQL
stops the build, at its line, and the built module keeps the translation, so loading it translates
nothing. @tt{raco make} builds it again when the file or a library it includes changes; a program
run without building first (@tt{racket main.rkt} over stale compiled files) runs what was last built,
as for any Racket module.

@racketblock[
(require json (only-in "adults.cql" evaluate))
(define (read-file f) (call-with-input-file f read-json))
(define record (map read-file '("patient/patient.json" "patient/a1c-1.json" "patient/a1c-2.json")))
(define answers (evaluate record #:now "2026-01-01"))
(hash-ref answers "Adult Female")                           (code:comment "#t")
(hash-ref answers "Age")                                    (code:comment "51")
(evaluate record #:now "2026-01-01" #:define "Tested")      (code:comment "#t: one definition")
]

@racket[evaluate] takes one patient's records (the Patient among them) and answers every
definition by name. @racket[#:parameters] gives the library's parameters, @racket[#:valuesets] the
ValueSet resources it needs. The module also provides @racket[(results)] for a library that reads
no data, and the library's @racket[elm]. An included library is found beside the file, else among
the ones that come with the package (FHIRHelpers).

@subsection{Values}

The answers are Racket values. Integers, strings and booleans are Racket's; @tt{null} is @racket[cql-null]; lists are lists; a
Decimal is fhirpath's @racket[fp-decimal], a Quantity an @racket[fp-quantity], a date or time a
@racket[moment]; intervals, tuples, codes and concepts have their own structs
(@secref["cql-values"]). @racket[render] prints any of them the way the command line does.

@subsection{The pieces, from Racket}

The steps the module form does for you, one at a time: read the text, translate it to ELM, run it.


@racketblock[
(require cql/parser/parse cql/compile cql/elm/json cql/run fhir/result/result)
(define lib (ok-value (parse-cql text #:source "adults.cql")))
(elm->json-string (ok-value (compile-library lib)))                   (code:comment "the ELM")
(evaluate-library lib resources)                                       (code:comment "name -> value")
(code:comment "with includes found in a directory (then the bundled ones), parameters as CQL")
(define rl (load-runtime-library lib #:resolver (directory-resolver "cql/")
                                     #:data (resources->data resources)
                                     #:valuesets (valuesets->terminology value-sets)
                                     #:parameters (hash "Measurement Period"
                                                        (cql-value "Interval[@2024-01-01T00:00:00Z, @2025-01-01T00:00:00Z)"))))
(rlib-value rl "Tested")
]

@subsection[#:tag "measures"]{Measures}

A quality measure is a library plus a statement of which of its definitions are the measure's
populations: who is eligible (the denominator) and who met the goal (the numerator). FHIR writes
that statement as a Measure resource, and the operation @tt{$evaluate-measure} runs it and answers a
MeasureReport with the counts. It needs somewhere to find the patients, the libraries and the value
sets; here, a folder:

@racketblock[
(require fhir/operation fhir/data-source cql/measure)
(parameterize ([current-data-source (directory->data-source "ecqm/")])
  (apply-operation "$evaluate-measure" measure
                   #:periodStart "2021-01-01" #:periodEnd "2021-12-31" #:subject "Patient/x"))
]

With a subject the answer is an individual report: for each group of the Measure, how many of its
populations the patient is in (or how many of the patient's episodes, for a measure that counts
encounters and not patients), what each measure observation observed, and the group's score. It
also carries the patient's supplemental data, the definitions the Measure lists under
@tt{supplementalData}, as contained Observations. Without a subject the answer is a summary over
every patient in the data. @tt{#:reportType "subject-list"} adds who is in each population.

The scoring types the Quality Measure guide defines are computed: proportion, ratio (also one
whose numerator and denominator are observations added up), continuous variable (an aggregate of
what a function of the library observes of each member of the measure population) and cohort. A
stratifier's strata get their own counts and scores.

Over a server's store, fhir-server serves the same operation
(@tt{raco fhir-server evaluate-measure}).

Three more operations of a Measure are answered, each defined by FHIR R4:

@itemlist[
@item{@tt{Measure/$data-requirements}: what the Measure reads, as a Library of type
@tt{module-definition}. Its data requirements are the retrieves the Measure's own criteria reach,
through the definitions and functions they use, and no others of the library.}
@item{@tt{Measure/$collect-data}: a patient's resources of the types the Measure reads, with a
MeasureReport of type @tt{data-collection}.}
@item{@tt{Measure/$care-gaps}: for a topic and a patient, a document that says of each Measure on
that topic whether the patient's gap is open (in the denominator, not in the numerator), closed
or not applicable.}]

@racketblock[
(apply-operation "Measure/$data-requirements" measure
                 #:periodStart "2021-01-01" #:periodEnd "2021-12-31")
(apply-operation "Measure/$care-gaps" #:topic "cancer screening" #:subject "Patient/x"
                 #:periodStart "2021-01-01" #:periodEnd "2021-12-31")
]

@subsection[#:tag "library-operations"]{A library as a FHIR resource: @tt{$evaluate} and @tt{$cql}}

FHIR carries a library as a Library resource: the CQL as one content, the translated ELM as
another, and a list of what the library takes and answers. Two operations of the guide
@hyperlink["https://hl7.org/fhir/uv/cql/"]{Using CQL with FHIR} run one. @tt{Library/$evaluate}
evaluates a Library's definitions for a subject and answers a Parameters resource, a parameter
for each definition; @tt{$cql} evaluates one expression you write in the call. Both find the
Library, the libraries it includes, the value sets and the patient's records in the data source:

@racketblock[
(require fhir/operation fhir/data-source cql/operations)
(parameterize ([current-data-source (directory->data-source "clinic/")])
  (apply-operation "Library/$evaluate" #:url "http://example.org/Library/Screening"
                   #:subject "Patient/ann"
                   #:expression (list "Latest Value" "Above Threshold")))
]

The answer, written as FHIR JSON (@racket[write-fhir-json] of @tt{fhir/serialize/fhir-json}):

@verbatim|{
{
  "resourceType": "Parameters",
  "parameter": [
    {
      "name": "Latest Value",
      "valueDecimal": 9.4
    },
    {
      "name": "Above Threshold",
      "valueBoolean": true
    }
  ]
}
}|

Leave @tt{#:expression} out and every public definition is answered. A CQL value is written as the
guide maps it: a list as a parameter that repeats, a tuple as parts, an interval of dates as a
Period, null as a value with a reason for its absence. A definition that fails holds an
OperationOutcome in its place, and the others are still answered.

@racketblock[
(apply-operation "$cql" #:expression "AgeInYearsAt(@2026-01-01) >= 18" #:subject "Patient/ann")
(code:comment "=> a Parameters resource with one parameter, \"return\": true")
]

A Library that carries only its ELM (no CQL) runs too: its definitions are asked by name. No
expression can be read in such a Library, since reading one needs the CQL's translation.

A measure in the cqm-models format (a QDM measure document, as Bonnie, MADiE's QDM side and
cqm-execution hold it) is computed by @racket[cqm-measure-populations]: proportion, ratio, continuous
variable and cohort scoring, patient- or episode-based, with strata and observations, the way
cqm-execution computes them:

@racketblock[
(require cql/run cql/cqm)
(define-values (start end) (cqm-measure-period measure))
(define rl (load-runtime-library main-library #:resolver (directory-resolver dir)
             #:data (resources->data (cqm-patient-records patient) #:patient-context? #f)
             #:valuesets (valuesets->terminology (read-json-files dir)) #:offset 0
             #:parameters (hash "Measurement Period" (cql-value (format "Interval[@~aZ, @~aZ]" start end)))))
(cqm-measure-populations measure rl)
(code:comment "=> (list (hash 'IPP 1 'DENOM 1 'DENEX 0 'NUMER 1)): per population set, then stratum")
]

@section[#:tag "models"]{Data models}

CQL does not know what a patient record looks like; a @italic{data model} tells it. The model
names the kinds of record (Observation, Encounter …), what each contains, and which element holds
its code. A library's @tt{using} line picks the model. These come installed:

@itemlist[
@item{@bold{FHIR 4.0.1}, the ModelInfo the reference translator ships. Include FHIRHelpers for the
implicit conversions between FHIR elements and CQL's types.}
@item{@bold{FHIR 5.0.0} and @bold{FHIR 6.0.0-ballot4} (R5, and the fourth ballot of R6):
@tt{using FHIR version '6.0.0-ballot4'} with @tt{include FHIRHelpers version '6.0.0-ballot4'}. The
reference translator ships no FHIR model for these versions, so each is made here from the
version's core package, by the rules the 4.0.1 ModelInfo follows; made from the R4 package the same
way, the model is the reference's class for class (@filepath{tests/core-model-test.rkt}). A library
reads the version's own elements: a medication is @tt{M.medication.concept} where R4 wrote
@tt{M.medication as CodeableConcept}. A @tt{using FHIR} that states no version means 4.0.1.}
@item{@bold{QI-Core} 4.1.1, 5.0.0, 6.0.0 and @bold{US Core} 3.1.1, 6.1.0: views over FHIR. A library
is typed by their profiles and its ELM reads FHIR, as the reference translator writes it: a retrieve
names the FHIR class with the profile as its template; each element with a mapping in the ModelInfo
reads through it (@tt{FHIRHelpers.ToConcept(C.verificationStatus)}, an extension or a component as
the query that finds it). The data is plain FHIR JSON. QI-Core 4.1.1's NotDone profiles match a
value set both ways: by code, and by the value set the action was not done for.}
@item{@bold{QDM} 5.0.2 to 5.6, over cqm-models JSON: a patient document's @tt{dataElements}, each
naming its class under @tt{_type}; a @tt{Positive…}/@tt{Negative…} retrieve selects the data
elements without or with a @tt{negationRationale}.}]

You can add a model of your own without writing code. It is two pieces of data: its ModelInfo (the
standard description of a model, the same file other CQL tools read) and its
@deftech{representation}, which says how its records are written as JSON. A representation is a settings file
(@tt{<model>.representation.rktd} beside the ModelInfo, in a directory named by @tt{CQL_MODEL_PATH}),
an association list of:

@tabular[#:style 'boxed #:sep @hspace[2]
(list (list @bold{setting} @bold{meaning} @bold{FHIR / QDM})
      (list @tt{type-key} "the key a record names its class under" @elem{@tt{resourceType} / @tt{_type}})
      (list @tt{type-prefix} "what precedes the class name there" @elem{— / @tt{"QDM::"}})
      (list @tt{choice} @elem{a choice element under name + type (@tt{suffixed}) or its own name (@tt{plain})} @elem{@tt{suffixed} / @tt{plain}})
      (list @tt{choice-suffixes} "per member type, the suffixes it is written with" "—")
      (list @tt{scalar-element} "the element a bare JSON scalar stands for" @elem{@tt{"value"} / —})
      (list @tt{reference} @elem{@tt{typed} (@tt{"Type/id"}) or @tt{key}} @elem{@tt{typed} / @tt{key}})
      (list @tt{shapes} "the keys of intervals, concepts and quantities written as objects" "defaults")
      (list @tt{element-keys} "the keys an element may be written under, first present wins" @elem{— / @tt{code} under @tt{dataElementCodes}})
      (list @tt{code-system-prefix} "what a bare code system is read with" @elem{— / @tt{"urn:oid:"}})
      (list @tt{profiles} "rules making a record of class B its profile <prefix>B" @elem{— / @tt{Negative}/@tt{Positive} by @tt{negationRationale}}))]

A model can also be made from logical StructureDefinitions (FSH @tt{Logical:}):
@tt{cql/model/structure-definitions}, which a workspace's @tt{models} setting uses. The engine names
no model: a test fails if its code ever does.

@section{In an editor, and for an AI agent}

@itemlist[
@item{@bold{In an editor.} The family's language server,
@hyperlink["https://oloveluck.github.io/fhir/fhir-lsp/index.html"]{fhir-lsp}, underlines a
library's mistakes as you type, lists its definitions, jumps from a name to where it is defined
(into an included library too) and completes names.}
@item{@bold{For an agent.} In an
@hyperlink["https://oloveluck.github.io/fhir/fhir-mcp/index.html"]{fhir-mcp} workspace a library
runs over every patient in the data at once, and @tt{explain} shows why one patient got the answer
they did: each definition's value, down to which records a retrieve kept. The repository's
@tt{guide.md} is the language written for an agent to read (fhir-mcp serves it as @tt{learn://cql}),
and @tt{.claude/skills/cql} is the same workflow for an agent using the command line.}]

@section{Limits}

@itemlist[
@item{@bold{FHIR versions.} The FHIR models installed are 4.0.1 (R4), 5.0.0 (R5) and 6.0.0-ballot4
(R6's ballot). Only 4.0.1 is the reference translator's: the ELM written for the other two cannot be
compared with a reference translator's, because none has a model for them, and no published
measures are written for them. QI-Core and US Core read FHIR 4.0.1.}
@item{@bold{What a retrieve filters by.} The record's type and its code. A date range written inside
a retrieve is not applied (write it as a @tt{where}), and naming a profile in a retrieve does not
filter out records that do not conform to it.}
@item{@bold{One patient at a time.} The Patient context applies when the data holds exactly one
patient; records are tied to the patient through the links the model declares (in FHIR:
@tt{subject}, @tt{patient}, @tt{performer} …).}
@item{@bold{Value sets must be given.} Membership is decided from the ValueSet resources you supply:
their listed expansion, else the codes they enumerate. A value set defined by a rule ("all
descendants of …") is not worked out here, and a value set that is not supplied is an error rather
than an empty answer.}
@item{@bold{FHIR Measures.} Composite scoring is not computed. The subject of a measure is a
patient: a Group, a practitioner or another kind of subject is not evaluated, and
@tt{$evaluate-measure} refuses @tt{practitioner}. @tt{$collect-data} gathers by resource type, not
by the codes the Measure filters on. @tt{$care-gaps} is FHIR R4's operation, not the one the Da
Vinci DEQM guide defines.}
@item{@bold{A time to the second beside a time to the millisecond.} This engine compares
@tt{@"@"2024-01-01T10:00:00} with @tt{@"@"2024-01-01T10:00:00.000} as the specification says:
seconds and milliseconds are one precision compared as a decimal, so the two are equal. Only an
operator that names millisecond precision (@tt{same millisecond as}) keeps them apart, and then
the answer is null. HL7's test suite expects null in three tests that name no precision, and
cqf-fhir-cr answers null; cql-execution reads the two as one in a duration and as two in a
comparison. Setting the environment variable @tt{CQL_SUBSECOND=distinct} gives the suite's
reading.}
@item{@bold{A definition that does not translate} does not stop the rest of its library when the
library runs over data: that definition reports its error and the others are answered.}
@item{@bold{QDM versions.} A measure written for one version of QDM reads data of another as it is: a
QDM 5.3 measure's @tt{principalDiagnosis} is simply absent from QDM 5.5 data.}
@item{@bold{A code through a reference.} A retrieve filters by the code its records hold:
@tt{[MedicationRequest: "Blood Thinners"]} finds the requests whose @tt{medication} is coded in the
value set, not those that name a Medication resource by reference. (The reference translator also
looks the referenced Medication up.)}
@item{@bold{@tt{collapse … per}.} The @tt{per} quantity is read and not applied: intervals are merged
when they overlap or meet.}
@item{@bold{CQL 2.0's trial-use syntax.} The grammar followed is the one HL7 publishes for CQL 2.0.
Of what 2.0 adds as trial use, these are not read (each is a parse error): directives
(@tt{#name: 'text'}), @tt{define context}, @tt{define type} and @tt{define implicit conversion}
or @tt{explicit conversion}, @tt{include … bind}, @tt{~in} and @tt{~contains},
@tt{union all} (and @tt{intersect}, @tt{except}, @tt{ordered}), and @tt{%name}. 2.0's new keywords
(@tt{type}, @tt{identifier}, @tt{path}, @tt{label} …) are names where 2.0 allows one
(@tt{Coverage.type}), but not as the name of a definition or an alias, and @tt{ordered} only as a
function's name. An empty @tt{Concept @"{" @"}"} is a Concept with no codes. CQL 1.3's
@tt{timezone from X}, which FHIRHelpers still writes, is read.}
@item{@bold{ELM} is written as JSON only, not XML.}]

@section[#:tag "words"]{Words used here}

@itemlist[
@item{@bold{Library}: one CQL file: a header and a list of definitions.}
@item{@bold{Definition} (a @tt{define}): a named expression; its value for a patient is an answer.}
@item{@bold{Retrieve}: the square-bracket expression that fetches a patient's records of one kind,
@tt{[Observation: "HbA1c"]}.}
@item{@bold{ELM} (Expression Logical Model): the standard machine-readable form of a library. CQL is
translated to ELM, and the ELM is what runs. Tools exchange it as JSON.}
@item{@bold{Data model}, @bold{ModelInfo}: the description of the records a library talks about.
ModelInfo is the standard file format for one.}
@item{@bold{FHIRHelpers}: the standard library that converts between FHIR's values and CQL's own
(a FHIR @tt{code} and a plain string, a FHIR Quantity and a CQL Quantity).}
@item{@bold{Value set}: a named set of codes; @bold{code system}: where codes come from (LOINC,
SNOMED CT).}
@item{@bold{Measure}, @bold{population}: a quality measure and its counted groups: initial
population, denominator, numerator, exclusions.}
@item{@bold{QI-Core}, @bold{US Core}: FHIR as profiled for United States quality measurement and
interoperability. @bold{QDM}: the Quality Data Model, an older, non-FHIR model for measures;
@bold{cqm-models} is the JSON format its tools (Bonnie, MADiE, cqm-execution) exchange.}]

@section{How it is tested}

Against published work, not only its own examples:

@itemlist[
@item{HL7's CQL test suite: 1817 of 1823 expressions give the expected value. Three that do not
are places where the suite disagrees with itself, and three expect null where the specification's
seconds-and-milliseconds rule in Limits decides (1820 with @tt{CQL_SUBSECOND=distinct}).}
@item{Published libraries, compared definition by definition with the ELM the reference translator
produces: 788 of 803 identical for 32 FHIR libraries, 1965 of 2144 for the 98 QI-Core libraries of
the 2024 quality measures.}
@item{Published measures over their own test patients: 71 of 76 for four FHIR measures, 188 of 190
for four QI-Core measures; for QDM, all 31 of cqm-execution's own checks.}
@item{All 71 quality measures of the 2024 QI-Core set, over the 3,509 test cases published with
them: 3,452 give the published populations and observations. Of the others, one turns on the
seconds-and-milliseconds rule in Limits and 43 need a value set the published content does not
include. This runs in the examples repository, which fetches the measures.}
@item{Speed, beside the other open-source CQL engines on the same 3,509 cases and one machine: a
case takes 0.8 ms here (median, the measure already compiled), 8.6 ms in cqf-fhir-cr (Java, the
engine HAPI FHIR uses) and 70.6 ms in cql-execution (JavaScript). They give MADiE's populations
for 3,452, 2,528 and 3,375 cases. A population of 11,600 patients takes 1.96 s on one thread here,
4.5 s in fhir4ds (CQL as SQL in DuckDB, on four cores) and 766 s in cql-execution. The other
engines interpret ELM; this one compiles a library once into closures that run as machine code
and prepares a measure once, not for every patient. @tt{TESTING.md} has the tables and what each
technique is worth.}
@item{Libraries are tokenized and parsed by hand-written code, for speed. The grammar HL7 posts
with the specification, the cql.g4 of CQL 2.0.0, is given to ANTLR in a test, and the lexer and
parser ANTLR makes of it must cut every text into the same tokens, read exactly the texts this
parser reads, refuse the others at the same token and nest what they read the same way: over
98,000 texts (every library and suite expression the repository holds, generated ones, ones with
a token changed) and every string of up to three characters. Every difference falls in a named,
counted class (2.0's trial-use forms above, which are not read; the 1.3 @tt{timezone}, which is).
The same is done with the previous release's grammar, CQL 1.5.3. A port of the grammar to brag and
of its token rules to a Racket lexer are held to the parser and the tokenizer in use the same way.}]

The repository's @tt{TESTING.md} names every case that differs and why.

@section{Reference}

@subsection[#:style 'unnumbered]{@hash-lang[] @tt{cql}}
@defmodulelang[cql]

Provides @racket[library] (the CQL AST), @racket[elm] (the ELM AST), @racket[elm-json],
@racket[(evaluate resources #:parameters h #:valuesets vss)] and @racket[(results)]. Nothing runs when
the module is required, and nothing is translated: the module holds the translations its build made
(its own and its included libraries').

@subsection[#:style 'unnumbered]{@tt{cql/parser/parse}}
@defmodule[cql/parser/parse]

@defproc[(parse-cql [str string?] [#:source source (or/c string? path? #f) #f]) (or/c ok? err?)]{
A library as @racket[(ok cql-library)], or @racket[(err cql-error)] with the diagnostic positioned
in @racket[source]. Libraries parse definition by definition and are memoized.}
@defproc[(parse-cql-expr [str string?]) (or/c ok? err?)]{One bare expression.}

@subsection[#:style 'unnumbered]{@tt{cql/compile}}
@defmodule[cql/compile]

@defproc[(compile-library [lib cql-library?]) (or/c ok? err?)]{@racket[(ok elm-library)], or the first translation error.}
@defproc[(compile-library/errors [lib cql-library?]) (values (or/c elm-library? #f) (listof cql-error?))]{
Every translation error, each positioned at its definition; the library only when there are none.}
@defproc[(compile-library/partial [lib cql-library?]) (values (or/c elm-library? #f) (listof cql-error?))]{
Every translation error, and the library with each failing definition replaced by one that raises
its error when evaluated, so the rest of it runs. What @racket[load-runtime-library] uses.}
@defproc[(compile-expr [ast any/c]) (or/c ok? err?)]{A bare expression to an ELM node.}
@defparam[current-library-resolver resolve (-> symbol? (or/c string? #f) (or/c cql-library? #f))]{
How @tt{include} finds a library's AST by name and version. @racket[#f] means unknown: references
into it compile untyped.}

@subsection[#:style 'unnumbered]{@tt{cql/elm/json}}
@defmodule[cql/elm/json]

@deftogether[(
@defproc[(elm->jsexpr [x any/c]) jsexpr?]
@defproc[(elm->json-string [x any/c]) string?]
@defproc[(library->jsexpr [lib elm-library?]) jsexpr?])]{
Canonical ELM JSON of a library (wrapped in @tt{{"library": …}}) or a bare node.}

@subsection[#:style 'unnumbered]{@tt{cql/error}}
@defmodule[cql/error]

@defstruct*[cql-error ([phase (or/c 'parse 'translate 'interpret)] [message string?] [diagnostic any/c])]{
The payload of an @racket[err]; @racket[diagnostic] is a @tt{fhir/diagnostic} or @racket[#f] (the
constructor's optional third argument).}
@defproc[(cql-error-string [e cql-error?]) string?]

@subsection[#:style 'unnumbered #:tag "cql-values"]{@tt{cql/value}}
@defmodule[cql/value]

@deftogether[(
@defthing[cql-null any/c]
@defproc[(cql-null? [v any/c]) boolean?]
@defthing[cql-null-list any/c]
@defproc[(cql-null-list? [v any/c]) boolean?])]{
The null singleton, and a null cast to a list type (@tt{null as List<T>}): still null, but
@tt{Length} sees an empty list.}
@defstruct*[cql-interval ([low any/c] [high any/c] [low-closed? boolean?] [high-closed? boolean?])]{Normalized to closed bounds at construction.}
@defstruct*[cql-tuple ([fields hash?])]{Symbol to value.}
@defstruct*[cql-ratio ([numerator fp-quantity?] [denominator fp-quantity?])]
@defstruct*[cql-code ([code any/c] [system any/c] [version any/c] [display any/c])]
@defstruct*[cql-concept ([codes list?] [display any/c])]
@defstruct*[cql-obj ([class string?] [fields hash?])]{An instance of another class, carrying its class for @tt{is}.}
@defstruct*[model-node ([model any/c] [type string?] [data any/c])]{A data model's value at a point in a record: its model, its class (@racket["FHIR.Observation"]) and the data there. Equal when of the same model, class and data.}
@defproc[(cql-value? [v any/c]) boolean?]
@defproc[(render [v any/c]) string?]{@racket[(render (list 1 2))] is @racket["{1, 2}"].}
@defparam[current-evaluation-offset minutes (or/c exact-integer? #f)]{
The evaluation request's timezone offset. A DateTime with a time and no offset takes it;
@racket[#f] leaves such values offset-less (what the expression suite expects).}

@subsection[#:style 'unnumbered]{@tt{cql/interp}}
@defmodule[cql/interp]

@defproc[(run-library [lib elm-library?]) hash?]{Every definition evaluated with no data: name to value.}
@defproc[(eval-elm [node elm-expr?] [env ienv?]) cql-value?]{One ELM node in an environment, by the
tree walker: a structural recursion over the node. It is the reference semantics.}
@defproc[(eval-elm/compiled [node elm-expr?] [env ienv?]) cql-value?]{The same, through the node's
compiled closure (@racket[compile-elm]). It gives the same value or raises the same error as
@racket[eval-elm] everywhere; @tt{tests/evaluator-test.rkt} holds the two to it over the HL7 suite and
both library corpora.}
@defproc[(compile-elm [node elm-expr?]) procedure?]{The node as a closure from an environment to a
value, compiled once per node and cached. Compiling never raises: an error is raised when the
closure runs, as the tree walker would raise it, so an untaken branch raises nothing.}
@defproc[(run-elm [node elm-expr?] [env ienv?]) cql-value?]{One node by the evaluator
@racket[current-elm-evaluator] names.}
@defparam[current-elm-evaluator evaluator (or/c 'tiered 'ir 'compiled 'tree)]{Which evaluator libraries
(@racket[make-rlib], @racket[run-library]) and @racket[run-elm] use. The default is @racket['tiered]:
a definition is run by the tree walker for its first evaluations, and once it has done enough work
it is lowered to the family's intermediate representation, optimized and compiled once; a
definition that holds a query over data is compiled at once. The environment variable
@tt{CQL_ELM_EVALUATOR} names another for a process: @tt{ir} compiles every definition at once,
@tt{compiled} is the closure compiler above, @tt{tree} the tree walker. All give the same values
and raise the same errors; @tt{tests/ir-evaluator-test.rkt} holds them to it.}
The semantics the operators rest on are the @tt{cql/interp/} modules — @tt{temporal} (durations,
boundaries, date arithmetic), @tt{arith}, @tt{compare} (ordering, equality, equivalence) and
@tt{interval} (relations, membership, set operations, expand/collapse) — each pure and tested alone.
@defproc[(make-ienv [#:defs defs hash? (hash)] [#:operands operands hash? (hash)]) ienv?]
@defproc[(runtime [data procedure?] [valueset procedure?] [offset (or/c exact-integer? #f)]) runtime?]{
What a library runs against: @racket[data] is @tt{type-name -> (listof resource)}, scoped to the
context patient; @racket[valueset] is @tt{url -> (hash (cons system code) -> #t) | #f}, where
@racket[#f] means unavailable, an error when needed.}
@defproc[(make-rlib [lib elm-library?] [includes hash?] [rt (or/c runtime? #f)] [parameters hash?]) rlib?]{
A library ready to run: definitions memoised, includes by alias, parameter values overriding the
library's defaults.}
@defproc[(rlib-value [rl rlib?] [name string?]) cql-value?]{A definition's value.}
@defproc[(rlib-eval [rl rlib?] [node elm-expr?]) cql-value?]{One ELM node in the library's context (its definitions, functions, includes and data).}
@defproc[(rlib-call [rl rlib?] [name string?] [args (listof cql-value?)]) cql-value?]{The library's function @racket[name] applied to values (a measure observation for one episode).}
@deftogether[(@defproc[(runtime? [v any/c]) boolean?] @defproc[(rlib? [v any/c]) boolean?] @defproc[(ienv? [v any/c]) boolean?])]
@defproc[(test-equal? [a any/c] [b any/c]) boolean?]{Value equality as the conformance harness compares results.}

@subsection[#:style 'unnumbered]{@tt{cql/run}}
@defmodule[cql/run]

@defproc[(evaluate-library [lib cql-library?] [resources (listof hash?)]
                           [#:parameters parameters hash? (hash)]
                           [#:valuesets valuesets (listof (or/c hash? list?)) '()]
                           [#:offset offset (or/c exact-integer? #f) #f]
                           [#:resolver resolver procedure? bundled-library]) hash?]{
The library over these resources, in the context of the Patient among them: every definition's value
by name. What @hash-lang[] @tt{cql}'s @racket[evaluate] is.}
@defproc[(load-runtime-library [lib cql-library?]
                               [#:resolver resolver procedure? (lambda (name version) #f)]
                               [#:data data procedure? (lambda (type) '())]
                               [#:valuesets valuesets procedure? (lambda (url) #f)]
                               [#:parameters parameters hash? (hash)]
                               [#:offset offset (or/c exact-integer? #f) #f]) rlib?]{
Compiles the library and, once each, the libraries it includes (found by @racket[resolver], a
@tt{name version -> cql-library | #f}), binding the include aliases. The main library's parameters
apply to its includes. A definition that does not translate raises its error when evaluated
(@racket[compile-library/partial]).}
@defproc[(library-linker [lib cql-library?]
                         [#:resolver resolver procedure? (lambda (name version) #f)]
                         [#:valuesets valuesets procedure? (lambda (url) #f)]
                         [#:parameters parameters hash? (hash)]
                         [#:offset offset (or/c exact-integer? #f) #f]) (-> procedure? rlib?)]{
The library over each data source given in turn: @racket[load-runtime-library] for many patients,
with what does not depend on the patient (the translations, the parameters' defaults, the value
sets' members) worked out once. @racket[load-runtime-library] is one use of it.

@racketblock[
(define link (library-linker lib #:resolver resolver #:valuesets tx #:parameters params))
(for/list ([pid (in-list pids)]) (measure-populations measure (link (data-of pid))))
]}
@defproc[(directory-resolver [dir (or/c path-string? #f)]) procedure?]{A resolver: @tt{<Name>.cql} in
@racket[dir], else @racket[bundled-library]; cached. How the command line and a @hash-lang[] @tt{cql}
module find their includes.}
@defproc[(bundled-library [name (or/c symbol? string?)] [version (or/c string? #f)]) (or/c cql-library? #f)]{
A library the package ships (the @tt{.cql} files of its @tt{libraries/}): @tt{<name>-<version>.cql}
when that version is there, else @tt{<name>.cql} (FHIRHelpers 4.4.000 and 4.0.1). These are parsed
and translated once, when the package itself is built, so including one costs a program no parsing
or translation; a @tt{FHIRHelpers.cql} beside your own file is used in its place.}
@defproc[(cql-value [text string?] [#:offset offset (or/c exact-integer? #f) #f]) any/c]{
A CQL expression's value with no data or library, such as a parameter's:
@racket[(cql-value "Interval[@2024-01-01T00:00:00Z, @2025-01-01T00:00:00Z)")]. Raises
@racket[exn:fail] with the parse or translation error.}
@defproc[(resources->data [resources (listof hash?)] [#:patient-context? patient-context? boolean? #t]) procedure?]{
Records as a retrieve source, by class: Bundles unwrapped, a cqm-models patient document as its
patient and data elements. With @racket[patient-context?], scoped to the one patient among them.}
@defproc[(valuesets->terminology [valuesets (listof (or/c hash? list?))]) procedure?]{ValueSets with
expansions (else enumerated compose concepts), or cqm-models value sets (@tt{{oid, concepts}}, also
as one array), as the membership function @racket[runtime] takes.}
@defproc[(caching-resolver [resolver procedure?]) procedure?]{The resolver, each (name, version)
resolved once. Use it to evaluate many patients against libraries that do not change: a resolver
that reads and parses a file or a data source otherwise does so for every include of every patient.}
@defproc[(measure-populations [measure hash?] [rl rlib?]) (hash/c string? exact-nonnegative-integer?)]{
One patient's proportion-measure populations (initial-population, denominator, exclusions, numerator,
exception), each 0 or 1.}
@defproc[(read-json-files [dir path-string?]) (listof hash?)]{Every @tt{.json} under a directory,
MeasureReports excluded; a file holding a JSON array gives its objects.}

@subsection[#:style 'unnumbered]{@tt{cql/population}}
@defmodule[cql/population]

@defproc[(population-populations [spec hash?] [patients (listof list?)]
                                 [#:workers workers exact-positive-integer? (default-workers)])
         (listof (or/c hash? string?))]{
A proportion measure's populations for every patient of a population, in order, on as many worker
processes as there are cores (or @racket[workers]; @tt{FHIR_WORKERS} sets the default, and one
evaluates here). Each patient is the list of its records; each answer is what
@racket[measure-populations] gives, or a string saying why the patient could not be evaluated.
A worker starts empty, so @racket[spec] is plain data naming what does not depend on the patient,
which each worker reads once:

@racketblock[
(hash 'measure measure                      (code:comment "the Measure resource")
      'library "BreastCancerScreeningFHIR"  (code:comment "its main library's name")
      'libraries "cql/"                     (code:comment "where <Name>.cql files are")
      'valuesets "valuesets/"               (code:comment "ValueSet JSON, with expansions")
      'parameters (hash "Measurement Period"
                        "Interval[@2026-01-01T00:00:00.000Z, @2026-12-31T23:59:59.999Z]")
      'offset 0)
]}
@defproc[(spec-evaluator [spec hash?]) (-> list? (or/c hash? string?))]{What each worker makes of
@racket[spec]: a patient's records to its populations.}

@subsection[#:style 'unnumbered]{@tt{cql/cqm}}
@defmodule[cql/cqm]

Measures in the cqm-models format: a QDM patient document and a measure document (main library,
scoring, calculation method, population sets with their populations, observations and
stratifications).

@defproc[(cqm-patient-records [doc hash?]) (listof hash?)]{The patient (as a @tt{QDM::Patient}
record) and its data elements; a document wrapping its patient as @tt{qdmPatient} is unwrapped.}
@defproc[(cqm-measure-period [measure hash?]) (values string? string?)]{The measure period's bounds as
DateTime text: @racket["2012-01-01T00:00:00.000"] and @racket["2012-12-31T23:59:59.999"].}
@defproc[(cqm-measure-populations [measure hash?] [rl rlib?]) (listof hash?)]{
One patient's populations for each population set, then each of its strata (cqm-execution's
population index): population code (@racket['IPP], @racket['DENOM], @racket['DENEX],
@racket['NUMER], @racket['NUMEX], @racket['DENEXCEP], @racket['MSRPOPL], @racket['MSRPOPLEX],
@racket['STRAT]) to a count, and @racket['OBSERV] to the observations. Patient-based populations
count the patient; episode-based ones the distinct episodes. Proportion: DENOM within IPP, DENEX
within DENOM, NUMER within DENOM less DENEX, DENEXCEP within what remains; ratio: NUMER within IPP;
continuous variable: one observation per measure-population episode not excluded, in episode order;
ratio observations: one value per observation per IPP episode, null outside its population.}

@subsection[#:style 'unnumbered]{@tt{cql/workspace}}
@defmodule[cql/workspace]

@defthing[workspace-support any/c]{The @tt{fhir/lang/workspace} support fhir-mcp loads for CQL.}
@defthing[guide string?]{The repository's @tt{guide.md}: the language for agents (fhir-mcp's
@tt{learn://cql}).}

@subsection[#:style 'unnumbered]{@tt{cql/measure}}
@defmodule[cql/measure]

@defthing[$evaluate-measure procedure?]{
The R4 @tt{Measure/$evaluate-measure} as a @tt{fhir/operation} value, registered when the module
loads. It runs over @racket[current-data-source]: the Measure's Library and includes as Library
resources, value sets from the source then @racket[current-sd-packages], each patient's data by
reference. An individual MeasureReport with @tt{#:subject}; without, a summary over every Patient;
@tt{#:reportType} asks for @tt{"subject"}, @tt{"subject-list"} or @tt{"population"}.}
@defproc[(evaluate-measure [measure hash?] [period-start string?] [period-end string?]
                           [#:subject subject (or/c string? #f) #f]
                           [#:report-type report-type (or/c string? #f) #f]
                           [#:parameters parameters hash? (hash)]
                           [#:valuesets valuesets procedure? (lambda (url) #f)]
                           [#:offset offset (or/c exact-integer? #f) #f]) hash?]{The same as a
procedure. @racket[parameters] are values for the library's other parameters, by name.}
@defthing[$measure-data-requirements procedure?]{FHIR R4's @tt{Measure/$data-requirements}.}
@defthing[$collect-data procedure?]{FHIR R4's @tt{Measure/$collect-data}.}
@defthing[$care-gaps procedure?]{FHIR R4's @tt{Measure/$care-gaps}.}
@defproc[(measure-data-requirements [measure hash?]) hash?]{The module-definition Library
@tt{Measure/$data-requirements} answers.}
@defproc[(collect-data [measure hash?] [period-start string?] [period-end string?]
                       [#:subject subject (or/c string? #f) #f]) (values hash? (listof hash?))]{The
@tt{data-collection} MeasureReport and the resources gathered.}
@defproc[(care-gaps [topic string?] [subject string?] [period-start string?] [period-end string?]
                    [#:offset offset (or/c exact-integer? #f) #f]) hash?]{The document Bundle
@tt{Measure/$care-gaps} answers.}
@defproc[(measurement-period [start string?] [end string?] [offset (or/c exact-integer? #f)]) any/c]{The period as an Interval of DateTimes: whole days, end inclusive.}
@defproc[(period-offset [s string?]) (or/c exact-integer? #f)]{@racket["2021-01-01T00:00:00-07:00"] gives @racket[-420].}
@defparam[current-measure-offset minutes exact-integer?]{The evaluation timezone when the period start has no offset. Default 0.}

@subsection[#:style 'unnumbered]{@tt{cql/operations}}
@defmodule[cql/operations]

@defthing[$evaluate procedure?]{
@tt{Library/$evaluate} of the guide Using CQL with FHIR, as a @tt{fhir/operation} value, registered
when the module loads. Applied to a Library, or given @tt{#:url} or @tt{#:library}; with
@tt{#:subject}, @tt{#:expression} (the definitions to answer), @tt{#:parameters} (a Parameters
resource: the library's parameters), @tt{#:data} (a Bundle read before the data source),
@tt{#:useServerData} and @tt{#:includePrivate}. Endpoints and prefetched data are refused, by name.}
@defthing[$cql procedure?]{
@tt{$cql} of the same guide: @tt{#:expression} evaluated for @tt{#:subject}, with @tt{#:parameters}
and each @tt{#:library} given included under its name. A Parameters resource whose one parameter is
named @tt{return}.}

@subsection[#:style 'unnumbered]{@tt{cql/fhir-values}}
@defmodule[cql/fhir-values]

@defproc[(value->parameters [name string?] [value any/c] [type any/c #f]) (listof hash?)]{
A CQL value as the parameters of a Parameters resource, by the guide's mapping. With the value's
CQL type, the @tt{cqf-cqlType} extension is written where the FHIR form does not say the type.}
@defproc[(parameters->values [parameters hash?]) hash?]{
A Parameters resource read back: each name's value, a name that repeats a list.}
@defproc[(value->fhir-json [value any/c]) list?]{
A CQL value as FHIR JSON values: a list its items, null nothing.}

@subsection[#:style 'unnumbered]{@tt{cql/elm/read}}
@defmodule[cql/elm/read]

@deftogether[(
@defproc[(json->elm [text string?]) elm-library?]
@defproc[(jsexpr->elm [json jsexpr?]) elm-library?]
@defproc[(jsexpr->elm-expression [json jsexpr?]) any/c])]{
ELM JSON read into the structures the engine runs: this package's own, and the reference
translator's. A node or an attribute the reader does not know is an error that names it; nothing is
passed over in silence.}

@subsection[#:style 'unnumbered]{@tt{cql/model/modelinfo}}
@defmodule[cql/model/modelinfo]

The data models a library's @tt{using} names. FHIR 4.0.1 (the ModelInfo the reference translator
ships) is installed; any other model is a ModelInfo document (in @racket[current-model-directories] or
@tt{CQL_MODEL_PATH}), registered with @racket[register-model!], or made on request by a provider in
@racket[current-model-providers] (from logical models: @tt{cql/model/structure-definitions}). How a
model's data looks is its representation (@tt{cql/representation}), declared as data beside it. The
engine names no model. A CType is a System type by name
(@racket["Integer"]), a model type (@racket["FHIR.Encounter"]), @racket["Any"], or a vector:
@racket[(vector 'list T)], @racket[(vector 'interval T)], @racket[(vector 'choice Ts)],
@racket[(vector 'tuple fields)].

@defstruct*[model ([name string?] [url string?] [version string?] [required list?] [patient-class any/c] [birth-date-path any/c]
                   [classes hash?] [conversions hash?] [contexts hash?] [representation-settings any/c] [target-url (or/c string? #f)])]{
A model, equal only to itself. @racket[target-url] is the model a mapping model reads (QI-Core and US
Core: FHIR's), else @racket[#f].}
@defstruct*[class-info ([name string?] [base any/c] [identifier any/c] [label any/c] [primary-code-path any/c] [retrievable? boolean?]
                        [elements hash?] [relationships list?] [targets hash?] [searches hash?] [target any/c])]{
@racket[targets]: element to its mapping in a mapping model; @racket[target]: the class it maps to.}
@defproc[(find-model [name string?] [version (or/c string? #f)]) (or/c model? #f)]{Registered (version @racket[#f]: the newest), then a provider, then the model directories.}
@defproc[(find-model-by-url [url string?]) (or/c model? #f)]
@defproc[(register-model! [m model?] [#:versions versions (listof string?) '()]) void?]
@defparam[current-model-providers providers (listof procedure?)]{Each a procedure of a name and a version answering a model or @racket[#f].}
@defproc[(installed-models) (listof model?)]{Every model the registry, the shipped index and the model directories hold (loading each).}
@defproc[(find-profile-class [identifier string?]) (or/c (cons/c model? string?) #f)]{The class of an installed mapping model whose identifier (a profile url) this is.}
@defproc[(model-element-target [m model?] [type string?] [element string?]) (or/c string? #f)]{The element's mapping, in a mapping model.}
@defparam[current-model-directories dirs (listof path-string?)]{ModelInfo @tt{.xml}, @tt{.xml.gz} or ModelForm @tt{.rktd} files, each with an optional @tt{<same name>.representation.rktd}.}
@defproc[(model-relationships [m model?] [type string?] [context string?]) (listof string?)]{The element paths by which an instance of @racket[type] relates to the context (its compartment).}
@deftogether[(
@defproc[(model-class [m model?] [name string?]) (or/c class-info? #f)]
@defproc[(model-element-type [m model?] [type string?] [element string?]) (or/c any/c #f)]
@defproc[(model-subtype? [m model?] [a string?] [b string?]) boolean?]
@defproc[(model-conversion [m model?] [type string?]) (or/c (cons/c any/c string?) #f)]
@defproc[(model-context-type [m model?] [context string?]) (or/c string? #f)]
@defproc[(model-resolve-type [m model?] [name string?]) (or/c string? #f)])]{
A class; an element's type, searching the base chain; the subtype relation; a type's implicit
conversion (target CType and FHIRHelpers function); a context's type; a bare name resolved
(@racket["Encounter"] to @racket["FHIR.Encounter"]).}
