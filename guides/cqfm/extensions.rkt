#lang racket/base
;;; GENERATED — DO NOT EDIT (verified by racket -l cql/target check).
;; hl7.fhir.us.cqfmeasures#5.0.0 (and hl7.fhir.r4.core#4.0.1, hl7.fhir.uv.extensions.r4#5.2.0 for the extensions of theirs that the guide's profiles use).
;; An `extension-definition` for each extension the guide defines or its profiles use: its
;; name, url, the types its value takes, its parts (name types min max), where it may stand,
;; and the package it was read from (#f: a dependency that was not read; only the url is known).
(require fhir/kernel/extension-definition)
(provide extension-definitions
         ext:artifact-copyrightLabel
         ext:cqf-artifactComment
         ext:cqf-criteriaReference
         ext:cqf-definitionTerm
         ext:cqf-inputParameters
         ext:cqf-isPrimaryCitation
         ext:cqf-measureInfo
         ext:cqf-publicationDate
         ext:cqf-publicationStatus
         ext:cqfm-aggregateMethod
         ext:cqfm-appliesTo
         ext:cqfm-component
         ext:cqfm-compositeScoring
         ext:cqfm-criteriaReference
         ext:cqfm-effectivePeriodAnchor
         ext:cqfm-effectivePeriodDuration
         ext:cqfm-groupId
         ext:cqfm-improvementNotation
         ext:cqfm-includeInReportType
         ext:cqfm-isTestCase
         ext:cqfm-operation
         ext:cqfm-populationBasis
         ext:cqfm-rateAggregation
         ext:cqfm-riskAdjustment
         ext:cqfm-scoring
         ext:cqfm-scoringPrecision
         ext:cqfm-scoringUnit
         ext:cqfm-supplementalDataGuidance
         ext:cqfm-testCaseDescription
         ext:cqfm-type
         ext:cqfm-weight
         ext:crmi-effectiveDataRequirements
         ext:crmi-softwaresystem)
(define ext:artifact-copyrightLabel
  (extension-definition "artifact-copyrightLabel"
                        "http://hl7.org/fhir/StructureDefinition/artifact-copyrightLabel"
                        '("string")
                        (list)
                        '("Resource")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-artifactComment
  (extension-definition "cqf-artifactComment"
                        "http://hl7.org/fhir/StructureDefinition/cqf-artifactComment"
                        '()
                        (list
                         (extension-part "type" '("code") 1 "1")
                         (extension-part "text" '("markdown") 1 "1")
                         (extension-part "target" '("uri") 0 "*")
                         (extension-part "reference" '("uri") 0 "*")
                         (extension-part "user" '("string") 0 "1")
                         (extension-part "authoredOn" '("dateTime") 0 "1"))
                        '("Resource")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-criteriaReference
  (extension-definition "cqf-criteriaReference"
                        "http://hl7.org/fhir/StructureDefinition/cqf-criteriaReference"
                        '("string")
                        (list)
                        '("Measure.group.population" "Measure.group.stratifier" "MeasureReport.supplementalData" "MeasureReport.evaluatedResource" "Reference")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-definitionTerm
  (extension-definition "cqf-definitionTerm"
                        "http://hl7.org/fhir/StructureDefinition/cqf-definitionTerm"
                        '()
                        (list
                         (extension-part "term" '("string") 1 "1")
                         (extension-part "definition" '("markdown") 1 "1"))
                        '("Resource")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-inputParameters
  (extension-definition "cqf-inputParameters"
                        "http://hl7.org/fhir/StructureDefinition/cqf-inputParameters"
                        '("Reference")
                        (list)
                        '("Library" "Group" "MeasureReport" "RequestOrchestration" "GuidanceResponse")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-isPrimaryCitation
  (extension-definition "cqf-isPrimaryCitation"
                        "http://hl7.org/fhir/StructureDefinition/cqf-isPrimaryCitation"
                        '("boolean")
                        (list)
                        '("RelatedArtifact")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-measureInfo
  (extension-definition "cqf-measureInfo"
                        "http://hl7.org/fhir/StructureDefinition/cqf-measureInfo"
                        '()
                        (list
                         (extension-part "measure" '("canonical") 0 "1")
                         (extension-part "groupId" '("string") 0 "1")
                         (extension-part "populationId" '("string") 0 "1"))
                        '("Element")
                        "hl7.fhir.r4.core"))
(define ext:cqf-publicationDate
  (extension-definition "cqf-publicationDate"
                        "http://hl7.org/fhir/StructureDefinition/cqf-publicationDate"
                        '("date")
                        (list)
                        '("RelatedArtifact")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-publicationStatus
  (extension-definition "cqf-publicationStatus"
                        "http://hl7.org/fhir/StructureDefinition/cqf-publicationStatus"
                        '("code")
                        (list)
                        '("RelatedArtifact")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqfm-aggregateMethod
  (extension-definition "cqfm-aggregateMethod"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-aggregateMethod"
                        '("code")
                        (list)
                        '("Measure.group.population")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-appliesTo
  (extension-definition "cqfm-appliesTo"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-appliesTo"
                        '("CodeableConcept")
                        (list)
                        '("Measure.group.stratifier")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-component
  (extension-definition "cqfm-component"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-component"
                        '("RelatedArtifact")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-compositeScoring
  (extension-definition "cqfm-compositeScoring"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-compositeScoring"
                        '("CodeableConcept")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-criteriaReference
  (extension-definition "cqfm-criteriaReference"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-criteriaReference"
                        '("string")
                        (list)
                        '("Measure.group.population")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-effectivePeriodAnchor
  (extension-definition "cqfm-effectivePeriodAnchor"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-effectivePeriodAnchor"
                        '("dateTime")
                        (list)
                        '("Measure.effectivePeriod")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-effectivePeriodDuration
  (extension-definition "cqfm-effectivePeriodDuration"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-effectivePeriodDuration"
                        '("Duration")
                        (list)
                        '("Measure.effectivePeriod")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-groupId
  (extension-definition "cqfm-groupId"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-groupId"
                        '("string")
                        (list)
                        '("RelatedArtifact")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-improvementNotation
  (extension-definition "cqfm-improvementNotation"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-improvementNotation"
                        '("CodeableConcept")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-includeInReportType
  (extension-definition "cqfm-includeInReportType"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-includeInReportType"
                        '("code")
                        (list)
                        '("Measure.supplementalData")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-isTestCase
  (extension-definition "cqfm-isTestCase"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-isTestCase"
                        '("boolean")
                        (list)
                        '("MeasureReport")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-operation
  (extension-definition "cqfm-operation"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-operation"
                        '("Reference")
                        (list)
                        '("MeasureReport")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-populationBasis
  (extension-definition "cqfm-populationBasis"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-populationBasis"
                        '("code")
                        (list)
                        '("Measure" "Measure.group" "Measure.group.population")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-rateAggregation
  (extension-definition "cqfm-rateAggregation"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-rateAggregation"
                        '("string")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-riskAdjustment
  (extension-definition "cqfm-riskAdjustment"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-riskAdjustment"
                        '("string")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-scoring
  (extension-definition "cqfm-scoring"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-scoring"
                        '("CodeableConcept")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-scoringPrecision
  (extension-definition "cqfm-scoringPrecision"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-scoringPrecision"
                        '("positiveInt")
                        (list)
                        '("Measure" "Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-scoringUnit
  (extension-definition "cqfm-scoringUnit"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-scoringUnit"
                        '("CodeableConcept")
                        (list)
                        '("Measure" "Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-supplementalDataGuidance
  (extension-definition "cqfm-supplementalDataGuidance"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-supplementalDataGuidance"
                        '()
                        (list
                         (extension-part "usage" '("CodeableConcept") 1 "1")
                         (extension-part "guidance" '("markdown") 1 "1"))
                        '("Measure")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-testCaseDescription
  (extension-definition "cqfm-testCaseDescription"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-testCaseDescription"
                        '("markdown")
                        (list)
                        '("MeasureReport")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-type
  (extension-definition "cqfm-type"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-type"
                        '("CodeableConcept")
                        (list)
                        '("Measure.group")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:cqfm-weight
  (extension-definition "cqfm-weight"
                        "http://hl7.org/fhir/us/cqfmeasures/StructureDefinition/cqfm-weight"
                        '("decimal")
                        (list)
                        '("RelatedArtifact")
                        "hl7.fhir.us.cqfmeasures"))
(define ext:crmi-effectiveDataRequirements
  (extension-definition "crmi-effectiveDataRequirements"
                        "http://hl7.org/fhir/uv/crmi/StructureDefinition/crmi-effectiveDataRequirements"
                        '()
                        (list)
                        '()
                        #f))
(define ext:crmi-softwaresystem
  (extension-definition "crmi-softwaresystem"
                        "http://hl7.org/fhir/uv/crmi/StructureDefinition/crmi-softwaresystem"
                        '()
                        (list)
                        '()
                        #f))
(define extension-definitions
  (list
   ext:artifact-copyrightLabel
   ext:cqf-artifactComment
   ext:cqf-criteriaReference
   ext:cqf-definitionTerm
   ext:cqf-inputParameters
   ext:cqf-isPrimaryCitation
   ext:cqf-measureInfo
   ext:cqf-publicationDate
   ext:cqf-publicationStatus
   ext:cqfm-aggregateMethod
   ext:cqfm-appliesTo
   ext:cqfm-component
   ext:cqfm-compositeScoring
   ext:cqfm-criteriaReference
   ext:cqfm-effectivePeriodAnchor
   ext:cqfm-effectivePeriodDuration
   ext:cqfm-groupId
   ext:cqfm-improvementNotation
   ext:cqfm-includeInReportType
   ext:cqfm-isTestCase
   ext:cqfm-operation
   ext:cqfm-populationBasis
   ext:cqfm-rateAggregation
   ext:cqfm-riskAdjustment
   ext:cqfm-scoring
   ext:cqfm-scoringPrecision
   ext:cqfm-scoringUnit
   ext:cqfm-supplementalDataGuidance
   ext:cqfm-testCaseDescription
   ext:cqfm-type
   ext:cqfm-weight
   ext:crmi-effectiveDataRequirements
   ext:crmi-softwaresystem))
