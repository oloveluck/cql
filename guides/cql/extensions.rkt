#lang racket/base
;;; GENERATED — DO NOT EDIT (verified by racket -l cql/target check).
;; hl7.fhir.uv.cql#2.0.0 (and hl7.fhir.r4.core#4.0.1, hl7.fhir.uv.extensions.r4#5.2.0 for the extensions of theirs that the guide's profiles use).
;; An `extension-definition` for each extension the guide defines or its profiles use: its
;; name, url, the types its value takes, its parts (name types min max), where it may stand,
;; and the package it was read from (#f: a dependency that was not read; only the url is known).
(require fhir/kernel/extension-definition)
(provide extension-definitions
         ext:cqf-cqlAccessModifier
         ext:cqf-cqlOptions
         ext:cqf-cqlType
         ext:cqf-defaultValue
         ext:cqf-directReferenceCode
         ext:cqf-fhirQueryPattern
         ext:cqf-inputParameters
         ext:cqf-isEmptyList
         ext:cqf-isEmptyTuple
         ext:cqf-isSelective
         ext:cqf-logicDefinition
         ext:cqf-modelInfo-isIncluded
         ext:cqf-modelInfo-isRetrievable
         ext:cqf-modelInfo-label
         ext:cqf-modelInfo-primaryCodePath
         ext:cqf-modelInfoSettings
         ext:cqf-supportedCqlVersion
         ext:cqf-valueFilter
         ext:data-absent-reason
         ext:extension-RelatedArtifact.resourceReference
         ext:quantity-precision
         ext:targetConstraint)
(define ext:cqf-cqlAccessModifier
  (extension-definition "cqf-cqlAccessModifier"
                        "http://hl7.org/fhir/StructureDefinition/cqf-cqlAccessModifier"
                        '("code")
                        (list)
                        '("ParameterDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-cqlOptions
  (extension-definition "cqf-cqlOptions"
                        "http://hl7.org/fhir/StructureDefinition/cqf-cqlOptions"
                        '("Reference")
                        (list)
                        '("Library")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-cqlType
  (extension-definition "cqf-cqlType"
                        "http://hl7.org/fhir/StructureDefinition/cqf-cqlType"
                        '("string")
                        (list)
                        '("ParameterDefinition" "Parameters.parameter" "Parameters.parameter.part")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-defaultValue
  (extension-definition "cqf-defaultValue"
                        "http://hl7.org/fhir/StructureDefinition/cqf-defaultValue"
                        '("CodeableConcept" "Coding" "Period" "Quantity" "Range" "Ratio" "boolean" "date" "dateTime" "decimal" "integer" "string")
                        (list)
                        '("ParameterDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-directReferenceCode
  (extension-definition "cqf-directReferenceCode"
                        "http://hl7.org/fhir/StructureDefinition/cqf-directReferenceCode"
                        '("Coding")
                        (list)
                        '("Resource")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-fhirQueryPattern
  (extension-definition "cqf-fhirQueryPattern"
                        "http://hl7.org/fhir/StructureDefinition/cqf-fhirQueryPattern"
                        '("string")
                        (list)
                        '("DataRequirement")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-inputParameters
  (extension-definition "cqf-inputParameters"
                        "http://hl7.org/fhir/StructureDefinition/cqf-inputParameters"
                        '("Reference")
                        (list)
                        '("Library" "Group" "MeasureReport" "RequestOrchestration" "GuidanceResponse")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-isEmptyList
  (extension-definition "cqf-isEmptyList"
                        "http://hl7.org/fhir/StructureDefinition/cqf-isEmptyList"
                        '("boolean")
                        (list)
                        '("Parameters.parameter.value" "Parameters.parameter.part.value")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-isEmptyTuple
  (extension-definition "cqf-isEmptyTuple"
                        "http://hl7.org/fhir/StructureDefinition/cqf-isEmptyTuple"
                        '("boolean")
                        (list)
                        '("Parameters.parameter.value" "Parameters.parameter.part.value")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-isSelective
  (extension-definition "cqf-isSelective"
                        "http://hl7.org/fhir/StructureDefinition/cqf-isSelective"
                        '("boolean")
                        (list)
                        '("DataRequirement")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-logicDefinition
  (extension-definition "cqf-logicDefinition"
                        "http://hl7.org/fhir/StructureDefinition/cqf-logicDefinition"
                        '()
                        (list
                         (extension-part "libraryName" '("string") 1 "1")
                         (extension-part "name" '("string") 1 "1")
                         (extension-part "statement" '("string") 1 "1")
                         (extension-part "displayCategory" '("string") 0 "1")
                         (extension-part "displaySequence" '("integer") 0 "1"))
                        '("DomainResource")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-modelInfo-isIncluded
  (extension-definition "cqf-modelInfo-isIncluded"
                        "http://hl7.org/fhir/StructureDefinition/cqf-modelInfo-isIncluded"
                        '("boolean")
                        (list)
                        '("StructureDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-modelInfo-isRetrievable
  (extension-definition "cqf-modelInfo-isRetrievable"
                        "http://hl7.org/fhir/StructureDefinition/cqf-modelInfo-isRetrievable"
                        '("boolean")
                        (list)
                        '("StructureDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-modelInfo-label
  (extension-definition "cqf-modelInfo-label"
                        "http://hl7.org/fhir/StructureDefinition/cqf-modelInfo-label"
                        '("string")
                        (list)
                        '("StructureDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-modelInfo-primaryCodePath
  (extension-definition "cqf-modelInfo-primaryCodePath"
                        "http://hl7.org/fhir/StructureDefinition/cqf-modelInfo-primaryCodePath"
                        '("string")
                        (list)
                        '("StructureDefinition")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-modelInfoSettings
  (extension-definition "cqf-modelInfoSettings"
                        "http://hl7.org/fhir/StructureDefinition/cqf-modelInfoSettings"
                        '("Reference")
                        (list)
                        '("Library" "ImplementationGuide" "RelatedArtifact")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-supportedCqlVersion
  (extension-definition "cqf-supportedCqlVersion"
                        "http://hl7.org/fhir/StructureDefinition/cqf-supportedCqlVersion"
                        '("string")
                        (list)
                        '("CapabilityStatement.rest")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:cqf-valueFilter
  (extension-definition "cqf-valueFilter"
                        "http://hl7.org/fhir/StructureDefinition/cqf-valueFilter"
                        '()
                        (list
                         (extension-part "path" '("string") 0 "1")
                         (extension-part "searchParam" '("string") 0 "1")
                         (extension-part "comparator" '("code") 1 "1")
                         (extension-part "value" '("Quantity" "Range" "Ratio" "boolean" "integer" "string") 0 "1"))
                        '("DataRequirement")
                        "hl7.fhir.uv.extensions.r4"))
(define ext:data-absent-reason
  (extension-definition "data-absent-reason"
                        "http://hl7.org/fhir/StructureDefinition/data-absent-reason"
                        '("code")
                        (list)
                        '("Element")
                        "hl7.fhir.r4.core"))
(define ext:extension-RelatedArtifact.resourceReference
  (extension-definition "extension-RelatedArtifact.resourceReference"
                        "http://hl7.org/fhir/5.0/StructureDefinition/extension-RelatedArtifact.resourceReference"
                        '()
                        (list)
                        '()
                        #f))
(define ext:quantity-precision
  (extension-definition "quantity-precision"
                        "http://hl7.org/fhir/StructureDefinition/quantity-precision"
                        '("integer")
                        (list)
                        '("decimal")
                        "hl7.fhir.r4.core"))
(define ext:targetConstraint
  (extension-definition "targetConstraint"
                        "http://hl7.org/fhir/StructureDefinition/targetConstraint"
                        '()
                        (list
                         (extension-part "key" '("id") 1 "1")
                         (extension-part "requirements" '("markdown") 0 "1")
                         (extension-part "severity" '("code") 1 "1")
                         (extension-part "expression" '("Expression") 1 "1")
                         (extension-part "human" '("string") 1 "1")
                         (extension-part "location" '("string") 0 "*"))
                        '("ActivityDefinition" "ActivityDefinition.participant" "ActivityDefinition.dosage" "Measure" "Measure.group" "Measure.group.population" "Measure.group.stratifier" "Measure.supplementalData" "PlanDefinition" "PlanDefinition.goal" "PlanDefinition.goal.target" "PlanDefinition.actor" "PlanDefinition.action" "Questionnaire" "Questionnaire.item")
                        "hl7.fhir.uv.extensions.r4"))
(define extension-definitions
  (list
   ext:cqf-cqlAccessModifier
   ext:cqf-cqlOptions
   ext:cqf-cqlType
   ext:cqf-defaultValue
   ext:cqf-directReferenceCode
   ext:cqf-fhirQueryPattern
   ext:cqf-inputParameters
   ext:cqf-isEmptyList
   ext:cqf-isEmptyTuple
   ext:cqf-isSelective
   ext:cqf-logicDefinition
   ext:cqf-modelInfo-isIncluded
   ext:cqf-modelInfo-isRetrievable
   ext:cqf-modelInfo-label
   ext:cqf-modelInfo-primaryCodePath
   ext:cqf-modelInfoSettings
   ext:cqf-supportedCqlVersion
   ext:cqf-valueFilter
   ext:data-absent-reason
   ext:extension-RelatedArtifact.resourceReference
   ext:quantity-precision
   ext:targetConstraint))
