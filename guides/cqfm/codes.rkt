#lang racket/base
;;; GENERATED — DO NOT EDIT (verified by racket -l cql/target check).
;; The codes of the value sets hl7.fhir.us.cqfmeasures defines or binds as required, and of those the
;; code written over it names: for each, `codes:<id>` (the set) and `(code:<id> "code")`, which
;; does not compile for a code the set lacks. Each set says the package it was read from.
(require fhir/kernel/code-set)
(provide code-sets
         codes:all-types code:all-types
         codes:bundle-type code:bundle-type
         codes:chronic-liver-disease-legacy-example code:chronic-liver-disease-legacy-example
         codes:composition-status code:composition-status
         codes:intended-venue code:intended-venue
         codes:issue-severity code:issue-severity
         codes:issue-type code:issue-type
         codes:library-type code:library-type
         codes:list-mode code:list-mode
         codes:list-status code:list-status
         codes:measure-population code:measure-population
         codes:measure-report-status code:measure-report-status
         codes:measure-report-type code:measure-report-type
         codes:observation-status code:observation-status
         codes:publication-status code:publication-status)
(define-code-set all-types
  "http://hl7.org/fhir/ValueSet/all-types"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/data-types" "Address" "Address")
  ("http://hl7.org/fhir/data-types" "Age" "Age")
  ("http://hl7.org/fhir/data-types" "Annotation" "Annotation")
  ("http://hl7.org/fhir/data-types" "Attachment" "Attachment")
  ("http://hl7.org/fhir/data-types" "BackboneElement" "BackboneElement")
  ("http://hl7.org/fhir/data-types" "CodeableConcept" "CodeableConcept")
  ("http://hl7.org/fhir/data-types" "Coding" "Coding")
  ("http://hl7.org/fhir/data-types" "ContactDetail" "ContactDetail")
  ("http://hl7.org/fhir/data-types" "ContactPoint" "ContactPoint")
  ("http://hl7.org/fhir/data-types" "Contributor" "Contributor")
  ("http://hl7.org/fhir/data-types" "Count" "Count")
  ("http://hl7.org/fhir/data-types" "DataRequirement" "DataRequirement")
  ("http://hl7.org/fhir/data-types" "Distance" "Distance")
  ("http://hl7.org/fhir/data-types" "Dosage" "Dosage")
  ("http://hl7.org/fhir/data-types" "Duration" "Duration")
  ("http://hl7.org/fhir/data-types" "Element" "Element")
  ("http://hl7.org/fhir/data-types" "ElementDefinition" "ElementDefinition")
  ("http://hl7.org/fhir/data-types" "Expression" "Expression")
  ("http://hl7.org/fhir/data-types" "Extension" "Extension")
  ("http://hl7.org/fhir/data-types" "HumanName" "HumanName")
  ("http://hl7.org/fhir/data-types" "Identifier" "Identifier")
  ("http://hl7.org/fhir/data-types" "MarketingStatus" "MarketingStatus")
  ("http://hl7.org/fhir/data-types" "Meta" "Meta")
  ("http://hl7.org/fhir/data-types" "Money" "Money")
  ("http://hl7.org/fhir/data-types" "MoneyQuantity" "MoneyQuantity")
  ("http://hl7.org/fhir/data-types" "Narrative" "Narrative")
  ("http://hl7.org/fhir/data-types" "ParameterDefinition" "ParameterDefinition")
  ("http://hl7.org/fhir/data-types" "Period" "Period")
  ("http://hl7.org/fhir/data-types" "Population" "Population")
  ("http://hl7.org/fhir/data-types" "ProdCharacteristic" "ProdCharacteristic")
  ("http://hl7.org/fhir/data-types" "ProductShelfLife" "ProductShelfLife")
  ("http://hl7.org/fhir/data-types" "Quantity" "Quantity")
  ("http://hl7.org/fhir/data-types" "Range" "Range")
  ("http://hl7.org/fhir/data-types" "Ratio" "Ratio")
  ("http://hl7.org/fhir/data-types" "Reference" "Reference")
  ("http://hl7.org/fhir/data-types" "RelatedArtifact" "RelatedArtifact")
  ("http://hl7.org/fhir/data-types" "SampledData" "SampledData")
  ("http://hl7.org/fhir/data-types" "Signature" "Signature")
  ("http://hl7.org/fhir/data-types" "SimpleQuantity" "SimpleQuantity")
  ("http://hl7.org/fhir/data-types" "SubstanceAmount" "SubstanceAmount")
  ("http://hl7.org/fhir/data-types" "Timing" "Timing")
  ("http://hl7.org/fhir/data-types" "TriggerDefinition" "TriggerDefinition")
  ("http://hl7.org/fhir/data-types" "UsageContext" "UsageContext")
  ("http://hl7.org/fhir/data-types" "base64Binary" "base64Binary")
  ("http://hl7.org/fhir/data-types" "boolean" "boolean")
  ("http://hl7.org/fhir/data-types" "canonical" "canonical")
  ("http://hl7.org/fhir/data-types" "code" "code")
  ("http://hl7.org/fhir/data-types" "date" "date")
  ("http://hl7.org/fhir/data-types" "dateTime" "dateTime")
  ("http://hl7.org/fhir/data-types" "decimal" "decimal")
  ("http://hl7.org/fhir/data-types" "id" "id")
  ("http://hl7.org/fhir/data-types" "instant" "instant")
  ("http://hl7.org/fhir/data-types" "integer" "integer")
  ("http://hl7.org/fhir/data-types" "markdown" "markdown")
  ("http://hl7.org/fhir/data-types" "oid" "oid")
  ("http://hl7.org/fhir/data-types" "positiveInt" "positiveInt")
  ("http://hl7.org/fhir/data-types" "string" "string")
  ("http://hl7.org/fhir/data-types" "time" "time")
  ("http://hl7.org/fhir/data-types" "unsignedInt" "unsignedInt")
  ("http://hl7.org/fhir/data-types" "uri" "uri")
  ("http://hl7.org/fhir/data-types" "url" "url")
  ("http://hl7.org/fhir/data-types" "uuid" "uuid")
  ("http://hl7.org/fhir/data-types" "xhtml" "XHTML")
  ("http://hl7.org/fhir/resource-types" "Account" "Account")
  ("http://hl7.org/fhir/resource-types" "ActivityDefinition" "ActivityDefinition")
  ("http://hl7.org/fhir/resource-types" "AdverseEvent" "AdverseEvent")
  ("http://hl7.org/fhir/resource-types" "AllergyIntolerance" "AllergyIntolerance")
  ("http://hl7.org/fhir/resource-types" "Appointment" "Appointment")
  ("http://hl7.org/fhir/resource-types" "AppointmentResponse" "AppointmentResponse")
  ("http://hl7.org/fhir/resource-types" "AuditEvent" "AuditEvent")
  ("http://hl7.org/fhir/resource-types" "Basic" "Basic")
  ("http://hl7.org/fhir/resource-types" "Binary" "Binary")
  ("http://hl7.org/fhir/resource-types" "BiologicallyDerivedProduct" "BiologicallyDerivedProduct")
  ("http://hl7.org/fhir/resource-types" "BodyStructure" "BodyStructure")
  ("http://hl7.org/fhir/resource-types" "Bundle" "Bundle")
  ("http://hl7.org/fhir/resource-types" "CapabilityStatement" "CapabilityStatement")
  ("http://hl7.org/fhir/resource-types" "CarePlan" "CarePlan")
  ("http://hl7.org/fhir/resource-types" "CareTeam" "CareTeam")
  ("http://hl7.org/fhir/resource-types" "CatalogEntry" "CatalogEntry")
  ("http://hl7.org/fhir/resource-types" "ChargeItem" "ChargeItem")
  ("http://hl7.org/fhir/resource-types" "ChargeItemDefinition" "ChargeItemDefinition")
  ("http://hl7.org/fhir/resource-types" "Claim" "Claim")
  ("http://hl7.org/fhir/resource-types" "ClaimResponse" "ClaimResponse")
  ("http://hl7.org/fhir/resource-types" "ClinicalImpression" "ClinicalImpression")
  ("http://hl7.org/fhir/resource-types" "CodeSystem" "CodeSystem")
  ("http://hl7.org/fhir/resource-types" "Communication" "Communication")
  ("http://hl7.org/fhir/resource-types" "CommunicationRequest" "CommunicationRequest")
  ("http://hl7.org/fhir/resource-types" "CompartmentDefinition" "CompartmentDefinition")
  ("http://hl7.org/fhir/resource-types" "Composition" "Composition")
  ("http://hl7.org/fhir/resource-types" "ConceptMap" "ConceptMap")
  ("http://hl7.org/fhir/resource-types" "Condition" "Condition")
  ("http://hl7.org/fhir/resource-types" "Consent" "Consent")
  ("http://hl7.org/fhir/resource-types" "Contract" "Contract")
  ("http://hl7.org/fhir/resource-types" "Coverage" "Coverage")
  ("http://hl7.org/fhir/resource-types" "CoverageEligibilityRequest" "CoverageEligibilityRequest")
  ("http://hl7.org/fhir/resource-types" "CoverageEligibilityResponse" "CoverageEligibilityResponse")
  ("http://hl7.org/fhir/resource-types" "DetectedIssue" "DetectedIssue")
  ("http://hl7.org/fhir/resource-types" "Device" "Device")
  ("http://hl7.org/fhir/resource-types" "DeviceDefinition" "DeviceDefinition")
  ("http://hl7.org/fhir/resource-types" "DeviceMetric" "DeviceMetric")
  ("http://hl7.org/fhir/resource-types" "DeviceRequest" "DeviceRequest")
  ("http://hl7.org/fhir/resource-types" "DeviceUseStatement" "DeviceUseStatement")
  ("http://hl7.org/fhir/resource-types" "DiagnosticReport" "DiagnosticReport")
  ("http://hl7.org/fhir/resource-types" "DocumentManifest" "DocumentManifest")
  ("http://hl7.org/fhir/resource-types" "DocumentReference" "DocumentReference")
  ("http://hl7.org/fhir/resource-types" "DomainResource" "DomainResource")
  ("http://hl7.org/fhir/resource-types" "EffectEvidenceSynthesis" "EffectEvidenceSynthesis")
  ("http://hl7.org/fhir/resource-types" "Encounter" "Encounter")
  ("http://hl7.org/fhir/resource-types" "Endpoint" "Endpoint")
  ("http://hl7.org/fhir/resource-types" "EnrollmentRequest" "EnrollmentRequest")
  ("http://hl7.org/fhir/resource-types" "EnrollmentResponse" "EnrollmentResponse")
  ("http://hl7.org/fhir/resource-types" "EpisodeOfCare" "EpisodeOfCare")
  ("http://hl7.org/fhir/resource-types" "EventDefinition" "EventDefinition")
  ("http://hl7.org/fhir/resource-types" "Evidence" "Evidence")
  ("http://hl7.org/fhir/resource-types" "EvidenceVariable" "EvidenceVariable")
  ("http://hl7.org/fhir/resource-types" "ExampleScenario" "ExampleScenario")
  ("http://hl7.org/fhir/resource-types" "ExplanationOfBenefit" "ExplanationOfBenefit")
  ("http://hl7.org/fhir/resource-types" "FamilyMemberHistory" "FamilyMemberHistory")
  ("http://hl7.org/fhir/resource-types" "Flag" "Flag")
  ("http://hl7.org/fhir/resource-types" "Goal" "Goal")
  ("http://hl7.org/fhir/resource-types" "GraphDefinition" "GraphDefinition")
  ("http://hl7.org/fhir/resource-types" "Group" "Group")
  ("http://hl7.org/fhir/resource-types" "GuidanceResponse" "GuidanceResponse")
  ("http://hl7.org/fhir/resource-types" "HealthcareService" "HealthcareService")
  ("http://hl7.org/fhir/resource-types" "ImagingStudy" "ImagingStudy")
  ("http://hl7.org/fhir/resource-types" "Immunization" "Immunization")
  ("http://hl7.org/fhir/resource-types" "ImmunizationEvaluation" "ImmunizationEvaluation")
  ("http://hl7.org/fhir/resource-types" "ImmunizationRecommendation" "ImmunizationRecommendation")
  ("http://hl7.org/fhir/resource-types" "ImplementationGuide" "ImplementationGuide")
  ("http://hl7.org/fhir/resource-types" "InsurancePlan" "InsurancePlan")
  ("http://hl7.org/fhir/resource-types" "Invoice" "Invoice")
  ("http://hl7.org/fhir/resource-types" "Library" "Library")
  ("http://hl7.org/fhir/resource-types" "Linkage" "Linkage")
  ("http://hl7.org/fhir/resource-types" "List" "List")
  ("http://hl7.org/fhir/resource-types" "Location" "Location")
  ("http://hl7.org/fhir/resource-types" "Measure" "Measure")
  ("http://hl7.org/fhir/resource-types" "MeasureReport" "MeasureReport")
  ("http://hl7.org/fhir/resource-types" "Media" "Media")
  ("http://hl7.org/fhir/resource-types" "Medication" "Medication")
  ("http://hl7.org/fhir/resource-types" "MedicationAdministration" "MedicationAdministration")
  ("http://hl7.org/fhir/resource-types" "MedicationDispense" "MedicationDispense")
  ("http://hl7.org/fhir/resource-types" "MedicationKnowledge" "MedicationKnowledge")
  ("http://hl7.org/fhir/resource-types" "MedicationRequest" "MedicationRequest")
  ("http://hl7.org/fhir/resource-types" "MedicationStatement" "MedicationStatement")
  ("http://hl7.org/fhir/resource-types" "MedicinalProduct" "MedicinalProduct")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductAuthorization" "MedicinalProductAuthorization")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductContraindication" "MedicinalProductContraindication")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductIndication" "MedicinalProductIndication")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductIngredient" "MedicinalProductIngredient")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductInteraction" "MedicinalProductInteraction")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductManufactured" "MedicinalProductManufactured")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductPackaged" "MedicinalProductPackaged")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductPharmaceutical" "MedicinalProductPharmaceutical")
  ("http://hl7.org/fhir/resource-types" "MedicinalProductUndesirableEffect" "MedicinalProductUndesirableEffect")
  ("http://hl7.org/fhir/resource-types" "MessageDefinition" "MessageDefinition")
  ("http://hl7.org/fhir/resource-types" "MessageHeader" "MessageHeader")
  ("http://hl7.org/fhir/resource-types" "MolecularSequence" "MolecularSequence")
  ("http://hl7.org/fhir/resource-types" "NamingSystem" "NamingSystem")
  ("http://hl7.org/fhir/resource-types" "NutritionOrder" "NutritionOrder")
  ("http://hl7.org/fhir/resource-types" "Observation" "Observation")
  ("http://hl7.org/fhir/resource-types" "ObservationDefinition" "ObservationDefinition")
  ("http://hl7.org/fhir/resource-types" "OperationDefinition" "OperationDefinition")
  ("http://hl7.org/fhir/resource-types" "OperationOutcome" "OperationOutcome")
  ("http://hl7.org/fhir/resource-types" "Organization" "Organization")
  ("http://hl7.org/fhir/resource-types" "OrganizationAffiliation" "OrganizationAffiliation")
  ("http://hl7.org/fhir/resource-types" "Parameters" "Parameters")
  ("http://hl7.org/fhir/resource-types" "Patient" "Patient")
  ("http://hl7.org/fhir/resource-types" "PaymentNotice" "PaymentNotice")
  ("http://hl7.org/fhir/resource-types" "PaymentReconciliation" "PaymentReconciliation")
  ("http://hl7.org/fhir/resource-types" "Person" "Person")
  ("http://hl7.org/fhir/resource-types" "PlanDefinition" "PlanDefinition")
  ("http://hl7.org/fhir/resource-types" "Practitioner" "Practitioner")
  ("http://hl7.org/fhir/resource-types" "PractitionerRole" "PractitionerRole")
  ("http://hl7.org/fhir/resource-types" "Procedure" "Procedure")
  ("http://hl7.org/fhir/resource-types" "Provenance" "Provenance")
  ("http://hl7.org/fhir/resource-types" "Questionnaire" "Questionnaire")
  ("http://hl7.org/fhir/resource-types" "QuestionnaireResponse" "QuestionnaireResponse")
  ("http://hl7.org/fhir/resource-types" "RelatedPerson" "RelatedPerson")
  ("http://hl7.org/fhir/resource-types" "RequestGroup" "RequestGroup")
  ("http://hl7.org/fhir/resource-types" "ResearchDefinition" "ResearchDefinition")
  ("http://hl7.org/fhir/resource-types" "ResearchElementDefinition" "ResearchElementDefinition")
  ("http://hl7.org/fhir/resource-types" "ResearchStudy" "ResearchStudy")
  ("http://hl7.org/fhir/resource-types" "ResearchSubject" "ResearchSubject")
  ("http://hl7.org/fhir/resource-types" "Resource" "Resource")
  ("http://hl7.org/fhir/resource-types" "RiskAssessment" "RiskAssessment")
  ("http://hl7.org/fhir/resource-types" "RiskEvidenceSynthesis" "RiskEvidenceSynthesis")
  ("http://hl7.org/fhir/resource-types" "Schedule" "Schedule")
  ("http://hl7.org/fhir/resource-types" "SearchParameter" "SearchParameter")
  ("http://hl7.org/fhir/resource-types" "ServiceRequest" "ServiceRequest")
  ("http://hl7.org/fhir/resource-types" "Slot" "Slot")
  ("http://hl7.org/fhir/resource-types" "Specimen" "Specimen")
  ("http://hl7.org/fhir/resource-types" "SpecimenDefinition" "SpecimenDefinition")
  ("http://hl7.org/fhir/resource-types" "StructureDefinition" "StructureDefinition")
  ("http://hl7.org/fhir/resource-types" "StructureMap" "StructureMap")
  ("http://hl7.org/fhir/resource-types" "Subscription" "Subscription")
  ("http://hl7.org/fhir/resource-types" "Substance" "Substance")
  ("http://hl7.org/fhir/resource-types" "SubstanceNucleicAcid" "SubstanceNucleicAcid")
  ("http://hl7.org/fhir/resource-types" "SubstancePolymer" "SubstancePolymer")
  ("http://hl7.org/fhir/resource-types" "SubstanceProtein" "SubstanceProtein")
  ("http://hl7.org/fhir/resource-types" "SubstanceReferenceInformation" "SubstanceReferenceInformation")
  ("http://hl7.org/fhir/resource-types" "SubstanceSourceMaterial" "SubstanceSourceMaterial")
  ("http://hl7.org/fhir/resource-types" "SubstanceSpecification" "SubstanceSpecification")
  ("http://hl7.org/fhir/resource-types" "SupplyDelivery" "SupplyDelivery")
  ("http://hl7.org/fhir/resource-types" "SupplyRequest" "SupplyRequest")
  ("http://hl7.org/fhir/resource-types" "Task" "Task")
  ("http://hl7.org/fhir/resource-types" "TerminologyCapabilities" "TerminologyCapabilities")
  ("http://hl7.org/fhir/resource-types" "TestReport" "TestReport")
  ("http://hl7.org/fhir/resource-types" "TestScript" "TestScript")
  ("http://hl7.org/fhir/resource-types" "ValueSet" "ValueSet")
  ("http://hl7.org/fhir/resource-types" "VerificationResult" "VerificationResult")
  ("http://hl7.org/fhir/resource-types" "VisionPrescription" "VisionPrescription")
  ("http://hl7.org/fhir/abstract-types" "Type" "Type")
  ("http://hl7.org/fhir/abstract-types" "Any" "Any"))
(define-code-set bundle-type
  "http://hl7.org/fhir/ValueSet/bundle-type"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/bundle-type" "document" "Document")
  ("http://hl7.org/fhir/bundle-type" "message" "Message")
  ("http://hl7.org/fhir/bundle-type" "transaction" "Transaction")
  ("http://hl7.org/fhir/bundle-type" "transaction-response" "Transaction Response")
  ("http://hl7.org/fhir/bundle-type" "batch" "Batch")
  ("http://hl7.org/fhir/bundle-type" "batch-response" "Batch Response")
  ("http://hl7.org/fhir/bundle-type" "history" "History List")
  ("http://hl7.org/fhir/bundle-type" "searchset" "Search Results")
  ("http://hl7.org/fhir/bundle-type" "collection" "Collection"))
(define-code-set chronic-liver-disease-legacy-example
  "http://hl7.org/fhir/us/cqfmeasures/ValueSet/chronic-liver-disease-legacy-example"
  "hl7.fhir.us.cqfmeasures#5.0.0"
  ("http://snomed.info/sct" "1116000" "Chronic aggressive type B viral hepatitis (disorder)")
  ("http://snomed.info/sct" "10295004" "Chronic viral hepatitis (disorder)")
  ("http://snomed.info/sct" "111370006" "Cirrhosis of liver not due to alcohol (disorder)"))
(define-code-set composition-status
  "http://hl7.org/fhir/ValueSet/composition-status"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/composition-status" "preliminary" "Preliminary")
  ("http://hl7.org/fhir/composition-status" "final" "Final")
  ("http://hl7.org/fhir/composition-status" "amended" "Amended")
  ("http://hl7.org/fhir/composition-status" "entered-in-error" "Entered in Error"))
(define-code-set intended-venue
  "http://hl7.org/fhir/us/cqfmeasures/ValueSet/intended-venue"
  "hl7.fhir.us.cqfmeasures#5.0.0"
  ("http://hl7.org/fhir/us/cqfmeasures/CodeSystem/intended-venue-codes" "eh" "EH")
  ("http://hl7.org/fhir/us/cqfmeasures/CodeSystem/intended-venue-codes" "ec" "EC"))
(define-code-set issue-severity
  "http://hl7.org/fhir/ValueSet/issue-severity"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/issue-severity" "fatal" "Fatal")
  ("http://hl7.org/fhir/issue-severity" "error" "Error")
  ("http://hl7.org/fhir/issue-severity" "warning" "Warning")
  ("http://hl7.org/fhir/issue-severity" "information" "Information"))
(define-code-set issue-type
  "http://hl7.org/fhir/ValueSet/issue-type"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/issue-type" "invalid" "Invalid Content")
  ("http://hl7.org/fhir/issue-type" "structure" "Structural Issue")
  ("http://hl7.org/fhir/issue-type" "required" "Required element missing")
  ("http://hl7.org/fhir/issue-type" "value" "Element value invalid")
  ("http://hl7.org/fhir/issue-type" "invariant" "Validation rule failed")
  ("http://hl7.org/fhir/issue-type" "security" "Security Problem")
  ("http://hl7.org/fhir/issue-type" "login" "Login Required")
  ("http://hl7.org/fhir/issue-type" "unknown" "Unknown User")
  ("http://hl7.org/fhir/issue-type" "expired" "Session Expired")
  ("http://hl7.org/fhir/issue-type" "forbidden" "Forbidden")
  ("http://hl7.org/fhir/issue-type" "suppressed" "Information  Suppressed")
  ("http://hl7.org/fhir/issue-type" "processing" "Processing Failure")
  ("http://hl7.org/fhir/issue-type" "not-supported" "Content not supported")
  ("http://hl7.org/fhir/issue-type" "duplicate" "Duplicate")
  ("http://hl7.org/fhir/issue-type" "multiple-matches" "Multiple Matches")
  ("http://hl7.org/fhir/issue-type" "not-found" "Not Found")
  ("http://hl7.org/fhir/issue-type" "deleted" "Deleted")
  ("http://hl7.org/fhir/issue-type" "too-long" "Content Too Long")
  ("http://hl7.org/fhir/issue-type" "code-invalid" "Invalid Code")
  ("http://hl7.org/fhir/issue-type" "extension" "Unacceptable Extension")
  ("http://hl7.org/fhir/issue-type" "too-costly" "Operation Too Costly")
  ("http://hl7.org/fhir/issue-type" "business-rule" "Business Rule Violation")
  ("http://hl7.org/fhir/issue-type" "conflict" "Edit Version Conflict")
  ("http://hl7.org/fhir/issue-type" "transient" "Transient Issue")
  ("http://hl7.org/fhir/issue-type" "lock-error" "Lock Error")
  ("http://hl7.org/fhir/issue-type" "no-store" "No Store Available")
  ("http://hl7.org/fhir/issue-type" "exception" "Exception")
  ("http://hl7.org/fhir/issue-type" "timeout" "Timeout")
  ("http://hl7.org/fhir/issue-type" "incomplete" "Incomplete Results")
  ("http://hl7.org/fhir/issue-type" "throttled" "Throttled")
  ("http://hl7.org/fhir/issue-type" "informational" "Informational Note"))
(define-code-set library-type
  "http://hl7.org/fhir/ValueSet/library-type"
  "hl7.fhir.r4.core#4.0.1"
  ("http://terminology.hl7.org/CodeSystem/library-type" "logic-library" "Logic Library")
  ("http://terminology.hl7.org/CodeSystem/library-type" "model-definition" "Model Definition")
  ("http://terminology.hl7.org/CodeSystem/library-type" "asset-collection" "Asset Collection")
  ("http://terminology.hl7.org/CodeSystem/library-type" "module-definition" "Module Definition"))
(define-code-set list-mode
  "http://hl7.org/fhir/ValueSet/list-mode"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/list-mode" "working" "Working List")
  ("http://hl7.org/fhir/list-mode" "snapshot" "Snapshot List")
  ("http://hl7.org/fhir/list-mode" "changes" "Change List"))
(define-code-set list-status
  "http://hl7.org/fhir/ValueSet/list-status"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/list-status" "current" "Current")
  ("http://hl7.org/fhir/list-status" "retired" "Retired")
  ("http://hl7.org/fhir/list-status" "entered-in-error" "Entered In Error"))
(define-code-set measure-population
  "http://hl7.org/fhir/ValueSet/measure-population"
  "hl7.fhir.r4.core#4.0.1"
  ("http://terminology.hl7.org/CodeSystem/measure-population" "initial-population" "Initial Population")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "numerator" "Numerator")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "numerator-exclusion" "Numerator Exclusion")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "denominator" "Denominator")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "denominator-exclusion" "Denominator Exclusion")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "denominator-exception" "Denominator Exception")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "measure-population" "Measure Population")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "measure-population-exclusion" "Measure Population Exclusion")
  ("http://terminology.hl7.org/CodeSystem/measure-population" "measure-observation" "Measure Observation"))
(define-code-set measure-report-status
  "http://hl7.org/fhir/ValueSet/measure-report-status"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/measure-report-status" "complete" "Complete")
  ("http://hl7.org/fhir/measure-report-status" "pending" "Pending")
  ("http://hl7.org/fhir/measure-report-status" "error" "Error"))
(define-code-set measure-report-type
  "http://hl7.org/fhir/ValueSet/measure-report-type"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/measure-report-type" "individual" "Individual")
  ("http://hl7.org/fhir/measure-report-type" "subject-list" "Subject List")
  ("http://hl7.org/fhir/measure-report-type" "summary" "Summary")
  ("http://hl7.org/fhir/measure-report-type" "data-collection" "Data Collection"))
(define-code-set observation-status
  "http://hl7.org/fhir/ValueSet/observation-status"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/observation-status" "registered" "Registered")
  ("http://hl7.org/fhir/observation-status" "preliminary" "Preliminary")
  ("http://hl7.org/fhir/observation-status" "final" "Final")
  ("http://hl7.org/fhir/observation-status" "amended" "Amended")
  ("http://hl7.org/fhir/observation-status" "corrected" "Corrected")
  ("http://hl7.org/fhir/observation-status" "cancelled" "Cancelled")
  ("http://hl7.org/fhir/observation-status" "entered-in-error" "Entered in Error")
  ("http://hl7.org/fhir/observation-status" "unknown" "Unknown"))
(define-code-set publication-status
  "http://hl7.org/fhir/ValueSet/publication-status"
  "hl7.fhir.r4.core#4.0.1"
  ("http://hl7.org/fhir/publication-status" "draft" "Draft")
  ("http://hl7.org/fhir/publication-status" "active" "Active")
  ("http://hl7.org/fhir/publication-status" "retired" "Retired")
  ("http://hl7.org/fhir/publication-status" "unknown" "Unknown"))
(define code-sets
  (list
   codes:all-types
   codes:bundle-type
   codes:chronic-liver-disease-legacy-example
   codes:composition-status
   codes:intended-venue
   codes:issue-severity
   codes:issue-type
   codes:library-type
   codes:list-mode
   codes:list-status
   codes:measure-population
   codes:measure-report-status
   codes:measure-report-type
   codes:observation-status
   codes:publication-status))
