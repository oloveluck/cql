#lang racket/base
;;; GENERATED — DO NOT EDIT (verified by racket -l cql/target check).
;; The package's OperationDefinitions as data + scaffold constructors: each
;; <code>-operation takes ONLY the handler `(in req) -> node` and yields the
;; operation-entry list for build-app's #:operations (levels/targets from the OD).
(require json (only-in fhir/kernel/operation-entry operation-entry))
(provide operation-definitions
         package-definition package-operation)
(define package-definition
  (string->jsexpr
   "{
  \"code\": \"package\",
  \"comment\": \"This creates a measure report package that conforms to the test case profile.\",
  \"contact\": [
    {
      \"telecom\": [
        {
          \"system\": \"url\",
          \"value\": \"http://www.hl7.org/Special/committees/cqi\"
        }
      ]
    }
  ],
  \"date\": \"2019-11-01T09:29:23+11:00\",
  \"description\": \"Packages a specified canonical resource with dependencies.\",
  \"extension\": [
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-wg\",
      \"valueCode\": \"cqi\"
    }
  ],
  \"id\": \"cqfm-package\",
  \"instance\": false,
  \"jurisdiction\": [
    {
      \"coding\": [
        {
          \"code\": \"US\",
          \"system\": \"urn:iso:std:iso:3166\"
        }
      ]
    }
  ],
  \"kind\": \"operation\",
  \"name\": \"CQFMPackage\",
  \"parameter\": [
    {
      \"documentation\": \"The logical id of an existing Resource to package on the server.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"id\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"A canonical reference to a Resource to package on the server.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"url\",
      \"type\": \"uri\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The version of the Resource\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"version\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"A business identifier of the Resource.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"identifier\",
      \"searchType\": \"token\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"A desired capability of the resulting package. `computable` to include computable elements in packaged content; `executable` to include executable elements in packaged content; `publishable` to include publishable elements in packaged content.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"capability\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Specifies a version to use for a canonical resource if the artifact referencing the resource does not already specify a version. The format is the same as a canonical URL: [url]|[version] - e.g. http://loinc.org|2.56 Note that this is a generalization of the `system-version` parameter to the $expand operation to apply to any canonical resource, including code systems.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"canonicalVersion\",
      \"type\": \"canonical\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Edge Case: Specifies a version to use for a canonical resource. If the artifact referencing the resource specifies a different version, an error is returned instead of the package. The format is the same as a canonical URL: [url]|[version] - e.g. http://loinc.org|2.56 Note that this is a generalization of the `check-system-version` parameter to the $expand operation to apply to any canonical resource, including code systems.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"checkCanonicalVersion\",
      \"type\": \"canonical\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Edge Case: Specifies a version to use for a canonical resource. This parameter overrides any specified version in the artifact (and any artifacts it depends on). The format is the same as a canonical URL: [system]|[version] - e.g. http://loinc.org|2.56. Note that this has obvious safety issues, in that it may result in a value set expansion giving a different list of codes that is both wrong and unsafe, and implementers should only use this capability reluctantly. It primarily exists to deal with situations where specifications have fallen into decay as time passes. If the version of a canonical is overriden, the version used SHALL explicitly be represented in the expansion parameters. Note that this is a generalization of the `force-system-version` parameter to the $expand operation to apply to any canonical resource, including code systems.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"forceCanonicalVersion\",
      \"type\": \"canonical\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Specifies an asset-collection library that defines version bindings for code systems and other canonical resources referenced by the value set(s) being expanded and other canonical resources referenced by the artifact. When specified, code systems and other canonical resources identified as `depends-on` related artifacts in the manifest library have the same meaning as specifying that code system or other canonical version in the `system-version` parameter of an expand or the `canonicalVersion` parameter.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"manifest\",
      \"type\": \"canonical\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Paging support - where to start if a subset is desired (default = 0). Offset is number of records (not number of pages)\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"offset\",
      \"type\": \"integer\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Paging support - how many resources should be provided in a partial page view. If count = 0, the client is asking how large the package is.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"count\",
      \"type\": \"integer\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Specifies what contents should be included in the resulting package. The codes indicate which types of resources should be included, but note that the set of possible resources is determined as all known (i.e. present on the server) dependencies and related artifacts. Possible values are: * all (default) - all resource types * artifact - the specified artifact * canonical - canonical resources (i.e. resources with a defined url element or that can be canonical resources using the artifact-url extension) * terminology - terminology resources (i.e. CodeSystem, ValueSet, NamingSystem, ConceptMap) * conformance - conformance resources (i.e. StructureDefinition, StructureMap, SearchParameter, CompartmentDefinition) * profiles - profile definitions (i.e. StructureDefinition resources that define profiles) * extensions - extension definitions (i.e. StructureDefinition resources that define extensions) * knowledge - knowledge artifacts (i.e. ActivityDefinition, Library, PlanDefinition, Measure, Questionnaire) * tests - test cases and data (i.e. test cases as defined by the testing specification in this implementation guide) * examples - example resources (i.e. resources identified as examples in the implementation guide)\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"include\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"True to indicate that the resulting package should only include resources that are defined in the implementation guide or specification that defines the artifact being packaged. False (default) to indicate that the resulting package should include resources regardless of what implementation guide or specification they are defined in.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"packageOnly\",
      \"type\": \"boolean\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access content (i.e. libraries, activities, measures, questionnaires, and plans) referenced by the artifact. If no content endpoint is supplied the evaluation will attempt to retrieve content from the server on which the operation is being performed.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"contentEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access terminology (i.e. valuesets, codesystems, naming systems, concept maps, and membership testing) referenced by the Resource. If no terminology endpoint is supplied, the evaluation will attempt to use the server on which the operation is being performed as the terminology server.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"terminologyEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The result of the packaging. Servers generating packages SHALL include all the dependency resources referenced by the artifact that are known to the server and specified by the include parameters.  For example, a measure repository SHALL include all the required library resources, but would not necessarily have the ValueSet resources referenced by the measure.\",
      \"max\": \"1\",
      \"min\": 1,
      \"name\": \"return\",
      \"type\": \"Bundle\",
      \"use\": \"out\"
    }
  ],
  \"publisher\": \"HL7 International / Clinical Quality Information\",
  \"resource\": [
    \"MeasureReport\"
  ],
  \"resourceType\": \"OperationDefinition\",
  \"status\": \"draft\",
  \"system\": false,
  \"title\": \"CQFM Package\",
  \"type\": true,
  \"url\": \"http://hl7.org/fhir/us/cqfmeasures/OperationDefinition/cqfm-package\",
  \"version\": \"1.0.0\"
}"))
(define (package-operation handler)
  (define code "package")
  (list (operation-entry 'type code "MeasureReport" handler)))
(define operation-definitions
  (list package-definition))
