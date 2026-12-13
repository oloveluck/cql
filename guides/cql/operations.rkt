#lang racket/base
;;; GENERATED — DO NOT EDIT (verified by racket -l cql/target check).
;; The package's OperationDefinitions as data + scaffold constructors: each
;; <code>-operation takes ONLY the handler `(in req) -> node` and yields the
;; operation-entry list for build-app's #:operations (levels/targets from the OD).
(require json (only-in fhir/kernel/operation-entry operation-entry))
(provide operation-definitions
         cql-definition cql-operation
         evaluate-definition evaluate-operation)
(define cql-definition
  (string->jsexpr
   "{
  \"affectsState\": false,
  \"code\": \"cql\",
  \"contact\": [
    {
      \"telecom\": [
        {
          \"system\": \"url\",
          \"value\": \"http://www.hl7.org/Special/committees/dss\"
        }
      ]
    }
  ],
  \"date\": \"2023-11-27T16:26:11+00:00\",
  \"description\": \"The $cql operation evaluates a CQL expression and returns the result. The operation has a single return parameter that can be of any type to accommodate the possible result types of a CQL expression.\",
  \"experimental\": false,
  \"extension\": [
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-fmm\",
      \"valueInteger\": 4
    },
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-wg\",
      \"valueCode\": \"cds\"
    },
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-standards-status\",
      \"valueCode\": \"trial-use\"
    }
  ],
  \"id\": \"cql-cql\",
  \"instance\": false,
  \"jurisdiction\": [
    {
      \"coding\": [
        {
          \"code\": \"001\",
          \"display\": \"World\",
          \"system\": \"http://unstats.un.org/unsd/methods/m49/m49.htm\"
        }
      ]
    }
  ],
  \"kind\": \"operation\",
  \"name\": \"CQLCQL\",
  \"parameter\": [
    {
      \"documentation\": \"Subject for which the expression will be evaluated. This corresponds to the context in which the expression will be evaluated and is represented as a relative FHIR id (e.g. Patient/123), which establishes both the context and context value for the evaluation\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"subject\",
      \"searchType\": \"reference\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Expression to be evaluated. Note that this is an expression of CQL, not the text of a library with definition statements.\",
      \"max\": \"1\",
      \"min\": 1,
      \"name\": \"expression\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Any input parameters for the expression. Parameters defined in this input will be made available by name to the CQL expression. Parameter types are mapped to CQL as specified in the Using CQL section of this implementation guide. If a parameter appears more than once in the input Parameters resource, it is represented with a List in the input CQL. If a parameter has parts, it is represented as a Tuple in the input CQL.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"parameters\",
      \"type\": \"Parameters\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"A library to be included. The library is resolved by url and made available by name within the expression to be evaluated.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"library\",
      \"part\": [
        {
          \"documentation\": \"The canonical url (with optional version) of the library to be included\",
          \"max\": \"1\",
          \"min\": 1,
          \"name\": \"url\",
          \"type\": \"canonical\",
          \"use\": \"in\"
        },
        {
          \"documentation\": \"The name of the library to be used to reference the library within the CQL expression. If no name is provided, the name of the library will be used\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"name\",
          \"type\": \"string\",
          \"use\": \"in\"
        }
      ],
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Whether to use data from the server performing the evaluation. If this parameter is true (the default), then the operation will use data first from any bundles provided as parameters (through the data and prefetch parameters), second data from the server performing the operation, and third, data from the dataEndpoint parameter (if provided). If this parameter is false, the operation will use data first from the bundles provided in the data or prefetch parameters, and second from the dataEndpoint parameter (if provided).\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"useServerData\",
      \"type\": \"boolean\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Data to be made available to the library evaluation. This parameter is exclusive with the prefetchData parameter (i.e. either provide all data as a single bundle, or provide data using multiple bundles with prefetch descriptions).\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"data\",
      \"type\": \"Bundle\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Data to be made available to the library evaluation, organized as prefetch response bundles. Each prefetchData parameter specifies either the name of the prefetchKey it is satisfying, a DataRequirement describing the prefetch, or both.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"prefetchData\",
      \"part\": [
        {
          \"documentation\": \"The key of the prefetch item. When using this operation as part of a CDS Hooks implementation, this SHALL be the name of a prefetch item in a CDS Hooks discovery response. Prefetch data SHALL be made available to retrieve statements in the CQL and SHOULD NOT be provided as the value of any CQL parameters in the library being evaluated to avoid confusion between context parameters and retrieve data.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"key\",
          \"type\": \"string\",
          \"use\": \"in\"
        },
        {
          \"documentation\": \"A DataRequirement describing the content of the prefetch item.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"descriptor\",
          \"type\": \"DataRequirement\",
          \"use\": \"in\"
        },
        {
          \"documentation\": \"The prefetch data as a Bundle. If this part is missing, it indicates there is no data associated with this prefetch item.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"data\",
          \"type\": \"Bundle\",
          \"use\": \"in\"
        }
      ],
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access data referenced by retrieve operations in the library. If provided, this endpoint is used after the data or prefetchData bundles, and the server, if the useServerData parameter is true.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"dataEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access content (i.e. libraries) referenced by the library. If no content endpoint is supplied, the evaluation will attempt to retrieve content from the server on which the operation is being performed.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"contentEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access terminology (i.e. valuesets, codesystems, and membership testing) referenced by the library. If no terminology endpoint is supplied, the evaluation will attempt to use the server on which the operation is being performed as the terminology server.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"terminologyEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The result of evaluating the given expression, returned as a FHIR Type following the mapping from [CQL to FHIR](conformance.html#fhir-type-mapping) types. If the result is a list, the parameter will be repeated for each element in the list, with the special case that an empty list is represented with a parameter with a cqf-cqlType extension indicating the type of the result (e.g. List<Integer>) and the cqf-isEmptyList extension\\n\\nBecause the cardinality of the return parameter is 1..*, the result of the $cql evaluate will always be a Parameters resource.\",
      \"max\": \"*\",
      \"min\": 1,
      \"name\": \"return\",
      \"type\": \"Resource\",
      \"use\": \"out\"
    }
  ],
  \"publisher\": \"HL7 International / Clinical Decision Support\",
  \"purpose\": \"This operation is defined to support evaluating CQL expressions directly via an operation\",
  \"resourceType\": \"OperationDefinition\",
  \"status\": \"active\",
  \"system\": true,
  \"title\": \"CQL CQL\",
  \"type\": false,
  \"url\": \"http://hl7.org/fhir/uv/cql/OperationDefinition/cql-cql\",
  \"version\": \"2.0.0\"
}"))
(define (cql-operation handler)
  (define code "cql")
  (list (operation-entry 'system code #f handler)))
(define evaluate-definition
  (string->jsexpr
   "{
  \"affectsState\": false,
  \"code\": \"evaluate\",
  \"contact\": [
    {
      \"telecom\": [
        {
          \"system\": \"url\",
          \"value\": \"http://www.hl7.org/Special/committees/dss\"
        }
      ]
    }
  ],
  \"date\": \"2023-11-27T16:26:11+00:00\",
  \"description\": \"Evaluates the contents of a library and returns the results as a Parameters resource. Results are returned as described in the FHIR Type Mapping section of the conformance page of this implementation guide. Unless specific expressions are named, the operation will provide the results for all public top-level expression declarations in the library. Use the includePrivate parameter to indicate that private expressions should be included as well.\",
  \"experimental\": false,
  \"extension\": [
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-fmm\",
      \"valueInteger\": 4
    },
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-wg\",
      \"valueCode\": \"cds\"
    },
    {
      \"url\": \"http://hl7.org/fhir/StructureDefinition/structuredefinition-standards-status\",
      \"valueCode\": \"trial-use\"
    }
  ],
  \"id\": \"cql-library-evaluate\",
  \"instance\": true,
  \"jurisdiction\": [
    {
      \"coding\": [
        {
          \"code\": \"001\",
          \"display\": \"World\",
          \"system\": \"http://unstats.un.org/unsd/methods/m49/m49.htm\"
        }
      ]
    }
  ],
  \"kind\": \"operation\",
  \"name\": \"CQLLibraryEvaluate\",
  \"parameter\": [
    {
      \"documentation\": \"The canonical url (with optional version) of the library to be evaluated. This parameter is only used when the operation is invoked at the type level, and is exclusive with the library parameter.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"url\",
      \"type\": \"canonical\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The library to be evaluated, provided as an input. This parameter is only used when the operation is invoked at the type level, and is exclusive with the url parameter.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"library\",
      \"type\": \"Library\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Subject for which the library will be evaluated. This corresponds to the context in which the library will be evaluated and is represented as a relative FHIR id (e.g. Patient/123), which establishes both the context and context value for the evaluation\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"subject\",
      \"searchType\": \"reference\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The identifier (optionally qualified) of the expression(s) to be evaluated, regardless of whether the declaration is private. If no expression names are provided, the operation evaluates all public expression definitions in the library (or all expressions if includePrivate is true). If an expression name is unqualified, it refers to the name of an expression defined in the library being evaluated. If the expression name is qualified, the name refers to an the identifier of an expression defined in the library with the qualifier name, and the qualifier name must be the name of a library included by the library being evaluated (or an included library, recursively). Note that this may result in expression results being included multiple times, as expressions in included libraries may be invoked multiple times from the library being evaluated.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"expression\",
      \"type\": \"string\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Indicates whether to include private expression declarations in the result. Note that if expressions are named, this parameter is ignored. If this parameter is not provided, the default behavior is that only public expression declarations will be included.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"includePrivate\",
      \"type\": \"boolean\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Any input parameters for the library. Parameters defined in this input will be bound by name to parameters defined in the CQL library (or included libraries, recursively). Parameter types are mapped to CQL as specified in the Using CQL section of this implementation guide. If a parameter appears more than once in the input Parameters resource, it is represented with a List in the input CQL. If a parameter has parts, it is represented as a Tuple in the input CQL. If parameter names are qualified, the parameter will be bound only to parameters in the library with the qualifier name, and the qualifier name must be the name of a library included by the library being evaluated (or an included library, recursively).\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"parameters\",
      \"type\": \"Parameters\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Whether to use data from the server performing the evaluation. If this parameter is true (the default), then the operation will use data first from any bundles provided as parameters (through the data and prefetch parameters), second data from the server performing the operation, and third, data from the dataEndpoint parameter (if provided). If this parameter is false, the operation will use data first from the bundles provided in the data or prefetch parameters, and second from the dataEndpoint parameter (if provided).\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"useServerData\",
      \"type\": \"boolean\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Data to be made available to the library evaluation. This parameter is exclusive with the prefetchData parameter (i.e. either provide all data as a single bundle, or provide data using multiple bundles with prefetch descriptions).\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"data\",
      \"type\": \"Bundle\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"Data to be made available to the library evaluation, organized as prefetch response bundles. Each prefetchData parameter specifies either the name of the prefetchKey it is satisfying, a DataRequirement describing the prefetch, or both.\",
      \"max\": \"*\",
      \"min\": 0,
      \"name\": \"prefetchData\",
      \"part\": [
        {
          \"documentation\": \"The key of the prefetch item. When using this operation as part of a CDS Hooks implementation, this SHALL be the name of a prefetch item in a CDS Hooks discovery response. Prefetch data SHALL be made available to retrieve statements in the CQL and SHOULD NOT be provided as the value of any CQL parameters in the library being evaluated to avoid confusion between context parameters and retrieve data.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"key\",
          \"type\": \"string\",
          \"use\": \"in\"
        },
        {
          \"documentation\": \"A DataRequirement describing the content of the prefetch item.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"descriptor\",
          \"type\": \"DataRequirement\",
          \"use\": \"in\"
        },
        {
          \"documentation\": \"The prefetch data as a Bundle. If this part is missing, it indicates there is no data associated with this prefetch item.\",
          \"max\": \"1\",
          \"min\": 0,
          \"name\": \"data\",
          \"type\": \"Bundle\",
          \"use\": \"in\"
        }
      ],
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access data referenced by retrieve operations in the library. If provided, this endpoint is used after the data or prefetchData bundles, and the server, if the useServerData parameter is true.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"dataEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access content (i.e. libraries) referenced by the library. If no content endpoint is supplied, the evaluation will attempt to retrieve content from the server on which the operation is being performed.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"contentEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"An endpoint to use to access terminology (i.e. valuesets, codesystems, and membership testing) referenced by the library. If no terminology endpoint is supplied, the evaluation will attempt to use the server on which the operation is being performed as the terminology server.\",
      \"max\": \"1\",
      \"min\": 0,
      \"name\": \"terminologyEndpoint\",
      \"type\": \"Endpoint\",
      \"use\": \"in\"
    },
    {
      \"documentation\": \"The results of the library evaluation, returned as a Parameters resource with a parameter for each named expression requested by the expression input parameter (or all public (or all, if includePrivate is true) top-level expressions defined in the library if no expression input parameter was specified). Note that explicit request for evaluation of an expression does not respect the access modifier (i.e. even private expressions can be evaluated by directly requesting evaluation of the expression by name).\",
      \"max\": \"1\",
      \"min\": 1,
      \"name\": \"return\",
      \"type\": \"Parameters\",
      \"use\": \"out\"
    }
  ],
  \"publisher\": \"HL7 International / Clinical Decision Support\",
  \"purpose\": \"This operation is defined to support evaluating the contents of a library directly via an operation\",
  \"resource\": [
    \"Library\"
  ],
  \"resourceType\": \"OperationDefinition\",
  \"status\": \"active\",
  \"system\": false,
  \"title\": \"CQL Library Evaluate\",
  \"type\": true,
  \"url\": \"http://hl7.org/fhir/uv/cql/OperationDefinition/cql-library-evaluate\",
  \"version\": \"2.0.0\"
}"))
(define (evaluate-operation handler)
  (define code "evaluate")
  (list (operation-entry 'type code "Library" handler)
        (operation-entry 'instance code "Library" handler)))
(define operation-definitions
  (list cql-definition evaluate-definition))
