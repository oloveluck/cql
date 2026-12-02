;; The data models shipped with the CQL engine (modelinfo.rkt reads this): name, version, url (so a
;; model is found by url without loading the others), the ModelForm
;; file (gen-modelinfo.rkt from the ModelInfo document beside it) and the representation file, or #f
;; for a mapping model, whose ELM reads its target model's data (QI-Core and US Core read FHIR).
;; `default` after an entry: the version a `using` that states none means (FHIR: 4.0.1, the
;; reference translator's; any other name: its newest). FHIR 5.0.0 and 6.0.0-ballot4 are made here
;; from those versions' core packages (core-package.rkt); FHIR JSON looks the same in all three.
(("FHIR" "4.0.1" "http://hl7.org/fhir" "fhir-4.0.1.rktd" "fhir-4.0.1.representation.rktd" default)
 ("FHIR" "5.0.0" "http://hl7.org/fhir" "fhir-5.0.0.rktd" "fhir-4.0.1.representation.rktd")
 ("FHIR" "6.0.0-ballot4" "http://hl7.org/fhir" "fhir-6.0.0-ballot4.rktd" "fhir-4.0.1.representation.rktd")
 ("QICore" "4.1.1" "http://hl7.org/fhir/us/qicore" "qicore-4.1.1.rktd" #f)
 ("QICore" "5.0.0" "http://hl7.org/fhir/us/qicore" "qicore-5.0.0.rktd" #f)
 ("QICore" "6.0.0" "http://hl7.org/fhir/us/qicore" "qicore-6.0.0.rktd" #f)
 ("USCore" "3.1.1" "http://hl7.org/fhir/us/core" "uscore-3.1.1.rktd" #f)
 ("USCore" "6.1.0" "http://hl7.org/fhir/us/core" "uscore-6.1.0.rktd" #f)
 ("QDM" "5.0.2" "urn:healthit-gov:qdm:v5_0_1_draft" "qdm-5.0.2.rktd" "qdm.representation.rktd")
 ("QDM" "5.3" "urn:healthit-gov:qdm:v5_3" "qdm-5.3.rktd" "qdm.representation.rktd")
 ("QDM" "5.4" "urn:healthit-gov:qdm:v5_4" "qdm-5.4.rktd" "qdm.representation.rktd")
 ("QDM" "5.5" "urn:healthit-gov:qdm:v5_5" "qdm-5.5.rktd" "qdm.representation.rktd")
 ("QDM" "5.6" "urn:healthit-gov:qdm:v5_6" "qdm-5.6.rktd" "qdm.representation.rktd"))
