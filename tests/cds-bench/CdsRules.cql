library CdsRules version '1.0.0'

using FHIR version '4.0.1'

include FHIRHelpers version '4.0.1'

codesystem "labitems": 'http://mimic.mit.edu/fhir/mimic/CodeSystem/mimic-d-labitems'

code "Potassium": '50971' from "labitems"
code "Creatinine": '50912' from "labitems"
code "Hemoglobin": '51222' from "labitems"

context Patient

define "Potassium Results":
  [Observation: "Potassium"] K where K.status = 'final'

define "Latest Potassium":
  Last("Potassium Results" K sort by (effective as dateTime))

define "Latest Potassium Value":
  ("Latest Potassium".value as Quantity).value

define "Any High Potassium":
  exists ("Potassium Results" K where (K.value as Quantity).value > 5.1)

define "Stays With High Potassium":
  [Encounter] E
    with "Potassium Results" K
      such that (K.value as Quantity).value > 5.1 and (K.effective as dateTime) during E.period

define "Creatinine Count":
  Count([Observation: "Creatinine"])

define "Low Hemoglobin":
  [Observation: "Hemoglobin"] H where (H.value as Quantity).value < 7

define "Observation Count":
  Count([Observation])

define "Lab Count":
  Count([Observation] O where exists (O.category Cat where exists (Cat.coding C where C.code = 'laboratory')))
