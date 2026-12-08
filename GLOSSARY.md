# Z-TRIAL cost-utility analysis

The economic evaluation of the new treatment for progressive disease Z against standard care, built from the Z-TRIAL handover pack. All data and sources are fictional, except the general-population EQ-5D-3L values from the NICE DSU, used to adjust utilities for age.

## Language

### Disease and health states

**Sick**:
The stage of disease Z from diagnosis until progression. Patients in the new-treatment strategy are Sick either on or off the new treatment.
_Avoid_: early disease, mild

**Sicker**:
The advanced stage of disease Z, reached by progression. There is no return to Sick.
_Avoid_: progressed disease, severe

**Dead**:
Death from any cause.

**Progression**:
The move from Sick to Sicker.
_Avoid_: worsening, deterioration

### Treatments and strategies

**New treatment**:
The treatment tested in Z-TRIAL, taken alongside standard care until discontinuation or progression.
_Avoid_: study drug, drug, intervention

**Standard care**:
The care every patient with disease Z receives, whichever strategy they follow.
_Avoid_: SoC, usual care, control

**New-treatment strategy**:
The new treatment plus standard care.
_Avoid_: intervention arm, treatment arm

**Standard-care strategy**:
Standard care alone.
_Avoid_: comparator arm, control arm

**Z-TRIAL control arm**:
The 300 Z-TRIAL patients randomised to standard care alone. It is a source of evidence, not the Standard-care strategy, which is the modelled cohort.
_Avoid_: standard-care arm

**Discontinuation**:
Leaving the new treatment while still Sick, for any reason. The protocol stop at progression is not discontinuation; it is part of progression.
_Avoid_: stopping, dropout, withdrawal

**Treatment effect**:
The hazard ratio for progression with the new treatment against standard care.
_Avoid_: efficacy, benefit

**On-treatment application**:
Applying the treatment effect only while a patient is Sick and on the new treatment.
_Avoid_: per-protocol

**ITT application**:
Applying the treatment effect to everyone Sick in the new-treatment strategy, whether or not they have discontinued. Not the same as whether the trial's estimate is an ITT estimate.

### Outcomes

**General-population utility**:
The mean EQ-5D-3L utility of the general population of England at a given age, weighted by the share of women. Utilities are adjusted for age by multiplying them by the general-population utility at the current age over that at the start age.

**Sicker utility decrement**:
The difference in utility between Sick and Sicker. Sicker utility is Sick utility minus this decrement.
_Avoid_: disutility of progression
