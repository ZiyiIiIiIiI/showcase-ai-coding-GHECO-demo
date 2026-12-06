> All data and sources are fictional.

**From:** Meve, Principal Investigator, Z-TRIAL\
**To:** You\
**Subject:** Welcome to the team: the Z-TRIAL cost-utility analysis

Hi,

Welcome aboard, and thank you for taking on the economic evaluation at short notice. Our previous modeller moved to another project before the model was started, so you are picking it up from the planning stage. Everything they left is in this folder.

## The decision problem

- **Population:** adults with progressive disease Z, enrolled in Z-TRIAL at diagnosis. Mean age at entry was 55.
- **Intervention:** the new treatment plus standard care. Patients take the new treatment until they stop it or their disease progresses to the Sicker stage. The trial protocol stops treatment on progression.
- **Comparator:** standard care alone.
- **Perspective:** NHS and Personal Social Services, following the NICE reference case.
- **Outcome:** cost per QALY gained.
- **Time horizon:** lifetime.

## What we know so far

- Z-TRIAL showed that the new treatment slows progression from Sick to Sicker. The hazard ratio is in the parameter table.
- Not everyone stays on the new treatment: about one in five patients stopped it within the first year. We need to account for this, but the team has not agreed how, including what happens to the treatment effect after someone stops.
- On standard care, the risk of progression changes over time since diagnosis. The Z-COHORT paper (extract attached) fitted a Weibull model to this, and we planned to use it for progression on standard care.
- People with disease Z die earlier than the general population, and more so once their disease is Sicker. Background mortality should come from national life tables; the excess mortality is in the parameter table.
- Z-TRIAL stopped collecting EQ-5D when a patient progressed, so we have no utility for Sicker from the trial. Our previous modeller was looking for a value in the literature but had not chosen one.

## What is in this folder

- `pi-email.md`: this email.
- `model-structure.png`: the model structure our previous modeller sketched.
- `parameters.xlsx`: the parameter table, partly filled. Anything marked "TBC" is still to be decided or found.
- `z-cohort-paper-extract.md`: the Methods and Results pages of the Z-COHORT paper that report the Weibull model.

## What I need from you

A model in R that the team can run and check, with a probabilistic sensitivity analysis and a cost-effectiveness acceptability curve for the steering committee. Where the folder leaves a gap, please make the choice you think is right and write down why, so that we can defend it.

Do ask if anything is unclear.

Best wishes,
Meve
