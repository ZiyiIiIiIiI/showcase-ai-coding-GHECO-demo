---
status: accepted
---

# Treatment effect applies only while on the new treatment

The Z-TRIAL hazard ratio for progression (0.65) is applied only to patients who are Sick and still on the new treatment. After discontinuation, their progression hazard returns to that of standard care. The parameter table says the hazard ratio "applies while on the new treatment", but it cites the Z-TRIAL primary analysis, which is usually intention to treat (ITT). If the estimate were ITT, it would already reflect discontinuation. Applying it only while on treatment would then count discontinuation twice and understate the benefit of the new treatment.

The PI confirmed that it is an on-treatment estimate ([#1](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/1), question 1). The primary analysis was pre-specified as on-treatment: patients were censored when they stopped the new treatment, so stopping does not dilute the hazard ratio. Z-TRIAL has no data on the effect after someone stops. The PI and the trial team agree with on-treatment application as the base case and asked for the ITT application scenario to be kept alongside it. Accepted on 2026-12-08.

## Consequences

- How the treatment effect is applied is a model input with two values: on-treatment (the base case) and ITT, where the hazard ratio applies to everyone Sick in the new-treatment strategy, whether or not they have discontinued. ITT application is run as a scenario. With an on-treatment estimate, it shows the result if the full effect continues after discontinuation, for which there are no data.
- Costs of the new treatment follow actual treatment under both values: acquisition and monitoring stop at discontinuation.
- This also settles the parameter table's "Treatment effect after stopping the new treatment" (TBC). With on-treatment application the effect is lost at discontinuation. With ITT application it is in practice kept. We don't model gradual waning: there are no data to set a waning period, and it would need tunnel states for time since discontinuation.
