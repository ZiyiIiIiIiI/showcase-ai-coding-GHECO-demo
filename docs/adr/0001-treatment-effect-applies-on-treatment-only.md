---
status: provisional
---

# Treatment effect applies only while on the new treatment

The Z-TRIAL hazard ratio for progression (0.65) is applied only to patients who are Sick and still on the new treatment. After discontinuation, their progression hazard returns to that of standard care. The parameter table says the hazard ratio "applies while on the new treatment", but it cites the Z-TRIAL primary analysis, which is usually intention to treat (ITT). If the estimate is ITT, it already reflects discontinuation. Applying it only while on treatment then counts discontinuation twice and understates the benefit of the new treatment, which is a conservative error. We follow the parameter table until the PI or the trial statistician confirms which it is ([#1](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/1)).

## Consequences

- How the treatment effect is applied is a model input with two values: on-treatment (the base case) and ITT, where the hazard ratio applies to everyone Sick in the new-treatment strategy, whether or not they have discontinued. ITT is run as a scenario analysis, and switching the base case is a one-line change.
- Costs of the new treatment follow actual treatment under both values: acquisition and monitoring stop at discontinuation.
- This also settles the parameter table's "Treatment effect after stopping the new treatment" (TBC). With on-treatment application the effect is lost at discontinuation. With ITT application it is in practice kept. We don't model gradual waning: there are no data to set a waning period, and it would need tunnel states for time since discontinuation.
- If #1 confirms an ITT estimate, revisit this ADR and the base case.
