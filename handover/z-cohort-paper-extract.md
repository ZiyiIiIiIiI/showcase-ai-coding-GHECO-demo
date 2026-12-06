> All data and sources are fictional.

# Extract: Z-COHORT ten-year follow-up

Example A, Sample B, Placeholder C, et al. Time-varying progression in progressive disease Z: ten-year follow-up of the Z-COHORT study. *Journal of Illustrative Medicine*. 2024;7(2):101–112.

Pages extracted: section 2.4 (Methods) and section 3.2 with Table 2 (Results).

---

## 2.4 Statistical analysis

The primary outcome was time from diagnosis to progression to the Sicker stage of disease Z. Patients who died before progression were censored at death. All patients received standard care; none received the new treatment, which was not available during follow-up.

We fitted exponential, Weibull, Gompertz, log-logistic and lognormal models and chose between them by the Akaike information criterion (AIC) and visual inspection against the Kaplan–Meier curve. The Weibull model was fitted in its proportional hazards form, with survivor function

$$S(t) = \exp\left(-\lambda t^{\gamma}\right)$$

and hazard function

$$h(t) = \lambda \gamma t^{\gamma - 1}$$

where $t$ is time since diagnosis in years, $\lambda > 0$ is the scale parameter and $\gamma > 0$ is the shape parameter. A shape parameter $\gamma > 1$ means that the hazard of progression rises with time since diagnosis. Parameters were estimated on the log scale by maximum likelihood.

## 3.2 Progression to Sicker

Patients were recruited over the ten years of the study. Of 1,240 patients followed for up to 10 years (median 3.9 years), 512 progressed to Sicker. The Weibull model had the lowest AIC (Table 2) and fitted the Kaplan–Meier curve well across follow-up. The estimated hazard of progression rose with time since diagnosis ($\gamma = 1.40$). The median time to progression was 4.7 years, and 53% of patients had progressed by 5 years.

**Table 2.** Weibull model for time from diagnosis to progression to Sicker (proportional hazards form, time in years).

| Parameter | Estimate | 95% CI | Log-scale estimate (SE) |
|---|---|---|---|
| Scale, $\lambda$ | 0.080 | 0.064 to 0.099 | $-2.526$ (0.11) |
| Shape, $\gamma$ | 1.40 | 1.24 to 1.57 | 0.336 (0.06) |

The correlation between the estimates of $\log \lambda$ and $\log \gamma$ was $-0.62$.

**Table 2 (continued).** AIC for each model fitted; lower is better.

| Model | AIC |
|---|---|
| Weibull | 3,412.6 |
| Gompertz | 3,415.1 |
| Log-logistic | 3,418.9 |
| Lognormal | 3,431.4 |
| Exponential | 3,447.8 |
