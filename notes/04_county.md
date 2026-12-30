# Comparing students from the same county

The article calls differences in inequality "plausibly exogenous" to students' beliefs, because parents chose where to live. Parents also shape beliefs, and places differ in ways the controls may miss. One check is to compare students who grew up in different ZIP codes of the same county.

The appendix has a model with county random intercepts, for the Gini coefficient only (Table S9: −0.0275). Random intercepts still draw on differences between counties. County fixed effects remove them.

| Model | Third | School and year effects | Plus county effects | p |
|---|---|---:|---:|---:|
| Gini, main model | | −0.039 (0.010) | −0.034 (0.009) | <0.001 |
| 80:20 ratio, main model | | −0.032 (0.013) | −0.018 (0.013) | 0.19 |
| Figure 1, right | Low | −0.015 (0.012) | −0.014 (0.012) | 0.26 |
| | Middle | −0.009 (0.018) | −0.034 (0.018) | 0.07 |
| | High | −0.193 (0.029) | −0.144 (0.028) | <0.001 |
| Figure 2, left (Gini) | Low | −0.023 (0.010) | −0.020 (0.010) | 0.05 |
| | Middle | −0.079 (0.013) | −0.071 (0.013) | <0.001 |
| | High | −0.093 (0.013) | −0.087 (0.012) | <0.001 |
| Figure 2, right (80:20) | Low | −0.008 (0.016) | 0.001 (0.016) | 0.93 |
| | Middle | −0.114 (0.025) | −0.102 (0.024) | <0.001 |
| | High | −0.168 (0.027) | −0.151 (0.027) | <0.001 |

Standard errors are clustered by school and ZIP code. The sample has 3,043 counties.

- **Gini.** The results change little, overall and by family income.
- **80:20 ratio.** The average relationship falls by almost half and is no longer distinguishable from zero. The relationship among middle- and higher-income families remains.
- **Figure 1, right.** The estimate for the richest ZIP codes is −0.144, against −0.312 as published. Most of that drop comes from adding school and year effects.

This removes differences between counties. It does not remove differences between families who choose different ZIP codes within a county, so the estimates are still associations.

Run `Rscript scripts/04_county.R`. Results are in `tabs/04_county.csv`.
