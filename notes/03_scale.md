# The standardized effect of 0.129 uses a change that rich ZIP codes rarely see

The article's largest effect is for the share of low-income households in the richest third of ZIP codes (Figure 1, right). It reports a standardized coefficient of 0.129. It says this exceeds the average effect in other studies of the same survey (0.10), and that this shows its substantive significance.

A standardized coefficient is the change that goes with a one standard deviation difference. The code computes that standard deviation over all students, 11.9 percentage points. Among students in the richest third of ZIP codes it is 3.9 points. The middle 90% of those students live in ZIP codes where between 5% and 17% of households are low-income. Only 0.6% are 11.9 points or more away from the group's median.

| Third of ZIP codes | SD, all students | SD, this third | Effect, all-student SD | Effect, own SD |
|---|---:|---:|---:|---:|
| Low | 11.9 | 9.1 | −0.010 | −0.008 |
| Middle | 11.9 | 5.6 | −0.016 | −0.007 |
| High | 11.9 | 3.9 | −0.130 | −0.042 |

Using the variation within that group, the effect is 0.04, below the 0.10 average.

The arithmetic behind 0.129 is correct, and a common scale is useful for comparing slopes across the three groups. It does not describe a typical difference among students in the richest group. Appendix D words it as a one standard deviation increase in those areas.

My refit gives 0.130 where the article has 0.129, and 0.016 where the appendix has 0.015. The appendix model leaves out parental income, which the model for Figure 1 includes.

Run `Rscript scripts/03_scale.R`. Results are in `tabs/03_scale.csv`.
