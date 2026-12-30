# Does the income gap in belief change across ZIP codes?

In [DeMora and Newman (2026)](https://doi.org/10.1017/S0007123425101270), students from more unequal ZIP codes express slightly less confidence that everyone can succeed through hard work. The largest differences appear among affluent students. The average Gini result holds up. The income gap is harder to attribute specifically to inequality.

## How big is the association?

Of [1,313,454 students](tabs/sample.csv) who answered the question in 2005–08, 929,964 have complete information for Table S5. Of these, 720,800 (77.51%) agreed somewhat or strongly, compared with 75.24% among the 383,490 omitted. The sample covers 26,757 ZIP codes, 3,043 counties and 831 colleges. The survey covers students entering college. Neither time spent in the ZIP nor actual encounters with people of different means are observed.

The authors rescale four responses to 0, ⅓, ⅔ and 1. Table S5 compares the extremes of each rescaled inequality measure. The Gini measures income concentration. The 80:20 ratio compares incomes at the 80th and 20th percentiles. The [Gini](tabs/Gini.csv) and [ratio](tabs/Ratio_8020.csv) refits use the same controls and random intercepts for college and survey year as Table S5.

| Measure | Published | Refit (SE) | Student 10th to 90th percentile | Predicted score change over that distance |
|---|---:|---:|---:|---:|
| Gini | −0.0401 | −0.04011 (0.00721) | 0.506 to 0.694 | −0.00754 |
| 80:20 | −0.0309 | −0.03094 (0.01006) | 0.0486 to 0.1124 | −0.00198 |

For an observable outcome, count both agreement categories as yes. Allow each county, college and year a separate average, each parental income category its own coefficient and each of five ZIP controls a curved relationship with belief. Over the same percentile distance, agreement falls **0.85 percentage points** for Gini (95% interval −1.43 to −0.27) and **0.12 points** for the ratio (−0.41 to +0.16). Those are about 9 and 1 fewer students agreeing per 1,000. The ratio result for the original four-level score is sensitive to the tails. Trimming outside the 1st and 99th percentiles makes the ratio slope for the four-level score more negative, from −0.0195 to −0.0386.

[All specifications](tabs/sensitivity.csv) include individual years and three ways of splitting the answer categories. These are exploratory comparisons. Standard errors for the extensions allow errors to be related among students from the same county or attending the same college. Intervals use estimate ± 1.96 standard errors, without adjustment for multiple comparisons.

Some sensitivity models triggered fixest’s automatic adjustment of the estimated covariance matrix. [A separate calculation](uncertainty.R) checks the agreement results without that adjustment. It removes the controls from agreement and inequality separately, then sums the regression contributions by county and by college and subtracts the overlap. The resulting standard errors before small-sample corrections are 0.01567 versus 0.01568 for Gini and 0.02246 versus 0.02248 for the ratio. The group and income-gap models issued no such warnings.

## What explains the larger association among affluent students?

Compare higher- and lower-income students from the same ZIP. Does the distance between their average answers change as ZIP inequality increases? ZIP averages absorb everything that affects both groups equally. They cannot absorb a feature of a place that affects the groups differently. For instance, a high local median income could have different implications for families near the top and bottom of the income distribution.

Each entry is the high-income slope minus the low-income slope, with its standard error. A negative value means the high-income group's answers become less favorable relative to the low-income group's as inequality rises. The full-scale units match Figure 2. Only the **difference** is identified within ZIPs since every student in a given ZIP has the same inequality value.

| Comparison | Gini | 80:20 |
|---|---:|---:|
| Figure 2 reconstructed | −0.0941 (0.0173) | −0.2588 (0.0358) |
| Within ZIP, plus college and year | −0.0643 (0.0148) | −0.1489 (0.0340) |
| Also allow all 14 family income categories distinct averages | −0.0658 (0.0148) | −0.1527 (0.0342) |
| Allow county, college and year averages to differ by income group | −0.0804 (0.0182) | −0.0886 (0.0402) |
| Also allow ZIP median income to matter differently by group | −0.0751 (0.0183) | −0.0516 (0.0383) |
| Also allow ZIP education, unemployment, white share and density to differ by group | −0.0480 (0.0248) | +0.0267 (0.0444) |

The last row implies a change in the high-minus-low gap of −0.90 points on a 100-point belief scale for the Gini percentile contrast (95% interval −1.82 to +0.01), and +0.17 points for the ratio (−0.39 to +0.73). The Gini point estimate remains negative. Both intervals include zero. These extra controls could absorb channels through which inequality operates. They test whether inequality predicts something distinct from other measured features of the ZIP. They cannot decide which feature caused the difference.

[Group models](tabs/groups.csv) reproduce the six slopes in Tables S7 and S8 to four decimals. Income ties make the three groups unequal in size. The cutoffs are 0.64 and 0.76, evaluated at medians 0.48, 0.76 and 0.92. Each group has its own linear income slope and interaction with inequality. The prefilter variant sets cutoffs before dropping incomplete controls. [Additional comparisons](tabs/gradient.csv) keep the group medians and permit separate income category averages. In the final comparison, the ZIP controls enter as linear interactions. The county vote share is constant within county.

## Does the evidence isolate empathy?

Appendix G separates students who rate their understanding of others above and below average. Among high-income students, [142,797 rate themselves above average and 4,465 below](tabs/ratings.csv). A much larger sample makes it easier to distinguish a slope from zero. The direct question is whether the slopes differ.

We keep common income cutoffs and evaluation points, allow the income and inequality slopes and their interaction to vary across all nine income-by-rating groups, and adjust for county, college and year averages. The remaining controls have common slopes. This is a new pooled test. It retains 278,394 average raters and excludes 3,518 missing ratings.

| Difference in high-minus-low income slopes | Gini (SE) | 80:20 (SE) |
|---|---:|---:|
| Above vs below average | −0.0314 (0.0699) | −0.1625 (0.1732) |
| Above vs average | −0.0614 (0.0209) | −0.1452 (0.0455) |

The comparison the authors emphasize is imprecise for both measures. The middle group they excluded provides evidence of a stronger association among above-average raters. Self-ratings and beliefs were measured together. These comparisons cannot show that empathy transmitted an effect of exposure.

## Reproduce

From the repository root, put the two [Dataverse files](https://doi.org/10.7910/DVN/W1X0JQ) in the ignored data/raw directory or set DATAVERSE to their directory. I used R 4.6.0 with data.table 1.18.4, fixest 0.14.2 and lme4 2.0.6. Run each stage in a fresh process to limit memory use.

```sh
mkdir -p data/raw
cd checks
Rscript prepare.R
Rscript replicate.R
Rscript sensitivity.R
Rscript groups.R
Rscript gradient.R
Rscript verify.R
Rscript uncertainty.R
```

The scripts use an independent loader to retain incomplete cases for the sample comparison. The local answers.rds cache contains individual records and stays under data/raw. Only aggregate results belong in tabs. No survey weights are applied. This is a targeted replication of S5, S7 and S8 with extensions. It does not reproduce every appendix or the interaction between local poverty and affluence.
