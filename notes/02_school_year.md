# The binned models leave out the school and year effects

The article says "All models include random effects for survey year and unique post-secondary institution." The interflex calls behind Figure 1 (right) and Figure 2 include neither. They pass year and school only as clusters. So those panels compare students across colleges, while the main models largely compare students within a college.

Adding school and year effects shrinks every estimate. The clear ones fall by about a third.

| Panel | Third | Published | With school and year effects |
|---|---|---:|---:|
| Figure 1, right | Low | −0.024 | −0.015 (0.012) |
| | Middle | −0.038 | −0.009 (0.018) |
| | High | −0.312 | −0.193 (0.029) |
| Figure 2, left (Gini) | Low | −0.044 | −0.023 (0.010) |
| | Middle | −0.120 | −0.079 (0.013) |
| | High | −0.138 | −0.093 (0.013) |
| Figure 2, right (80:20) | Low | −0.011 | −0.008 (0.016) |
| | Middle | −0.181 | −0.114 (0.025) |
| | High | −0.270 | −0.168 (0.027) |

Standard errors are clustered by school and ZIP code. The pattern across income groups remains.

I used fixed effects, a separate level for each school and year, where the article describes random effects. For the main Gini model the appendix reports nearly the same estimate either way (Table S9: −0.0394 with school and year indicators).

College is chosen after adolescence, so there is a case for leaving school out. That would be a different choice from the one the article describes, and it would apply to the main models too.

Run `Rscript scripts/02_school_year.R`. Results are in `tabs/02_school_year.csv`.
