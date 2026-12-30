# Standard errors in the binned models ignore schools and ZIP codes

The code for Figure 1 (right) and Figure 2 asks the interflex package to cluster standard errors by year and school. The package versions on CRAN from 1.2.5 to 1.4.1 ignored that request without a warning, unless a second option was set. The published standard errors match the unclustered ones. The [fix](https://github.com/xuyiqing/interflex/pull/43) is in the development version.

Inequality is measured by ZIP code, and students from one school or ZIP code resemble each other. Clustering by school and ZIP code gives standard errors 1.3 to 2.2 times as large.

| Panel | Third | Estimate | Published SE | By school and ZIP | 95% interval |
|---|---|---:|---:|---:|---:|
| Figure 1, right | Low | −0.024 | 0.010 | 0.016 | −0.056 to 0.008 |
| | Middle | −0.038 | 0.013 | 0.024 | −0.086 to 0.009 |
| | High | −0.312 | 0.019 | 0.041 | −0.394 to −0.231 |
| Figure 2, left (Gini) | Low | −0.044 | 0.008 | 0.014 | −0.070 to −0.017 |
| | Middle | −0.120 | 0.011 | 0.018 | −0.156 to −0.085 |
| | High | −0.138 | 0.011 | 0.017 | −0.172 to −0.104 |
| Figure 2, right (80:20) | Low | −0.011 | 0.014 | 0.018 | −0.046 to 0.024 |
| | Middle | −0.181 | 0.024 | 0.030 | −0.239 to −0.122 |
| | High | −0.270 | 0.022 | 0.032 | −0.334 to −0.207 |

Two estimates in Figure 1 (right) are no longer distinguishable from zero. The main pattern holds: the relationship is strongest among higher-income families and in richer ZIP codes.

I did not cluster by year, as the code asks, because there are only four years. The article's main models (Figure 1, left and middle) do not use this package. The appendix already reports the Gini model with standard errors clustered by ZIP code.

Run `Rscript scripts/01_clustering.R`. Results are in `tabs/01_clustering.csv`.
