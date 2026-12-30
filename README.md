# Adolescent exposure to inequality and belief in the American dream: replication and audit

DeMora and Newman, "Adolescent Exposure to Economic Inequality and Belief in the 'American Dream' on Entering Adulthood," *British Journal of Political Science* 56 (2026), e11, [doi:10.1017/S0007123425101270](https://doi.org/10.1017/S0007123425101270), use surveys of 929,964 students entering US colleges between 2005 and 2008. Students from ZIP codes with more income inequality agree slightly less that anyone can succeed through hard work. The gap is larger among students from higher-income families.

This repository reruns the main results and examines points that the article and its appendix do not cover. Each comes in by pull request with the script that produces it.

| Path | Contents |
|---|---|
| `upstream/W1X0JQ/` | The authors' scripts, unmodified |
| `refs/` | The article (CC BY 4.0) and [publisher’s supplement link](https://doi.org/10.1017/S0007123425101270) |
| `R/data.R` | Loads the data and refits the article's binned models |
| `data/raw/` | The authors' data, not committed |

**Data.** Download the two files from the [Harvard Dataverse archive](https://doi.org/10.7910/DVN/W1X0JQ) to `data/raw/`. They hold individual survey responses with home ZIP codes, so they stay out of this repository.

| File | Bytes | MD5 |
|---|---:|---|
| `Data_Pt1.rds` | 110026769 | `82e969d25a98264bccee715c25031b0b` |
| `Data_Pt2.rds` | 241158110 | `f197347bd115b2cff0e3f4bcb382d628` |

`R/data.R` needs the R packages data.table and fixest. Run scripts from the repository root.

**Already covered by the authors:** the small size of the average relationship, models with ZIP code or county random intercepts for the Gini coefficient, other census years, outliers, missing data, college selectivity, four and five income bins, and the sample not being nationally representative.
