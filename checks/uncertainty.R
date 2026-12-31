source("sample.R")
library(fixest)
setFixest_nthreads(3)
s <- take("Gini")
s[, agree := as.numeric(y > .5)]
# A second calculation uses only the residualized exposure and regression
# errors. It never adjusts the eigenvalues of a covariance matrix.
flex <- c(sprintf("splines::ns(%s, df = 5)", setdiff(area, "Percent.Voted.Bush")),
          setdiff(person, "Income"), "factor(Income)")
residualize <- function(v) {
  f <- as.formula(paste(v, "~", paste(flex, collapse = " + "), "| School_Code + YEAR + COUNTY"))
  resid(feols(f, s, fixef.rm = "none"))
}
a <- residualize("agree")
results <- fread("tabs/sensitivity.csv")
for (x in exposures) {
  z <- residualize(x)
  b <- sum(a * z) / sum(z^2)
  s[, influence := z * (a - z * b) / sum(z^2)]
  variance <- function(keys) sum(s[, .(total = sum(influence)), by = keys]$total^2)
  v <- variance("COUNTY") + variance("School_Code") - variance(c("COUNTY", "School_Code"))
  ref <- results[exposure == x & outcome == "agree"]
  stopifnot(abs(b - ref$estimate) < 1e-7, v > 0, abs(sqrt(v) / ref$se - 1) < .02)
  print(data.table(exposure = x, estimate = b, raw_se = sqrt(v), reported_se = ref$se))
}
