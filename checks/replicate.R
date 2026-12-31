source("sample.R")
library(lme4)
for (x in exposures) {
  s <- take(x)
  model <- reformulate(c(x, controls, "(1 | YEAR)", "(1 | School_Code)"), "y")
  fit <- lmer(model, data = s)
  print(summary(fit))
  stopifnot(nobs(fit) == nrow(s))
  fwrite(data.table(exposure = x, n = nobs(fit), estimate = fixef(fit)[x],
                    se = sqrt(diag(vcov(fit)))[x], singular = isSingular(fit)),
         paste0("tabs/", x, ".csv"))
  rm(fit, s)
  gc()
}
