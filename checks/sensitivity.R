source("sample.R")
library(fixest)
setFixest_nthreads(3)
s <- take("Gini")
stopifnot(identical(s$Ratio_8020, take("Ratio_8020")$Ratio_8020),
          !anyNA(s$COUNTY), !anyNA(s$ZIP),
          all(s[, uniqueN(Gini), ZIP]$V1 == 1))
s[, agree := as.numeric(y > .5)]
s[, strong := as.numeric(y == 1)]
s[, disagree_strong := as.numeric(y == 0)]
s[, band := fifelse(Income <= .64, "low", fifelse(Income <= .76, "middle", "high"))]
fwrite(s[, .(n = .N, mean_score = mean(y), agreement = mean(agree)), band], "tabs/bands.csv")
print(s[, .N, by = y])
print(s[, .(zips = uniqueN(ZIP), counties = uniqueN(COUNTY), colleges = uniqueN(School_Code))])
print(d[, .(n = .N, agree = mean(y > .5)), by = complete.cases(d[, c(exposures, controls, "YEAR", "School_Code"), with = FALSE])])
fe <- "School_Code + YEAR"
local <- "School_Code + YEAR + COUNTY"
flex <- c(sprintf("splines::ns(%s, df = 5)", setdiff(area, "Percent.Voted.Bush")),
          setdiff(person, "Income"), "factor(Income)")
out <- "tabs/sensitivity.csv"
for (x in exposures) {
  q <- quantile(s[[x]], c(.01, .1, .9, .99))
  print(q)
  spread <- unname(q[3] - q[2])
  run <- function(label, rhs = controls, fixed = local, data = s, outcome = "y") {
    f <- as.formula(paste(outcome, "~", paste(c(x, rhs), collapse = " + "), "|", fixed))
    fit <- feols(f, data, vcov = ~COUNTY + School_Code, fixef.rm = "none")
    b <- coef(fit)[x]
    row <- data.table(exposure = x, specification = label, outcome, n = nobs(fit),
                      estimate = b, se = se(fit)[x], p10 = q[2], p90 = q[3],
                      change = b * spread)
    print(row)
    fwrite(row, out, append = !(x == exposures[1] && label == "college_year"))
  }
  run("college_year", fixed = fe)
  run("county")
  run("income_categories", c(setdiff(controls, "Income"), "factor(Income)"))
  run("flexible", flex)
  run("trim", flex, data = s[between(get(x), q[1], q[4])])
  for (v in c("agree", "strong", "disagree_strong")) run("threshold", flex, outcome = v)
  for (b in c("low", "middle", "high")) {
    run(paste0("linear_", b), fixed = fe, data = s[band == b])
    run(paste0("flex_", b), flex, data = s[band == b])
  }
  for (yr in 2005:2008) run(as.character(yr), flex, "School_Code + COUNTY", s[YEAR == yr])
}
