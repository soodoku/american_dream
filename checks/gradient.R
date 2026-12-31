source("sample.R")
library(fixest)
setFixest_nthreads(3)
s <- take("Gini")
s[, band := factor(fifelse(Income <= .64, "low", fifelse(Income <= .76, "mid", "high")),
                   levels = c("low", "mid", "high"))]
s[, centered := Income - median(Income), by = band]
out <- "tabs/gradient.csv"
for (x in exposures) {
  s[, z := get(x)]
  s[, high_diff := z * (band == "high")]
  s[, mid_diff := z * (band == "mid")]
  base <- c("high_diff", "mid_diff", "band:centered:z", "factor(Income)", setdiff(person, "Income"))
  # All students in a ZIP have the same exposure. Allow each other ZIP
  # characteristic to predict a different income gap as well.
  varying <- sprintf("i(band, %s, ref = 'low')", setdiff(area, "Percent.Voted.Bush"))
  for (spec in c("baseline", "college_county", "income", "all")) {
    rhs <- switch(spec, income = varying[2], all = varying, NULL)
    fixed <- if (spec == "baseline") "ZIP + School_Code + YEAR" else
      "ZIP + School_Code^band + COUNTY^band + YEAR^band"
    # With band-specific effects, omit one income category per band.
    if (spec != "baseline") {
      base[4] <- "i(Income, ref = c(.08, .68, .84))"
    }
    f <- as.formula(paste("y ~", paste(c(base, rhs), collapse = " + "), "|", fixed))
    m <- feols(f, s, vcov = ~COUNTY + School_Code, fixef.rm = "none")
    row <- data.table(exposure = x, specification = spec, n = nobs(m),
                      estimate = coef(m)["high_diff"], se = se(m)["high_diff"])
    print(row)
    fwrite(row, out, append = !(x == "Gini" && spec == "baseline"))
  }
}
