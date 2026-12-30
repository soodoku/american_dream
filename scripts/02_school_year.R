# The three binned panels with and without the school and year effects the article describes.
source("R/data.R")
d <- load_students()
out <- rbindlist(lapply(panels, function(p) {
  fit <- function(e) {
    r <- binned(d, p, e)
    s <- summary(r$model, cluster = ~School_Code + HOMEZIP)
    data.table(estimate = coef(s)[r$terms], se = se(s)[r$terms], p = pvalue(s)[r$terms])
  }
  cbind(bin = 1:3, fit(NULL), fit(c("YEAR", "School_Code"))[, .(with_school_year = estimate, se_with = se, p_with = p)])
}), idcol = "panel")
fwrite(out, "tabs/02_school_year.csv")
print(out, digits = 2)
