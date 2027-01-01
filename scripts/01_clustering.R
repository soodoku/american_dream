# The three binned panels with the published standard errors and with the clusters the code asks for.
source("R/data.R")
d <- load_students()
out <- rbindlist(lapply(panels, function(p) {
  r <- binned(d, p)
  b <- coef(r$model)[r$terms]
  s <- function(v) se(summary(r$model, vcov = v))[r$terms]
  w <- s(~School_Code + HOMEZIP)
  data.table(bin = 1:3, estimate = b, se_published = s("hetero"), se_school = s(~School_Code), se_school_zip = w,
    low = b - 1.96 * w, high = b + 1.96 * w)
}), idcol = "panel")
fwrite(out, "tabs/01_clustering.csv")
print(out, digits = 2)
