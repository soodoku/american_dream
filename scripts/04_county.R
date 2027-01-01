# The main models and binned panels comparing students from the same county.
source("R/data.R")
d <- load_students()[!is.na(COUNTY)]
pick <- function(m, k) {
  s <- summary(m, cluster = ~School_Code + HOMEZIP)
  data.table(estimate = coef(s)[k], se = se(s)[k], p = pvalue(s)[k])
}
join <- function(a, b) cbind(a, b[, .(same_county = estimate, se_county = se, p_county = p)])
main <- rbindlist(lapply(c("Gini", "Ratio_8020"), function(x) {
  fit <- function(e) {
    f <- paste("Belief_in_Meritocracy ~", x, "+", paste(c(controls, "Income"), collapse = " + "), "|", paste(e, collapse = " + "))
    pick(feols(as.formula(f), d), x)
  }
  cbind(panel = paste("main model,", x), bin = NA, join(fit(c("YEAR", "School_Code")), fit(c("YEAR", "School_Code", "COUNTY"))))
}))
bins <- rbindlist(lapply(names(panels), function(n) {
  fit <- function(e) {
    r <- binned(d, panels[[n]], e)
    pick(r$model, r$terms)
  }
  cbind(panel = n, bin = 1:3, join(fit(c("YEAR", "School_Code")), fit(c("YEAR", "School_Code", "COUNTY"))))
}))
out <- rbind(main, bins)
fwrite(out, "tabs/04_county.csv")
cat(nrow(d), "students,", uniqueN(d$COUNTY), "counties\n")
print(out, digits = 2)
