suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
setFixest_notes(FALSE)

controls <- c("Female", "White", "Citizen", "Political_Orientation", "Attend_Church", "No_Religious_Affiliation",
  "Mothers_Education", "Fathers_Education", "Conservative_Parent_Career", "Zip_Education", "Zip_Income",
  "Zip_Unemployment", "Zip_White", "Zip_Density", "Percent_Voted_Bush")
panels <- list(
  `Figure 1, right` = list(D = "pless25zip", X = "pmore75zip", z = c(controls, "Income")),
  `Figure 2, left` = list(D = "Gini", X = "Income", z = controls),
  `Figure 2, right` = list(D = "Ratio_8020", X = "Income", z = controls)
)

# The 929,964 students with every variable in the main models.
load_students <- function() {
  need <- c("Belief_in_Meritocracy", "Gini", "Ratio_8020", "pless25zip", "pmore75zip", "Income", controls,
    "YEAR", "School_Code", "HOMEZIP")
  read <- function(f) {
    x <- as.data.frame(readRDS(f))
    names(x) <- gsub(" ", "_", names(x))
    x <- x[, c(need, "COUNTY")]
    x[complete.cases(x[, need]), ]
  }
  d <- as.data.table(rbind(read("data/raw/Data_Pt1.rds"), read("data/raw/Data_Pt2.rds")))
  for (n in setdiff(names(d), c("School_Code", "COUNTY"))) set(d, j = n, value = as.numeric(unclass(d[[n]])))
  stopifnot(nrow(d) == 929964)
  d[]
}

# interflex's binning estimator: thirds of the moderator, with the effect read at each third's median.
binned <- function(d, p, effects = NULL) {
  v <- copy(d)[, `:=`(D = get(p$D), X = get(p$X))]
  v[, bin := cut(X, quantile(X, 0:3 / 3), labels = FALSE, include.lowest = TRUE)]
  v[, dx := X - median(X), bin]
  v[, bin := factor(bin)]
  f <- paste("Belief_in_Meritocracy ~ bin:D + bin:dx + bin:D:dx +", paste(p$z, collapse = " + "), "|",
    paste(c("bin", effects), collapse = " + "))
  m <- feols(as.formula(f), v)
  list(model = m, data = v, terms = paste0("bin", 1:3, ":D"))
}
