source("sample.R")
library(fixest)
setFixest_nthreads(3)
s <- take("Gini")
s[, empathy := fcase(UnderstandingofOthers < .5, "below",
                     UnderstandingofOthers == .5, "average",
                     UnderstandingofOthers > .5, "above")]
other <- setdiff(controls, "Income")
out <- "tabs/groups.csv"
for (x in exposures) {
  s[, z := get(x)]
  for (method in c("complete", "prefilter", "local", "same_zip", "empathy")) {
    cutoff <- if (method == "prefilter") .56 else .64
    s[, group := fifelse(Income <= cutoff, "low", fifelse(Income <= .76, "mid", "high"))]
    s[, centered := Income - median(Income), by = group]
    if (method == "empathy") s[, group := fifelse(is.na(empathy), NA_character_, paste0(empathy, group))]
    if (method == "empathy") fwrite(s[, .(n = .N, median_income = median(Income)), group],
                                    "tabs/ratings.csv")
    rhs <- c("0 + group + group:centered + group:z + group:centered:z", other)
    fixed <- switch(method, local = " | COUNTY + School_Code + YEAR",
                    same_zip = " | ZIP + School_Code + YEAR",
                    empathy = " | COUNTY + School_Code + YEAR", "")
    # A common inequality slope is absorbed by ZIP. Estimate only differences from low.
    if (method == "same_zip") {
      s[, high_diff := z * (group == "high")]
      s[, mid_diff := z * (group == "mid")]
      rhs <- c("0 + group + group:centered + high_diff + mid_diff + group:centered:z",
               setdiff(person, "Income"))
    }
    if (method %in% c("empathy", "local")) rhs <- setdiff(rhs, "Percent.Voted.Bush")
    f <- as.formula(paste0("y ~ ", paste(rhs, collapse = " + "), fixed))
    m <- feols(f, s, vcov = ~COUNTY + School_Code, fixef.rm = "none")
    if (method == "same_zip") {
      fwrite(data.table(exposure = x, model = method, contrast = "gap", n = nobs(m),
                        estimate = coef(m)["high_diff"], se = se(m)["high_diff"]), out, append = TRUE)
      next
    }
    idx <- grep("^group[^:]+:z$", names(coef(m)))
    betas <- coef(m)[idx]
    V <- vcov(m)[idx, idx]
    names(betas) <- sub(":z$", "", sub("^group", "", names(betas)))
    stopifnot(length(idx) == if (method == "empathy") 9 else 3)
    W <- diag(length(idx))
    dimnames(W) <- list(names(betas), names(betas))
    gap <- function(g) W[paste0(g, "high"), ] - W[paste0(g, "low"), ]
    if (method == "empathy") {
      W <- rbind(W, above_gap = gap("above"), below_gap = gap("below"),
                 average_gap = gap("average"), above_minus_below = gap("above") - gap("below"),
                 above_minus_average = gap("above") - gap("average"),
                 high_above_minus_below = W["abovehigh", ] - W["belowhigh", ])
    } else W <- rbind(W, gap = gap(""))
    res <- data.table(exposure = x, model = method, contrast = rownames(W),
                      n = nobs(m), estimate = drop(W %*% betas), se = sqrt(diag(W %*% V %*% t(W))))
    print(res)
    fwrite(res, out, append = !(method == "complete" && x == "Gini"))
  }
}
