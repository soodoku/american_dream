library(data.table)
main <- rbind(fread("tabs/Gini.csv"), fread("tabs/Ratio_8020.csv"))
groups <- fread("tabs/groups.csv")
gradient <- fread("tabs/gradient.csv")
s <- fread("tabs/sensitivity.csv")
bands <- fread("tabs/bands.csv")
ratings <- fread("tabs/ratings.csv")
stopifnot(all(main$n == 929964), !any(main$singular),
          all(round(main$estimate, 4) == c(-.0401, -.0309)),
          sum(bands$n) == 929964, round(sum(bands$n * bands$agreement)) == 720800,
          sum(ratings$n) == 929964, ratings[group == "belowhigh", n] == 4465,
          ratings[group == "abovehigh", n] == 142797,
          nrow(groups) == 56, nrow(gradient) == 8, nrow(s) == 36,
          all(gradient$n == 929964), all(groups[model == "empathy", n] == 926446))
for (tab in list(s, groups, gradient)) {
  stopifnot(all(is.finite(tab$estimate)), all(is.finite(tab$se)), all(tab$se > 0))
}
for (x in main$exposure) {
  a <- groups[exposure == x & model == "complete"]
  slope <- setNames(a$estimate, a$contrast)
  published <- if (x == "Gini") c(-.0435, -.1205, -.1377) else c(-.0113, -.1808, -.2701)
  stopifnot(all(round(slope[c("low", "mid", "high")], 4) == published),
            abs(slope["high"] - slope["low"] - slope["gap"]) < 1e-10)
  b <- groups[exposure == x & model == "empathy"]
  contrast <- setNames(b$estimate, b$contrast)
  stopifnot(abs(contrast["above_gap"] - contrast["below_gap"] - contrast["above_minus_below"]) < 1e-10)
}
scale <- s[specification == "flexible", .(exposure, distance = p90 - p10)]
print(main[scale, on = "exposure", .(exposure, score_change = distance * estimate)])
show_interval <- function(tab) {
  print(tab[scale, on = "exposure", .(exposure, points = 100 * estimate * distance,
        lower = 100 * (estimate - 1.96 * se) * distance,
        upper = 100 * (estimate + 1.96 * se) * distance)])
}
show_interval(s[outcome == "agree"])
show_interval(gradient[specification == "all"])
source("sample.R")
eligible <- complete.cases(d[, c(exposures, controls, "YEAR", "School_Code"), with = FALSE])
flow <- d[, .(n = .N, agree = sum(y > .5), share = mean(y > .5)), by = .(included = eligible)]
stopifnot(flow[included == TRUE, agree] == 720800, flow[included == FALSE, n] == 383490)
fwrite(flow, "tabs/sample.csv")
stopifnot(all(d[eligible, uniqueN(Ratio_8020), ZIP]$V1 == 1),
          all(d[eligible, uniqueN(Percent.Voted.Bush), COUNTY]$V1 == 1),
          all(quantile(d$Income[eligible], c(1/3, 2/3)) == c(.64, .76)))
