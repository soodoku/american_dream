# What one standard deviation means in each third of Figure 1, right.
source("R/data.R")
d <- load_students()
r <- binned(d, panels[[1]])
b <- coef(r$model)[r$terms]
sy <- sd(d$Belief_in_Meritocracy)
all <- sd(d$pless25zip)
out <- r$data[, .(students = .N, lowest_x = min(X), highest_x = max(X), sd = sd(D), p5 = quantile(D, 0.05), p95 = quantile(D, 0.95),
  sd_outcome = sd(Belief_in_Meritocracy)), keyby = bin]
out[, `:=`(sd_all = all, standardized_all = b * all / sy, standardized_bin = b * sd / sy,
  students_1sd_all_wide = r$data[, mean(D > median(D) + all | D < median(D) - all), keyby = bin]$V1)]
fwrite(out, "tabs/03_scale.csv")
print(out, digits = 3)
