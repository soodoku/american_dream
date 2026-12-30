# Start with all answers to measure exclusions before requiring complete controls.
library(data.table)
setDTthreads(3)
d <- readRDS("../data/raw/answers.rds")
setDT(d)
setnames(d, "Belief_in_Meritocracy", "y")
area <- c("Zip.Education", "Zip.Income", "Zip.Unemployment", "Zip.White",
          "Zip.Density", "Percent.Voted.Bush")
person <- c("Female", "White", "Citizen", "Political_Orientation",
            "No.Religious.Affiliation", "Attend_Church", "Income",
            "Mothers.Education", "Fathers.Education", "Conservative.Parent.Career")
exposures <- c("Gini", "Ratio_8020")
controls <- c(area, person)
take <- function(x) d[complete.cases(d[, c("y", x, controls, "YEAR", "School_Code"), with = FALSE])]
