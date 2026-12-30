library(data.table)
path <- Sys.getenv("DATAVERSE", "../data/raw")
files <- file.path(path, sprintf("Data_Pt%d.rds", 1:2))
stopifnot(identical(unname(tools::md5sum(files)),
                    c("82e969d25a98264bccee715c25031b0b", "f197347bd115b2cff0e3f4bcb382d628")))
parts <- lapply(1:2, function(i) {
  x <- readRDS(file.path(path, sprintf("Data_Pt%d.rds", i)))
  print(table(x$YEAR[!is.na(x$Belief_in_Meritocracy)]))
  x[!is.na(x$Belief_in_Meritocracy), ]
})
d <- rbindlist(parts)
setnames(d, make.names(names(d)))
stopifnot(nrow(d) == 1313454, all(d$YEAR %in% 2005:2008))
saveRDS(d, "../data/raw/answers.rds", compress = FALSE)
