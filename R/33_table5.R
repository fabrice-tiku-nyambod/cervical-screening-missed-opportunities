suppressPackageStartupMessages(library(dplyr))
B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
m <- readRDS(file.path(B,"data/pooled/misallocation.rds"))$realloc
t5 <- m |> arrange(desc(gain)) |> transmute(
  Country = country,
  `Screens to women <30 (%)` = round(screens_moved_pct,1),
  `Coverage 30-49 now (%)`   = round(coverage_now,1),
  `After reallocation (%)`   = round(coverage_after,1),
  `Gain (pp)`                = round(gain,1))
write.csv(t5, file.path(B,"out/tables/table5_reallocation.csv"), row.names=FALSE)
cat("table5_reallocation.csv:", nrow(t5), "rows\n")
