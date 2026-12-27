suppressPackageStartupMessages({library(haven); library(dplyr)})
ir <- read_dta("C:/Users/tikuf/Desktop/DHS/data/cameroon/dhs2018/CMIR71FL.DTA",
  col_select=c(v005,v021,v022,v024,v025,v013,v312,v364,v394,v781,
               s1223,s1224,s1226,s1227,s1228,s1229))
cat("N women:", nrow(ir), "\n\n")
for (v in c("s1223","s1224","s1226","s1227","s1228","s1229")) {
  cat("---", v, "---\n"); print(table(ir[[v]], useNA="always")); cat("\n")
}
cat("=== SKIP STRUCTURE: s1226 by s1224 ===\n")
print(table(s1224=ir$s1224, s1226=ir$s1226, useNA="always"))
cat("\n=== s1224 by s1223 ===\n")
print(table(s1223=ir$s1223, s1224=ir$s1224, useNA="always"))
cat("\n=== s1228 (result) by s1226 (tested) ===\n")
print(table(s1226=ir$s1226, s1228=ir$s1228, useNA="always"))
cat("\n=== s1229 (meds) by s1228 (result) ===\n")
print(table(s1228=ir$s1228, s1229=ir$s1229, useNA="always"))
cat("\n=== s1227 recency among tested ===\n")
print(table(ir$s1227[ir$s1226==1], useNA="always"))
cat("\n=== v312 contraceptive method distribution ===\n")
print(as.data.frame(table(v312=as_factor(ir$v312))))
cat("\n=== v364 ===\n"); print(table(as_factor(ir$v364), useNA="always"))
