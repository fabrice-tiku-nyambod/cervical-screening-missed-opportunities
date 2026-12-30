# Paper 2. Two questions about where screening actually goes.
#
# (1) Why are women under 30 screened at all? If their screening runs through
#     pregnancy-related contact, then mis-targeting by age is a consequence of
#     opportunistic delivery rather than a separate failure.
# (2) What would follow from reallocating the screens already performed to the
#     age band WHO targets? This spends no additional test and no additional
#     visit, so it is the most conservative counterfactual available.

suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  filter(!is.na(screen), !is.na(w), w > 0, !is.na(age))
des <- svydesign(~psu, strata = ~interaction(country, strata, drop = TRUE),
                 weights = ~w, data = p, nest = TRUE)

cat("=============== 1. ROUTE OF CONTACT, BY AGE ===============\n")
cat("Among women who were screened, which contacts did they report?\n\n")
scr <- subset(des, screen == 1)
rows <- lapply(c(anc4 = "ANC, 4+ visits", modfp = "Modern contraception",
                 hivtest = "Ever HIV tested", visit12 = "Facility visit, 12 mo"),
  function(lbl) NULL)
VARS <- c(anc4 = "ANC, 4+ visits", modfp = "Modern contraception",
          hivtest = "Ever HIV tested", visit12 = "Facility visit, 12 mo")
res <- bind_rows(lapply(names(VARS), function(v) {
  e <- svyby(as.formula(paste0("~", v)), ~I(age < 30), scr, svymean, na.rm = TRUE)
  data.frame(Contact = VARS[[v]],
             `screened, under 30 (%)` = round(100 * e[[v]][2], 1),
             `screened, 30-49 (%)`    = round(100 * e[[v]][1], 1),
             check.names = FALSE)
}))
print(res, row.names = FALSE)

cat("\n--- the same contacts among ALL women, for reference ---\n")
ref <- bind_rows(lapply(names(VARS), function(v) {
  e <- svyby(as.formula(paste0("~", v)), ~I(age < 30), des, svymean, na.rm = TRUE)
  data.frame(Contact = VARS[[v]],
             `all women under 30 (%)` = round(100 * e[[v]][2], 1),
             `all women 30-49 (%)`    = round(100 * e[[v]][1], 1),
             check.names = FALSE)
}))
print(ref, row.names = FALSE)

cat("\n=============== 2. REALLOCATING SCREENS ALREADY PERFORMED ===============\n")
cat("If every test given to a woman under 30 had instead gone to an unscreened\n")
cat("woman aged 30-49, with no additional test and no additional visit.\n\n")

re <- p |> group_by(country) |> group_modify(~{
  d <- svydesign(~psu, strata = ~strata, weights = ~w, data = .x, nest = TRUE)
  # weighted population shares
  n_all   <- sum(.x$w)
  n_30_49 <- sum(.x$w[.x$age >= 30 & .x$age <= 49])
  scr_u30 <- sum(.x$w[.x$screen == 1 & .x$age < 30])
  scr_t   <- sum(.x$w[.x$screen == 1 & .x$age >= 30 & .x$age <= 49])
  now  <- 100 * scr_t / n_30_49
  # cap the gain at the number of unscreened women in the band
  room <- n_30_49 - scr_t
  moved <- min(scr_u30, room)
  after <- 100 * (scr_t + moved) / n_30_49
  tibble(coverage_now = now, coverage_after = after, gain = after - now,
         screens_moved_pct = 100 * scr_u30 / (scr_u30 + scr_t))
}) |> ungroup() |> arrange(desc(gain))

print(as.data.frame(re |> transmute(Country = country,
      `30-49 coverage now (%)`        = round(coverage_now, 1),
      `after reallocation (%)`        = round(coverage_after, 1),
      `gain (pp)`                     = round(gain, 1),
      `share of screens moved (%)`    = round(screens_moved_pct, 1))),
      row.names = FALSE)

cat(sprintf("\nMedian gain from reallocation alone: %.1f percentage points\n",
            median(re$gain)))
cat(sprintf("Largest gain: %.1f pp (%s)\n", max(re$gain), re$country[which.max(re$gain)]))

saveRDS(list(route = res, route_ref = ref, realloc = re),
        file.path(B, "data/pooled/misallocation.rds"))
write.csv(re, file.path(B, "out/tables/table_reallocation.csv"), row.names = FALSE)
cat("\nsaved misallocation.rds and table_reallocation.csv\n")
