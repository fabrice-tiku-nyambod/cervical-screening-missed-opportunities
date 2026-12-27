# Paper 2. Conversion of existing health-system contacts into screening,
# for every country.
#
# Coverage under a conversion scenario:
#   coverage(c) = P(contact) * c + P(no contact) * screening among no-contact
# Contact coverage is held at its observed level, so the scenario describes
# what would follow from converting contacts that already happen, not from
# extending services to women who never present.

suppressPackageStartupMessages({ library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

B <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
p <- readRDS(file.path(B, "data/pooled/pooled_all.rds")) |>
  filter(!is.na(screen), !is.na(w), w > 0)

one <- function(d) {
  des <- svydesign(~psu, strata = ~strata, weights = ~w, data = d, nest = TRUE)
  pc  <- coef(svymean(~anycontact, des, na.rm = TRUE))
  cv  <- coef(svymean(~screen, subset(des, anycontact == 1), na.rm = TRUE))
  nc  <- coef(svymean(~screen, subset(des, anycontact == 0), na.rm = TRUE))
  cov <- function(c) 100 * (pc * c + (1 - pc) * nc)
  need <- (0.70 - (1 - pc) * nc) / pc
  tibble(contact = 100 * pc, conv = 100 * cv, nocontact = 100 * nc,
         current = cov(cv), at20 = cov(.20), at50 = cov(.50), at70 = cov(.70),
         need70 = 100 * need, feasible = need <= 1,
         missed = 100 * pc * (1 - cv))
}

res <- p |> group_by(country) |> group_modify(~ one(.x)) |> ungroup() |>
  arrange(desc(missed))

cat("=============== CONTACT, CONVERSION AND THE 70% TARGET ===============\n")
cat("All values are percentages of women of reproductive age.\n")
cat("need70 is the share of existing contacts that would have to result in\n")
cat("screening for national coverage to reach 70%.\n\n")
print(as.data.frame(res |> transmute(
  Country = country,
  Contact = round(contact, 1), Conversion = round(conv, 1),
  Current = round(current, 1), `At 20%` = round(at20, 1),
  `At 50%` = round(at50, 1), `At 70%` = round(at70, 1),
  `Need for 70%` = round(need70, 0),
  Reachable = ifelse(feasible, "yes", "no"),
  `Reached, missed` = round(missed, 1))), row.names = FALSE)

cat("\n--- summary ---\n")
cat("countries where 70% is reachable by conversion alone:",
    sum(res$feasible), "of", nrow(res), "\n")
cat("median conversion needed:", round(median(res$need70), 0), "%\n")
cat("median reached-but-not-screened:", round(median(res$missed), 1), "%\n")
cat("range of reached-but-not-screened:", round(min(res$missed), 1), "to",
    round(max(res$missed), 1), "%\n")
cat("\ncountries where conversion alone cannot reach 70%:\n")
print(res |> filter(!feasible) |> transmute(country,
        need = round(need70), contact = round(contact, 1)) |>
      as.data.frame(), row.names = FALSE)

saveRDS(res, file.path(B, "data/pooled/conversion.rds"))
write.csv(res |> transmute(Country = country,
    `Contact (%)` = round(contact, 1), `Conversion (%)` = round(conv, 1),
    `Current coverage (%)` = round(current, 1),
    `Coverage at 20% conversion (%)` = round(at20, 1),
    `Coverage at 50% conversion (%)` = round(at50, 1),
    `Conversion needed for 70% (%)` = round(need70, 0),
    `Reached but not screened (%)` = round(missed, 1)),
  file.path(B, "out/tables/table5_conversion.csv"), row.names = FALSE)
cat("\nsaved conversion.rds and table5_conversion.csv\n")
