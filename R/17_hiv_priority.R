# Paper 2. Are women living with HIV screened more often?
#
# WHO names women living with HIV a priority group for cervical screening, so
# serostatus is a targeting criterion defined outside this analysis rather than
# constructed within it. HIV status is a laboratory result, not self-report.
#
# Linkage is only possible where the HIV biomarker (AR) recode comes from the
# same survey round as the women's recode carrying the screening item.

suppressPackageStartupMessages({ library(haven); library(dplyr); library(survey) })
options(survey.lonely.psu = "adjust")

ZIP <- "C:/Users/tikuf/Desktop/DHS/data"
TMP <- "C:/Users/tikuf/AppData/Local/Temp/claude/s/583276773671/scratchpad/hivx"
B   <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
dir.create(TMP, showWarnings = FALSE, recursive = TRUE)

# survey, country, screening variable, AR file
SPEC <- tribble(
  ~ir,      ~ar,      ~country,  ~scr,
  "CMIR71", "CMAR71", "Cameroon", "s1226",
  "GAIR71", "GAAR71", "Gabon",    "s1326",
  "NMIR61", "NMAR61", "Namibia",  "s1010o",
  "ZWIR72", "ZWAR71", "Zimbabwe", "s1108ab")

yn <- function(v) { v <- as.numeric(v)
  dplyr::case_when(v == 1 ~ 1L, v %in% c(0, 2) ~ 0L, TRUE ~ NA_integer_) }

one <- function(r) {
  cat("\n=====", r$country, "=====\n")
  unlink(list.files(TMP, full.names = TRUE), recursive = TRUE)
  unzip(file.path(ZIP, paste0(r$ir, "DT.zip")), exdir = TMP)
  unzip(file.path(ZIP, paste0(r$ar, "DT.zip")), exdir = TMP)
  irf <- list.files(TMP, pattern = paste0("^", substr(r$ir,1,6), ".*\\.DTA$"),
                    full.names = TRUE, ignore.case = TRUE)[1]
  arf <- list.files(TMP, pattern = paste0("^", substr(r$ar,1,2), "AR.*\\.DTA$"),
                    full.names = TRUE, ignore.case = TRUE)[1]
  if (is.na(irf) || is.na(arf)) { cat("  missing file\n"); return(NULL) }

  ir <- read_dta(irf, col_select = any_of(c("v001","v002","v003","v005","v012",
         "v021","v022","v024","v025","v106","v190","v394", r$scr)))
  ar <- read_dta(arf, col_select = any_of(c("hivclust","hivnumb","hivline","hiv03","hiv05")))
  d <- ir |> left_join(ar, by = c("v001"="hivclust","v002"="hivnumb","v003"="hivline"))

  d <- d |> mutate(
    screen = yn(.data[[r$scr]]),
    hivpos = case_when(hiv03 %in% 1:3 ~ 1L, hiv03 == 0 ~ 0L, TRUE ~ NA_integer_),
    hivwt  = as.numeric(hiv05)/1e6, age = as.numeric(v012),
    psu = as.numeric(v021), strata = as.numeric(v022),
    agef = cut(age, c(14,24,34,49)), educf = factor(as.numeric(v106)),
    wealthf = factor(as.numeric(v190)), urbf = factor(as.numeric(v025)))

  n <- sum(!is.na(d$hivpos) & !is.na(d$screen))
  cat("  linked with both HIV result and screening status:", n, "\n")
  if (n < 300) { cat("  too few to analyse\n"); return(NULL) }

  dd <- d |> filter(!is.na(hivpos), !is.na(screen), !is.na(hivwt), hivwt > 0)
  des <- svydesign(~psu, strata = ~strata, weights = ~hivwt, data = dd, nest = TRUE)
  pc <- function(e) { k <- confint(e)*100
    sprintf("%5.2f%% [%5.2f-%5.2f]", coef(e)*100, k[1], k[2]) }
  pos <- svymean(~screen, subset(des, hivpos == 1), na.rm = TRUE)
  neg <- svymean(~screen, subset(des, hivpos == 0), na.rm = TRUE)
  cat("  HIV-positive screened", pc(pos), " n =", sum(dd$hivpos == 1), "\n")
  cat("  HIV-negative screened", pc(neg), " n =", sum(dd$hivpos == 0), "\n")
  m <- try(svyglm(screen ~ hivpos + agef + educf + wealthf + urbf,
                  design = des, family = quasipoisson()), silent = TRUE)
  pr <- lo <- hi <- pv <- NA
  if (!inherits(m, "try-error")) {
    co <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
    pr <- exp(co["hivpos",1]); lo <- exp(ci["hivpos",1]); hi <- exp(ci["hivpos",2])
    pv <- co["hivpos",4]
    cat(sprintf("  adjusted PR %.2f [%.2f-%.2f] p = %.3g\n", pr, lo, hi, pv))
  }
  unlink(list.files(TMP, full.names = TRUE), recursive = TRUE)
  tibble(country = r$country, n_pos = sum(dd$hivpos == 1), n_neg = sum(dd$hivpos == 0),
         pos_pct = 100*coef(pos), neg_pct = 100*coef(neg),
         PR = pr, lo = lo, hi = hi, p = pv)
}

res <- bind_rows(lapply(seq_len(nrow(SPEC)), function(i) one(SPEC[i, ])))
cat("\n=============== SUMMARY ===============\n")
cat("WHO names women living with HIV a priority group for cervical screening.\n\n")
print(as.data.frame(res |> transmute(Country = country,
      `HIV+ screened (%)` = round(pos_pct, 1),
      `HIV- screened (%)` = round(neg_pct, 1),
      `n HIV+` = n_pos,
      `Adjusted PR` = sprintf("%.2f (%.2f to %.2f)", PR, lo, hi),
      p = signif(p, 2))), row.names = FALSE)
saveRDS(res, file.path(B, "data/pooled/hiv_priority.rds"))
write.csv(res, file.path(B, "out/tables/table_hiv_priority.csv"), row.names = FALSE)
cat("\nsaved hiv_priority.rds\n")
