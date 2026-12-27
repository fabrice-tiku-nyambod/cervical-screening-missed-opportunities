# Paper 2, Cameroon DHS 2018 (CMIR71). Build the analysis dataset.
# Corrects three errors in cameroon/R/22_paper2_cervical.R:
#  (1) s1226 is asked of ALL module respondents, not only those who know of a
#      test. The September "cascade" conditioning was wrong.
#  (2) hormonal contraception c(1,3,11) confirmed correct, not a bug.
#      VERIFIED AGAINST CMIR71FL.MAP: 11 IS implants. c(1,3,11) was correct.
#  (3) s1227 (recency) and s1228 (result) were never used.

suppressPackageStartupMessages({ library(haven); library(dplyr) })

IR <- "C:/Users/tikuf/Desktop/DHS/data/cameroon/dhs2018/CMIR71FL.DTA"
OUT <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data"

ir <- read_dta(IR, col_select = c(
  caseid, v001, v002, v003, v005, v021, v022, v024, v025, v012, v013, v106,
  v190, v201, v312, v364, v394, v501, v525, v781, v836, v157, v158, v159,
  s1223, s1224, s1226, s1227, s1228, s1229, m14_1, m15_1))

# HIV serostatus, tested on a subsample. Merged on cluster/household/line.
# hiv05 is the HIV-specific sample weight and must be used for any estimate
# conditioning on serostatus.
ar <- read_dta("C:/Users/tikuf/Desktop/DHS/data/cameroon/dhs2018/CMAR71FL.DTA",
               col_select = c(hivclust, hivnumb, hivline, hiv03, hiv05))
ir <- ir |>
  left_join(ar, by = c("v001" = "hivclust", "v002" = "hivnumb", "v003" = "hivline"))
cat("HIV result available for", sum(ir$hiv03 %in% 0:3), "of", nrow(ir), "women\n")

yn <- function(v) case_when(v == 1 ~ 1L, v %in% c(0, 2) ~ 0L, TRUE ~ NA_integer_)

x <- ir |>
  mutate(
    w = v005 / 1e6,

    ## ---- knowledge and screening -------------------------------------
    heard  = yn(s1223),                       # heard of cervical cancer
    knows  = yn(s1224),                       # heard of a test (asked if heard==1)
    # s1226 is asked of everyone in the module. 8 = don't know -> NA.
    screen = case_when(s1226 == 1 ~ 1L, s1226 == 0 ~ 0L, TRUE ~ NA_integer_),

    # Recency. s1227: 0 = <1 year, 1:49 years, 98 = don't know.
    yrs_since = ifelse(s1227 %in% 0:49, s1227, NA_integer_),
    scr5  = case_when(screen == 0 ~ 0L, screen == 1 & yrs_since <= 5 ~ 1L,
                      screen == 1 & yrs_since > 5 ~ 0L, TRUE ~ NA_integer_),
    scr3  = case_when(screen == 0 ~ 0L, screen == 1 & yrs_since <= 3 ~ 1L,
                      screen == 1 & yrs_since > 3 ~ 0L, TRUE ~ NA_integer_),

    # Result of the last test. 4 = did not receive results.
    got_result = case_when(s1228 %in% c(1, 2, 3) ~ 1L, s1228 == 4 ~ 0L,
                           TRUE ~ NA_integer_),
    abnormal   = case_when(s1228 == 2 ~ 1L, s1228 %in% c(1, 3) ~ 0L,
                           TRUE ~ NA_integer_),

    # Screened although never told of a test, or never heard of the disease.
    scr_unaware = case_when(screen == 1 & heard == 0 ~ 1L,
                            screen == 1 & heard == 1 ~ 0L, TRUE ~ NA_integer_),

    ## ---- cervical cancer risk factors --------------------------------
    debut16 = case_when(v525 %in% 1:15 ~ 1L, v525 %in% 16:49 ~ 0L, TRUE ~ NA_integer_),
    part3   = case_when(v836 %in% 3:95 ~ 1L, v836 %in% 1:2 ~ 0L, TRUE ~ NA_integer_),
    parity5 = as.integer(v201 >= 5),
    hormon  = as.integer(v312 %in% c(1, 3, 11)),  # pill, injection, implant(11)
    # Serostatus. HIV is the strongest single risk factor for cervical cancer
    # and WHO names women living with HIV a priority screening group.
    hivpos  = case_when(hiv03 %in% 1:3 ~ 1L, hiv03 == 0 ~ 0L, TRUE ~ NA_integer_),
    hivwt   = hiv05 / 1e6,

    ## ---- contact with the health system ------------------------------
    hivtest = yn(v781),
    visit12 = yn(v394),
    modfp   = as.integer(v364 == 1),
    anc4    = case_when(m14_1 %in% 4:20 ~ 1L, m14_1 %in% 0:3 ~ 0L, TRUE ~ NA_integer_),
    facdel  = case_when(m15_1 %in% 20:39 ~ 1L, m15_1 %in% 10:19 ~ 0L, TRUE ~ NA_integer_),

    ## ---- covariates ---------------------------------------------------
    media  = as.integer(v157 >= 2 | v158 >= 2 | v159 >= 2),
    age    = as_factor(v013), educ = as_factor(v106), wealth = as_factor(v190),
    urban  = as_factor(v025), region = as_factor(v024), marital = as_factor(v501),
    educ2  = as.integer(v106 == 2), educ3 = as.integer(v106 == 3),
    wealth5 = as.integer(v190 == 5),
    age3049 = as.integer(v012 >= 30 & v012 <= 49))   # WHO priority age band

x <- x |>
  rowwise() |>
  mutate(
    nrisk = sum(c(debut16, part3, parity5, hormon), na.rm = TRUE),
    anycontact = as.integer(any(c(hivtest, visit12, modfp) == 1, na.rm = TRUE)),
    ncontact   = sum(c(hivtest, visit12, modfp), na.rm = TRUE)) |>
  ungroup()

# Risk scores used to rank women for the concentration indices.
#  riskA behavioural and reproductive factors only (0-4)
#  riskB adds age, which is the dominant determinant of cervical cancer
#        incidence and the axis WHO screening policy is actually built on
#  riskC adds HIV serostatus, available on the tested subsample
x <- x |>
  mutate(
    agerisk = case_when(v012 < 25 ~ 0L, v012 < 30 ~ 1L,
                        v012 < 40 ~ 2L, TRUE ~ 3L),
    riskA = nrisk,
    riskB = nrisk + agerisk,
    riskC = ifelse(is.na(hivpos), NA_real_, nrisk + agerisk + 3 * hivpos))

mod <- x |> filter(!is.na(heard))
cat("Women in the cancer module:", nrow(mod), "of", nrow(x), "\n")
cat("Aged 30-49:", sum(mod$age3049), "\n")
cat("Ever screened (unweighted):", sum(mod$screen == 1, na.rm = TRUE), "\n")
cat("Screened but never heard of cervical cancer:",
    sum(mod$screen == 1 & mod$heard == 0, na.rm = TRUE), "\n")
cat("Screened and heard, but not told of a test:",
    sum(mod$screen == 1 & mod$heard == 1 & mod$knows == 0, na.rm = TRUE), "\n")
cat("hormon n =", sum(mod$hormon), " (sensitivity c(1,3,12) n =",
    sum(mod$v312 %in% c(1, 3, 12)), ")\n")

dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
saveRDS(mod, file.path(OUT, "cm2018_analysis.rds"))
cat("saved\n")
