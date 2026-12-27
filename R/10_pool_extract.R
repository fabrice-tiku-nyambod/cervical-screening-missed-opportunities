# Paper 2, multi-country. Extract and harmonise 16 DHS surveys.
#
# For each survey: unzip the IR recode to a scratch directory, read only the
# columns needed, harmonise, keep a small per-country file, delete the DTA.
# Disk use stays bounded at roughly one survey at a time.
#
# The screening item is NOT identical across surveys. V484B asks "ever tested
# for cervical cancer by a health care provider"; Cameroon asks "tested for
# cervical cancer"; Zimbabwe asks "ever been screened"; Namibia "ever tested or
# examined". The `fullmodule` flag marks surveys carrying the longer module, so
# the analysis can be repeated on that subset as a wording sensitivity check.

suppressPackageStartupMessages({ library(haven); library(dplyr); library(purrr) })

ZIP <- "C:/Users/tikuf/Desktop/DHS/data"
TMP <- "C:/Users/tikuf/AppData/Local/Temp/claude/s/583276773671/scratchpad/dhsx"
OUT <- "C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening/data/pooled"
dir.create(TMP, showWarnings = FALSE, recursive = TRUE)
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

spec <- tribble(
  ~svy,      ~country,         ~year,   ~scr,       ~knows,    ~recency,   ~result,   ~full,
  "BJIR71",  "Benin",          "2017-18","s1426",   "s1424",   "s1427",    "s1428",   TRUE,
  "BFIR81",  "Burkina Faso",   "2021",   "v484b",   NA,        NA,         NA,        FALSE,
  "CMIR71",  "Cameroon",       "2018",   "s1226",   "s1224",   "s1227",    "s1228",   TRUE,
  "CIIR81",  "Cote d'Ivoire",  "2021",   "v484b",   NA,        NA,         NA,        FALSE,
  "GAIR71",  "Gabon",          "2019-21","s1326",   "s1324",   "s1327",    "s1328",   TRUE,
  "GHIR8C",  "Ghana",          "2022",   "v484b",   NA,        NA,         NA,        FALSE,
  "KEIR72",  "Kenya",          "2014",   "s1008b",  NA,        NA,         NA,        FALSE,
  "KEIR8C",  "Kenya",          "2022",   "v484b",   NA,        NA,         NA,        FALSE,
  "LSIR81",  "Lesotho",        "2023",   "chd27",   "chd25",   "chd28",    "chd29",   TRUE,
  "MDIR81",  "Madagascar",     "2021",   "s1326",   "s1324",   "s1327",    "s1328",   TRUE,
  "MRIR71",  "Mauritania",     "2019-21","s1226",   "s1224",   "s1227",    "s1228",   TRUE,
  "MZIR81",  "Mozambique",     "2022-23","v484b",   "s1103b",  "s1105a",   "s1105b",  TRUE,
  "NMIR61",  "Namibia",        "2013",   "s1010o",  NA,        NA,         NA,        FALSE,
  "SNIR8S",  "Senegal",        "2023",   "v484b",   NA,        NA,         NA,        FALSE,
  "TZIR82",  "Tanzania",       "2022",   "v484b",   NA,        NA,         NA,        FALSE,
  "ZWIR72",  "Zimbabwe",       "2015",   "s1108ab", NA,        "s1108ac",  NA,        TRUE)

STD <- c("v001","v002","v003","v005","v021","v022","v024","v025","v012","v013",
         "v106","v190","v201","v312","v364","v394","v501","v525","v781","v836",
         "v157","v158","v159","m14_1","m15_1")

yn <- function(v) { v <- as.numeric(v)
  dplyr::case_when(v == 1 ~ 1L, v %in% c(0, 2) ~ 0L, TRUE ~ NA_integer_) }

# Zimbabwe codes recency in mixed units: 1xx days, 2xx weeks, 3xx months,
# 4xx years. Everyone else records whole years with 98 for don't know.
to_years <- function(v, svy) {
  v <- as.numeric(v)
  if (svy == "ZWIR72") {
    dplyr::case_when(v >= 100 & v < 199 ~ (v - 100) / 365,
                     v >= 200 & v < 299 ~ (v - 200) / 52,
                     v >= 300 & v < 399 ~ (v - 300) / 12,
                     v >= 400 & v < 499 ~ (v - 400),
                     TRUE ~ NA_real_)
  } else {
    dplyr::case_when(v >= 0 & v <= 64 ~ as.numeric(v), TRUE ~ NA_real_)
  }
}

one <- function(r) {
  cat("\n=====", r$svy, r$country, r$year, "=====\n")
  dta <- file.path(TMP, paste0(sub("DT$", "", r$svy), "FL.DTA"))
  unzip(file.path(ZIP, paste0(r$svy, "DT.zip")), exdir = TMP, overwrite = TRUE)
  f <- list.files(TMP, pattern = "\\.DTA$", full.names = TRUE, ignore.case = TRUE)[1]
  if (is.na(f)) { cat("  NO DTA\n"); return(NULL) }

  want <- c(STD, na.omit(c(r$scr, r$knows, r$recency, r$result)))
  d <- read_dta(f, col_select = any_of(want))
  cat("  rows:", nrow(d), "  cols read:", ncol(d), "\n")

  miss <- setdiff(want, names(d))
  if (length(miss)) cat("  MISSING:", paste(miss, collapse = ", "), "\n")

  g <- function(nm) if (!is.na(nm) && nm %in% names(d)) d[[nm]] else NA

  x <- tibble(
    svy = r$svy, country = r$country, year = r$year, fullmodule = r$full,
    w = as.numeric(d$v005) / 1e6,
    psu = as.numeric(d$v021), strata = as.numeric(d$v022),
    region = as.numeric(d$v024), urban = as.numeric(d$v025),
    age = as.numeric(d$v012), agegrp = as.numeric(d$v013),
    educ = as.numeric(d$v106), wealth = as.numeric(d$v190),

    screen   = yn(g(r$scr)),
    knowstest= yn(g(r$knows)),
    yrs_since= to_years(g(r$recency), r$svy),
    result   = as.numeric(g(r$result)),

    # risk factors
    debut16 = { v <- as.numeric(d$v525)
                case_when(v %in% 1:15 ~ 1L, v %in% 16:49 ~ 0L, TRUE ~ NA_integer_) },
    part3   = if ("v836" %in% names(d)) { v <- as.numeric(d$v836)
                case_when(v %in% 3:95 ~ 1L, v %in% 1:2 ~ 0L, TRUE ~ NA_integer_)
              } else NA_integer_,
    parity5 = as.integer(as.numeric(d$v201) >= 5),
    hormon  = as.integer(as.numeric(d$v312) %in% c(1, 3, 11)),

    # contact with the health system
    hivtest = yn(d$v781),
    visit12 = yn(d$v394),
    modfp   = as.integer(as.numeric(d$v364) == 1),
    anc4    = if ("m14_1" %in% names(d)) { v <- as.numeric(d$m14_1)
                case_when(v %in% 4:20 ~ 1L, v %in% 0:3 ~ 0L, TRUE ~ NA_integer_)
              } else NA_integer_,
    media   = as.integer(as.numeric(d$v157) >= 2 | as.numeric(d$v158) >= 2 |
                         as.numeric(d$v159) >= 2))

  x <- x |>
    mutate(
      nrisk   = rowSums(cbind(debut16, part3, parity5, hormon), na.rm = TRUE),
      ncontact= rowSums(cbind(hivtest, visit12, modfp), na.rm = TRUE),
      anycontact = as.integer(ncontact > 0),
      agerisk = case_when(age < 25 ~ 0L, age < 30 ~ 1L, age < 40 ~ 2L, TRUE ~ 3L),
      age3049 = as.integer(age >= 30 & age <= 49),
      scr5    = case_when(screen == 0 ~ 0L, screen == 1 & yrs_since <= 5 ~ 1L,
                          screen == 1 & yrs_since > 5 ~ 0L, TRUE ~ NA_integer_))

  cat("  screened:", sum(x$screen == 1, na.rm = TRUE),
      " of", sum(!is.na(x$screen)),
      sprintf(" (%.2f%% unweighted)", 100 * mean(x$screen, na.rm = TRUE)), "\n")
  cat("  risk factors non-missing: debut16", sum(!is.na(x$debut16)),
      " part3", sum(!is.na(x$part3)), " parity5", sum(!is.na(x$parity5)), "\n")
  cat("  contacts: anycontact", sum(x$anycontact == 1, na.rm = TRUE),
      " anc4", sum(x$anc4 == 1, na.rm = TRUE), "\n")
  if (!is.na(r$recency)) cat("  recency available:", sum(!is.na(x$yrs_since)), "\n")

  saveRDS(x, file.path(OUT, paste0(r$svy, ".rds")))
  unlink(list.files(TMP, full.names = TRUE), recursive = TRUE)
  x
}

all <- map(seq_len(nrow(spec)), ~ one(spec[.x, ]))
pool <- bind_rows(all)
cat("\n\n================ POOLED ================\n")
cat("surveys:", n_distinct(pool$svy), "  women:", nrow(pool), "\n")
print(pool |> group_by(country, year) |>
        summarise(n = n(), screened = sum(screen == 1, na.rm = TRUE),
                  pct = round(100 * mean(screen, na.rm = TRUE), 2),
                  .groups = "drop"), n = 20)
saveRDS(pool, file.path(OUT, "pooled_all.rds"))
cat("\nsaved pooled_all.rds\n")
