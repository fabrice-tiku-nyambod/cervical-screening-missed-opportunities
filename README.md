# Missed opportunities for cervical cancer screening in 15 sub-Saharan African countries

Analysis pipeline and derived country-level estimates for the manuscript
*"Missed opportunities for cervical cancer screening: an analysis of 16
Demographic and Health Surveys from 15 sub-Saharan African countries."*

**Code and aggregate results only. No microdata.** See [DATA.md](DATA.md) for
how to obtain the surveys.

## What the analysis does

Cervical cancer screening in these settings is largely opportunistic, so
whether a woman is screened depends on two separable things: whether she
reaches health services at all, and whether that contact results in a test.
This pipeline separates the two across 16 Demographic and Health Surveys from
15 countries, covering 258,422 women aged 15-49 years surveyed between 2013 and
2023.

It also tests whether screening reached the women it is intended to reach,
against age, which defines the World Health Organization target, HIV serostatus
in the four surveys carrying linked biomarkers, and four recognized cervical
cancer risk factors, and estimates coverage after reallocating the tests
already performed.

## Surveys

Benin 2017-18, Burkina Faso 2021, Cameroon 2018, Côte d'Ivoire 2021, Gabon
2019-21, Ghana 2022, Kenya 2014, Kenya 2022, Lesotho 2023, Madagascar 2021,
Mauritania 2019-21, Mozambique 2022-23, Namibia 2013, Senegal 2023, Tanzania
2022, Zimbabwe 2015.

Surveys were identified by searching the variable dictionaries of all 217
women's recode files released by the DHS Program for items on cervical cancer
testing, screening or examination. The screening item is not worded identically
everywhere: seven surveys use the standard recode variable `V484B`, eight use a
longer country-specific module, and Zimbabwe and Namibia use their own wording.
`R/10_pool_extract.R` holds the full mapping.

## Running it

Requires R 4.6 or later with `haven`, `dplyr`, `survey`, `ggplot2`,
`patchwork`, `scales`, `ggrepel`, `geosphere`. Paths at the top of each script
point at a local DHS archive and need editing.

```
R/01_build.R           build the Cameroon analysis file
R/02_analysis.R        Cameroon cascade, contact, sensitivity analyses
R/03_concentration.R   concentration indices and conversion scenarios
R/04_mechanism.R       risk and screening across the wealth distribution
R/10_pool_extract.R    extract and harmonize all 16 surveys
R/11_pool_analysis.R   pooled coverage, concentration indices, contact
R/12_pool_models.R     pooled Poisson models with survey fixed effects
R/13_slope_index.R     slope and relative indices of inequality
R/14_conversion.R      conversion scenarios for every country
R/25_figure1_v3.R      figure 1
R/23_figure2.R         figure 2 (supplementary)
R/24_figure3.R         figure 3 (supplementary)
R/30_tables.R          manuscript tables
R/15_targeting.R       targeting against age and risk factors
R/17_hiv_priority.R    screening by HIV serostatus, four linked surveys
R/16_misallocation.R   reallocation counterfactual
R/31_build_docx.py     assemble the manuscript
R/34_strobe.py         STROBE checklist
R/35_check.py          pre-submission checks on the built manuscript
```

Scripts numbered `20`-`22` are superseded figure drafts, kept for provenance.

## Derived data

`derived/` holds country-level estimates only. Nothing in it can identify a
respondent or reconstruct an individual record.

| File | Contents |
|---|---|
| `country_coverage.csv` | screening coverage by survey, ages 15-49 and 30-49 |
| `country_concentration_index.csv` | concentration indices ranked by wealth and by risk |
| `country_slope_index.csv` | slope and relative indices of inequality |
| `country_contact_conversion.csv` | contact, conversion, and conversion scenarios |
| `country_contact_summary.csv` | contact coverage and conversion by country |
| `table1_surveys.csv` … `table4_models.csv` | the manuscript tables as published |

## Methods worth noting

**Survey design.** All estimates are weighted with the women's individual
sample weight and account for the stratified cluster design. For pooled
analyses stratum identifiers are crossed with survey so they stay unique across
countries.

**Concentration index.** Estimated from the weighted fractional rank, with
standard errors from the convenient covariance regression fitted under the
survey design. The Wagstaff normalization is reported because the outcome is
binary.

**Both scales.** Relative measures become unstable where coverage approaches
zero, so the slope index of inequality is reported alongside the concentration
index throughout.

**Conversion scenarios.** Coverage under a scenario is
`P(contact) * c + P(no contact) * screening among the no-contact group`, with
contact coverage held at its observed level. These describe converting contacts
that already happen, not extending services to women who never present.

## Authors

Fabrice T. Nyambod, Johns Hopkins Bloomberg School of Public Health, Baltimore,
Maryland, United States of America (ORCID
[0009-0006-6592-2673](https://orcid.org/0009-0006-6592-2673)).

Asongazie Collins Akendung, Department for Health Sciences, St Mary's
University, Twickenham, London, United Kingdom.

Sunday Eze, School-wide MPH, Johns Hopkins Bloomberg School of Public Health,
Baltimore, Maryland, United States of America.

January G. Msemakweli, Department of Epidemiology, Johns Hopkins Bloomberg
School of Public Health, Baltimore, Maryland, United States of America (ORCID
[0009-0007-6743-8479](https://orcid.org/0009-0007-6743-8479)).

## Citation

Archived at Zenodo. Cite the concept DOI, which always resolves to the latest
version:

> https://doi.org/10.5281/zenodo.25772803

## License

Code is released under the MIT license. Derived estimates are released under
CC BY 4.0. Neither covers the underlying survey data, which remain subject to
the DHS Program's terms of use.
