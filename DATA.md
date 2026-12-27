# Data

## What is in this repository

Analysis code, and country-level derived estimates in `derived/`. Nothing here
is individual-level.

## What is not, and why

The analysis uses Demographic and Health Survey women's recode files, which
contain individual records for 258,422 women. The DHS Program's terms of use
do not permit redistribution of those files, so they are not included and the
intermediate objects built from them are not included either.

## Obtaining the surveys

Register at https://dhsprogram.com/data/, describe the intended use, and
request the women's recode (IR) files for the countries and years listed in the
README. Access is free. Approval usually takes a few days.

The Cameroon analysis additionally uses the HIV biomarker recode (AR) file for
2018, merged on cluster, household and line number.

## Reproducing the analysis

Place the recode files in a single directory and edit the paths at the top of
`R/10_pool_extract.R`, then run the scripts in the order given in the README.
`R/10_pool_extract.R` extracts one survey at a time, keeps only the columns
needed, writes a small per-survey file and deletes the extracted recode, so
disk use stays bounded.

Harmonisation of the screening item across surveys is documented in the `spec`
table at the top of that script.
