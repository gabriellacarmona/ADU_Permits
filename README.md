# ADU Permits in the City of Los Angeles, 2017–Present

Analysis of Accessory Dwelling Unit (ADU) permitting in the City of Los Angeles built
from LADBS building-permit records: a documented construction pipeline (what counts as a
valid ADU permit, and whether it is completed, in progress or not live), validation against published academic and
agency counts, and maps/animations of ADU growth citywide and in six candidate Community
Plan Areas. The final communities are **Arleta–Pacoima**, **South Los Angeles** and
**Northeast Los Angeles**.

All results cover **single-family homes only**: ADUs on lots the Assessor's 2026 roll types as
single-family, the same lots the remote sensing work looks at. The steps find ADUs on every
kind of property; step 10 of the filtering log keeps the single-family ones, and one table
shows what is set aside.

**Read the report:** <https://gabriellacarmona.github.io/ADU_Permits/> *(passphrase required — ask Gabriella)*

Gabriella Carmona · UCLA Latino Policy & Politics Institute

## What's here

| Path | What it is |
|---|---|
| `adu_permit_pipeline.Rmd` | The full analysis: identification rules, filtering logs, citywide tables and maps, ADU types, not live applications, decision points and QA log |
| `cpa_section.Rmd` | The section written once and knit for each of the six Community Plan Areas |
| `adu_type_rules.R` | The rules that give every ADU project its type, read from the permits |
| `mailing_list.R` | Builds the mailing list for the three final communities and checks each address (USPS Publication 28 form) |
| `survey_lists/` | The mailing list and its address files. Kept local, never pushed |
| `handchecks/` | Hand-read samples of the rules, the ADU types settled by reading (`adu_type_read_by_hand.csv`), the tests of the type rules (`adu_type_tests.csv`), the number of ADUs read from the permits where the City's count differs (`adu_unit_counts.csv`) and the projects whose ADU a later permit dropped or removed (`adu_project_decisions.csv`) |
| `docs/index.html` | The knitted report, **encrypted** (StatiCrypt) and served by GitHub Pages at the link above; all figures and animations are embedded inside it |
| `data/derived/adu_projects_typed.csv` | One row per ADU project or application on every property type, with its status, type and tags. The report writes it when it is knit, and it is kept local with the rest of `data/derived/`, because some of those files hold parcel numbers; the variable dictionary is in the report's appendix |
| `data/adu_projects.csv` | One row per ADU project (permit + its supplements), 2017–present |
| `data/adu_properties_by_pin.csv` | One row per property (PIN): permits filed, units completed / in progress |
| `data/sf_parcels_by_cpa.csv` | Single-family parcel counts per CPA (County Assessor 2025 roll) — ranking denominator |
| `data/cpa_boundaries.geojson` | Community Plan Area boundaries (LA City Planning GeoHub) |
| `data/parcels_focus.geojson` | Parcel polygons for the three focus CPAs (County Assessor) |
| `scripts/fetch_parcels.py` | Rebuilds `parcels_focus.geojson` from the Assessor's feature service |
| `publish.sh` | One-command re-knit + encrypt + push (see below) |

## Raw data (not in the repo)

Four LADBS extracts, 160 to 300 MB each. Download all four on the same day (the report
checks this from the dates in the file names) and put them in `ADU Permits/`:

| Dataset | Open data ID | Used for |
|---|---|---|
| Building Permits Issued, 2010–2019 | [dyxf-7hc4](https://data.lacity.org/d/dyxf-7hc4) | ADU projects |
| Building Permits Issued, 2020–present | [pi9x-tg5x](https://data.lacity.org/d/pi9x-tg5x) | ADU projects |
| Building Permits Submitted, 2010–2019 | [n3xg-rixm](https://data.lacity.org/d/n3xg-rixm) | Not live applications |
| Building Permits Submitted, 2020–present | [gwh9-jnip](https://data.lacity.org/d/gwh9-jnip) | Not live applications |

Use the page's Export button, or
`https://data.lacity.org/api/v3/views/<id>/export.csv?accessType=DOWNLOAD`. The older
`/api/views/<id>/rows.csv` address stopped working in December 2026.

End each file name with the download date (`_YYYYMMDD.csv`), update the four `path_permits_*`
and `path_submitted_*` params in the `.Rmd`, and knit once with `refresh: true`. The QA log
fails on any project over 10 units that is not on the list of ones already read
(`read_over_10`): read its description, then add it there, to `fixed_one_unit` or to
`handchecks/adu_unit_counts.csv`.

### Census–Assessor gap inputs (`Geographies/informality/`, not in the repo)

The section on likely unpermitted housing compares Census housing units with Assessor
units by block group, after Crane (2020). Its inputs come from the companion informality
analysis (`Altadena_infomality`): the City's 2021 and 2011 Assessor rolls with parcel
coordinates, 2020 and 2010 P.L. 94-171 housing units by block group, TIGER/Line block
groups and places for 2010 and 2020, and that analysis's Table 2 comparison. The
block-group tables built from them are saved in `data/derived/census_assessor_gap_bg2020.csv`
and `data/derived/census_assessor_gap_bg2010.csv`, so a knit without `refresh` reads the
rolls only when those files are missing; the maps still need the TIGER block-group files.

## Reproducing / updating

Requires R with: `dplyr`, `tidyr`, `readr`, `stringr`, `purrr`, `tibble`, `ggplot2`,
`lubridate`, `scales`, `sf`, `knitr`, `kableExtra`, `rmarkdown`, `png`, `jpeg`, `gifski` —
plus Node with [StatiCrypt](https://github.com/robinmoisson/staticrypt)
(`npm install -g staticrypt`) for the report encryption, and a `.report_password`
file in the repo root (one line: the passphrase; it is gitignored and never committed).

To update the published report after editing the `.Rmd` (or refreshing the data):

```bash
./publish.sh "describe your change"
```

That re-knits the report (GIFs included), encrypts it with the passphrase from
`.report_password`, writes it to `docs/index.html`, and pushes; GitHub Pages picks it
up within a couple of minutes. Only the encrypted page is ever committed — the plain
HTML, the PDF, and the standalone figure files stay local so the passphrase actually
protects the content.

## Method in brief

- **What counts as an ADU.** Permits with a nonzero ADU or junior ADU tag; original permits with
  an ADU use type whose description creates a unit; and permits whose description alone shows a
  new unit. Later work on an ADU that already exists (re-roofs, remodels, additions) is left out.
- **Projects.** A permit and its supplements are one project. Duplicate entries of one job, and
  supplements filed under their own number, are merged. Units are netted so corrections cancel;
  eleven unit counts were corrected after reading the permits, and the number of ADUs the
  permits name is used for the projects in `handchecks/adu_unit_counts.csv`.
- **Completed**: a certificate of occupancy, a final inspection or a certificate of completion
  anywhere in the permit chain. **In progress**: issued and not completed, however old.
- **Single-family lots**: use type SFR in the Assessor's 2026 roll. Counts, eligible lots, rankings,
  maps and the mailing list use these lots only.
- **ADU type**: converted garage, new separate unit in the yard, addition attached to the house,
  space converted inside the house, other separate building converted, or an unpermitted unit
  being legalized. Prefabricated units, junior ADUs and conversions with added floor area have
  their own tags.
- **Not live**: ADU applications filed since 2017 that were never issued, plus permits issued and
  then expired, closed, refunded or marked for revocation, plus projects whose ADU a later permit
  dropped from the plans or removed (these carry a tag). An application is dropped when an ADU
  permit was issued on the same property on or after its filing date. Not live applications are
  shown beside the ADU counts and are never part of ADU units, densities or rankings.

- **Mailing list**: one row per single-family property with a completed, in-progress or not live ADU
  in the three final communities, with its APN and address. The address comes from the Assessor and
  is checked against the ADU permits, the ZIP codes of the parcels around it and the other
  addresses on the street. `list_addresses: true` in the `.Rmd` shows the list in the local report;
  `publish.sh` always turns it off and stops if a page to publish contains it.

Full definitions, the count dropped at each step, and comparisons with Crane (2020), Brueckner & Thomaz (2024), HCD APRs and Crosstown LA
are in the report.
