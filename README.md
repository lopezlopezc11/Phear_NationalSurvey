# PhEAR National Survey — analysis code

Reproducible R code for the tables, figures and Additional files of the
manuscript *"Regional variation and practice gaps in prehospital airway
management: a national cross-sectional survey of Spanish EMS
professionals"* (SJTREM).

This repository contains **code only**. The survey data and the manual
review spreadsheets for the free-text question are **not** included (see
[Data availability](#data-availability) below).

## How to run

Open `Phear_NationalSurvey.Rproj` in RStudio, or from the command line:

```r
Rscript R/run_all.R
```

`run_all.R` sources every script in `R/` in dependency order and prints a
clear message for any script it could not run because a required file is
missing (see [Data availability](#data-availability)). It does not stop
on the first such script.

### Folder structure

```
R/              all analysis scripts
data/           plantilla_ministerio.csv (official national workforce by
                territorial unit); data/raw/ is expected but not provided
                (see below)
salidas_v21/    outputs, created by run_all.R (not included in this
                repository, except the two files noted below)
  tablas/       Table 1-3, plus the standalone intermediate versions of
                the Additional file tables, under their internal
                (pre-relabelling) file names:
                  SupplementaryTable_S2_v21.docx  -> Additional file 5
                  Supplementary_Table_S3_v21.docx -> Additional file 6
                  SupplementaryTable_S4_v21.docx  -> Additional file 2, Table A
                  SupplementaryTable_S5_v21.docx  -> Additional file 8
                  SupplementaryTable_S6_v21.docx  -> Additional file 7, Table C
  figuras/      Figure 1-5, plus FigureS1.pdf/.tiff (internal file name;
                used as Additional file 2, Figure A)
  adicionales/  Additional files 2, 5, 6, 7, 8 (final, relabelled versions)
  informes/     diccionario_v21.csv and kappa_v21.csv are provided in this
                repository (see "What produces what" below); the rest of
                this folder, including the text figures used in the
                manuscript, is created by run_all.R
```

## What produces what

### Main-text tables and figures

| Manuscript item | Script |
|---|---|
| Table 1 | `tabla1_v21.R` |
| Table 2 | `tabla2_v21.R` |
| Table 3 | `tabla3_v21.R` |
| Figure 1 (participant flow) | `figura1_flujo_v21.R` |
| Figure 2 (self-reported confidence/preparedness, Likert) | `figura2_likert_v21.R` |
| Figure 3 (structured documentation) | `figura3_documentacion_v21.R` |
| Figure 4 (practice variation by domain, territorial units) | `figura4_dominios_v21.R` |
| Figure 5 (videolaryngoscope availability vs. use) | `figura5_videolaringoscopio_v21.R` |

### Additional files

Built by `build_additional_files_v21.R`, which reuses the already-computed
objects from the scripts below (same data, same formulas — only the
title, label and destination file change) and combines them where the
Additional file groups more than one source:

| Additional file | Built from |
|---|---|
| Additional file 2 (geographic representativeness) | Figure A: `figuraS1_representatividad_v21.R`. Table A: `tabla_S4_v21.R` |
| Additional file 5 (training, by professional category) | `tabla_S2_v21.R` |
| Additional file 6 (practice variability across territorial units) | `tabla_S3_v21.R` |
| Additional file 7 (free-text analysis on priority areas for improvement) | Table A (keyword dictionary): `tabla_S6_mejoras_v21.R` (writes `salidas_v21/informes/diccionario_v21.csv`). Table B (inter-rater agreement): `kappa_segundo_revisor_v21.R` (writes `salidas_v21/informes/kappa_v21.csv`). Table C (thematic classification): `tabla_S6_revision_manual_v21.R` |
| Additional file 8 (difficult-airway assessment tools and preoxygenation) | `tabla2_v21.R` (second output block) |

Additional files 1, 3 and 4 (checklists, expert panel/pilot report,
questionnaire) are not produced by R and are not part of this
repository.

### Supporting scripts

| Script | Purpose |
|---|---|
| `00_preparar_datos.R` | Builds, from the raw survey file, every object the scripts above expect in the environment (`datos_t1`, `datos_t2`, `datos_ccaa`, `datos_s2`, `muestra_ccaa`, `plantilla_ministerio`). Run first by `run_all.R`. |
| `revision_completa_s6_v21.R`, `revision_completa_s6_v21b.R`, `revision_completa_s6_v21c.R` | Build, in sequence, the blind-review spreadsheets for the free-text classification (dictionary-based first pass, then themes split/relabelled after manual review). They document exactly how those manual-review spreadsheets were constructed; they do not overwrite an existing output file. |
| `muestra_segundo_revisor_v21.R` | Draws the independent random sample of 200 free-text responses for the second reviewer. Documents how that sample was constructed; does not overwrite an existing output file. |
| `kappa_segundo_revisor_v21.R` | Computes Cohen's kappa, bootstrap 95% CI and PABAK between the two reviewers (Additional file 7, Table B). |

### Text figures cited in the manuscript

| Script | Reproduces |
|---|---|
| `texto_likert_v21.R` | Per-panel, per-group % and 95% CI cited for Figure 2 |
| `texto_figura3_v21.R` | Per-field % and 95% CI cited for Figure 3 |
| `texto_desglose_exclusiones_v21.R` | Breakdown of the 124 free-text responses excluded (1092 → 968) |
| `texto_solape_protocols_v21.R` | Overlap between the "Protocols and documentation" theme and "Checklists and cognitive aids" / "Debriefing and case review" after manual review |

## Data availability

`data/raw/Phear_NationalSurvey.xlsx` (the raw survey export) and the
manual-review spreadsheets under `salidas_v21/informes/`
(`revision_manual_v21.xlsx`, `revision_completa_v21*.xlsx`,
`segundo_revisor_v21*.xlsx`) are **not distributed in this repository**,
because they contain participant-level data and free-text responses.
They are available from the corresponding author upon reasonable
request.

Any script that needs one of these files prints a clear message and is
skipped by `run_all.R` if the file is not present; everything else runs
normally.

## Session information

Tested with:

```
R version 4.5.3 (2026-03-11)

other attached packages:
  purrr_1.2.2      stringi_1.8.7    stringr_1.6.0    ggrepel_0.9.8
  showtext_0.9-8   showtextdb_3.0   sysfonts_0.8.9   patchwork_1.3.2
  tidyr_1.3.2      ggplot2_4.0.3    officer_0.7.6    flextable_0.10.0
  dplyr_1.2.1      readxl_1.4.5
```
