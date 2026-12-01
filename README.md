Code for reproducing the statistical analyses, figures and tables for the manuscript "Sound-source composition, place function and the appropriateness of urban soundscapes".

## Requirements

- R 4.5+ (developed and verified on R 4.5)

- CRAN packages: `tidyverse`, `lmerTest`, `broom`, `broom.mixed`, `emmeans`, `MASS`, `quantreg`, `patchwork`, `scales`, `ggrepel`, `ggtext`, `ragg`

  ```r
  install.packages(c("tidyverse", "lmerTest", "broom", "broom.mixed", "emmeans",
                     "MASS", "quantreg", "patchwork", "scales", "ggrepel",
                     "ggtext", "ragg"))
  ```

- Python 3.10+ with `pandas`, `numpy` and `python-calamine` (used once, to assemble the analysis table):

  ```bash
  pip install pandas numpy python-calamine
  ```

- No non-standard hardware is required.

## Data

The pipeline pools two survey arms; the analysis table is assembled by `build/build_core.py` from three files in `data/`:

1. **Download** the Chinese survey workbook `SSID_China_urban_soundscape_survey_2018_2025.xlsx` from Mendeley Data, **DOI [10.17632/wr5hrbpjbs](https://doi.org/10.17632/wr5hrbpjbs)** (CC BY 4.0), and place it in `data/`.
2. `data/china_scaffold.csv` (shipped) — the analytic-sample scaffold: which 2,373 respondents are in the frame, the survey language, and the digitised value for the 15 free-text age answers.
3. `data/europe_rows.csv` (shipped) — the European arm: the questionnaire fields of the European subset of the International Soundscape Database (SSID; raw data on Zenodo, DOI [10.5281/zenodo.10672568](https://doi.org/10.5281/zenodo.10672568)) together with the authors' re-analysed binaural indicator battery (average channel, BK Connect), which is not part of the Zenodo release.

`run_all.R` rebuilds the analysis table on every run so the current exclusions are always applied.

## File structure

- `run_all.R` — master script: assembles the analysis table if needed, runs every analysis module that feeds a display item, and regenerates all figures and tables.
- `build/build_core.py` — builds the pooled analysis-ready table `analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv` from the three data files; the transformation code (SATP adjusted-angle ISO coordinates, composition indices, within-language standardisation inputs) is carried verbatim from the working pipeline. Acoustic and psychoacoustic indicators enter as the two-ear average where both channels are valid and as the single valid channel otherwise (an `acoustic_channels` column records which), with 3,743 valid level measurements and 3,742 complete acoustic sets among 3,950 respondents. The builder excludes Noorderplantsoen’s unreliable acoustic indicators while retaining its eight survey responses. Acoustic comparisons use 29 sites; survey-only comparisons retain all 30.
- `_shared/helpers.R` — single data entry point and shared model helpers; `_shared/site_typology.csv` — the 30-site functional typology (assigned from independent site descriptors).
- `analysis_01_appropriateness_inventory/` — inventory audit (site-level profile used by the display scripts).
- `analysis_02` … `analysis_28` — one folder per analysis, run in numeric order. Numbers follow the working pipeline; **16 is intentionally absent** (an exploratory analysis not used in the manuscript). `02` construct divergence (within-site variance explained, site-rank divergence on within-language standardised site means, appropriate-but-not-pleasant share) · `03` cross-language invariance gate · `04` psychoacoustic indicator screen · `05` source composition vs level · `06` space-class simple slopes · `07` sharpness mechanism · `08` behaviour pathway · `09` covariate ladder and inverse-probability weighting · `10` ordinal, equal-site-weights and leave-one-site-out robustness · `11` class-typical profile test · `12` human sound by place · `13` decibel equivalence · `14` site differences beyond composition · `15` appropriateness-premium structure · `17` response-style battery · `18` Mundlak decompositions and bootstraps · `19` composition-coding multiverse · `20` robustness of the place moderations (equal site weights, leave-one-site-out, site-cluster bootstrap, response style) · `21` eventfulness fit · `22` arm-stratified moderations · `23` person generality · `24` city replication · `25` perceived-loudness conditioning · `26` post-review sensitivity checks (cross-arm and paired-outcome contrasts, joint composition + level model, threshold-specific logits with average marginal effects, loudness-share bootstrap CI) · `27` second set of post-review sensitivity checks (one-model class test and between-site SD before and after composition, by-arm site-cluster bootstrap of the place moderations, Europe-only appropriate-but-not-pleasant model) · `28` retrospective held-out site and city comparisons, fits trained on one survey sample and tested on the other, and site rankings by level, pleasantness and appropriateness.
- `display/` — the manuscript display items. `fig1_composition_vs_level.R`, `fig3_natural_by_class.R`, `fig4_human_by_class.R` and `fig5_sa_vs_pleasantness.R` produce Figures 1–4; `fig2_generality.R` produces Supplementary Fig. S3 and `si_figs.R` the other ten supplementary figures; `tables.R` produces Tables I–II and the supplementary table bodies as LaTeX fragments. `style.R` stops the build if an axis limit would exclude a plotted value.

## Usage

From the repository root:

```bash
Rscript run_all.R
```

The full pipeline takes roughly 15–25 minutes on a normal desktop (dominated by the 1,000-resample bootstraps). Outputs are written to:

- `figures/` — Figures 1–4 and Supplementary Fig. S3 (PNG, 600 dpi); `figures/si/` — the other Supplementary Figures
- `output/` — Tables 1–2 (LaTeX `tabular` fragments); `tables/si/` — the Supplementary Table bodies (LaTeX `tabular` fragments)

## License

The code is released under the MIT License (see `LICENSE`). The data files shipped in `data/` are shared under CC BY 4.0: `china_scaffold.csv` matches the Mendeley Data deposit's licence, and `europe_rows.csv` derives from the International Soundscape Database (Mitchell et al., Zenodo, DOI [10.5281/zenodo.10672568](https://doi.org/10.5281/zenodo.10672568), CC BY 4.0) — attribute the database when reusing its fields.
