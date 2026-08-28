Code for reproducing the statistical analyses, figures and tables for the manuscript "Sound-source composition and place function shape the appropriateness of urban soundscapes".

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

`run_all.R` builds the table automatically on first run (or run `python3 build/build_core.py` yourself).

## File structure

- `run_all.R` — master script: assembles the analysis table if needed, runs every analysis module that feeds a display item, and regenerates all figures and tables.
- `build/build_core.py` — builds the pooled analysis-ready table `analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv` from the three data files; the transformation code (SATP adjusted-angle ISO coordinates, composition indices, within-language standardisation inputs) is carried verbatim from the working pipeline. Acoustic and psychoacoustic indicators enter as the two-ear average where both channels are valid and as the single valid channel otherwise (an `acoustic_channels` column records which), so every site contributes acoustic cases and the acoustic sample is 3,749 of the 3,950 respondents.
- `_shared/helpers.R` — single data entry point and shared model helpers; `_shared/site_typology.csv` — the 30-site functional typology (assigned from independent site descriptors).
- `analysis_01_appropriateness_inventory/` — inventory audit (site-level profile used by the display scripts).
- `analysis_02` … `analysis_26` — one folder per analysis, run in numeric order. Numbers follow the working pipeline; **16 and 20 are intentionally absent** (exploratory analyses not used in the manuscript). `02` construct divergence (incremental variance, site-rank divergence, appropriate-but-not-pleasant share) · `03` cross-language invariance gate · `04` psychoacoustic indicator screen · `05` source composition vs level · `06` space-class simple slopes · `07` sharpness mechanism · `08` behaviour pathway · `09` covariate ladder and inverse-probability weighting · `10` ordinal, equal-site-weights and leave-one-site-out robustness · `11` expectation-fit test · `12` human sound by place · `13` decibel equivalence · `14` place-identity premium · `15` appropriateness-premium structure · `17` response-style battery · `18` Mundlak decompositions and bootstraps · `19` composition-coding multiverse · `21` eventfulness fit · `22` arm-stratified moderations · `23` person generality · `24` city replication · `25` perceived-loudness conditioning · `26` post-review sensitivity checks (cross-arm and paired-outcome contrasts, joint composition + level model, threshold-specific logits, loudness-share bootstrap CI).
- `display/` — the manuscript display items: `fig1`–`fig5` (main figures), `si_figs.R` (ten supplementary figures), `tables.R` (Tables 1–2 and the supplementary tables as LaTeX fragments).

## Usage

From the repository root:

```bash
Rscript run_all.R
```

The full pipeline takes roughly 15–25 minutes on a normal desktop (dominated by the 1,000-resample bootstraps). Outputs are written to:

- `figures/` — Figures 1–5 (PNG, 600 dpi); `figures/si/` — Supplementary Figures
- `output/` — Tables 1–2 and the Supplementary Tables (LaTeX `tabular` fragments)

## License

The code is released under the MIT License (see `LICENSE`). The data files shipped in `data/` are shared under CC BY 4.0: `china_scaffold.csv` matches the Mendeley Data deposit's licence, and `europe_rows.csv` derives from the International Soundscape Database (Mitchell et al., Zenodo, DOI [10.5281/zenodo.10672568](https://doi.org/10.5281/zenodo.10672568), CC BY 4.0) — attribute the database when reusing its fields.
