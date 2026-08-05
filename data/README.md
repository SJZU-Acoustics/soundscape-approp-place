# Data folder

Three files belong here; two are shipped with the repository.

| File | Status | Contents |
|---|---|---|
| `SSID_China_urban_soundscape_survey_2018_2025.xlsx` | **download** from Mendeley Data, DOI [10.17632/wr5hrbpjbs](https://doi.org/10.17632/wr5hrbpjbs) (CC BY 4.0) | The Chinese survey master (2,821 records): questionnaire, demographics, WHO-5, and the binaural acoustic/psychoacoustic indicator battery |
| `china_scaffold.csv` | shipped | Analytic-sample scaffold: the 2,373 respondent IDs in the paper's frame, survey language, and the digitised value for the 15 free-text age answers |
| `europe_rows.csv` | shipped | The European arm (1,577 respondents): SSID questionnaire fields plus the authors' re-analysed average-channel indicator battery. Derived from the International Soundscape Database (Mitchell et al., Zenodo, DOI [10.5281/zenodo.10672568](https://doi.org/10.5281/zenodo.10672568)), redistributed and reprocessed under its CC BY 4.0 licence — cite the database when reusing these fields |

`build/build_core.py` (called automatically by `run_all.R`) assembles these into
`analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv`,
the single table every analysis reads.
