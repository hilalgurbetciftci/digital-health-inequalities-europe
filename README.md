# Digital health inequalities in Europe

Replication package for the article:

> Metin HG. Absolute and relative inequalities in the diffusion of digital health services: testing the inverse equity hypothesis in European countries. (Submitted manuscript.)

The analysis tests whether gaps in digital health use between education, income and age groups follow the inverse equity hypothesis. It uses Eurostat survey data for European countries, including Türkiye.

## Contents

| Path | What it is |
|---|---|
| `analysis.R` | The only analysis script. Runs every step from raw data to tables and figures. |
| `data/raw/isoc_ci_ac_i_extract.csv` | The Eurostat extract used in the article. |
| `outputs/` | All results: CSV tables, regression output, session info and figures. |
| `renv.lock` | Exact R and package versions. |
| `CITATION.cff` | How to cite this package. |

## Data

Eurostat table `isoc_ci_ac_i` (Individuals - internet activities), unit `PC_IND` (percentage of individuals).

Indicators:
- `I_IHIF` seeking health information online
- `I_IUMAPP` making an appointment with a practitioner via a website or app
- `I_IUAPR` accessing personal health records online

Groups: total (`IND_TOTAL`), education (`I0_2`, `I5_8`), income quartiles (`HHI_Q1`, `HHI_Q4`) and age (`Y16_24`, `Y25_34`, `Y35_44`, `Y45_54`, `Y55_64`, `Y65_74`, `Y25_64`).

Eurostat data are published under the Creative Commons Attribution 4.0 licence (CC BY 4.0), © European Union. Eurostat revises its tables. For this reason the extract used in the article is stored in `data/raw/`. If you delete it, the script downloads the current table, and some numbers may differ slightly.

## How to run

1. Install R (version 4.5.2 was used) and RStudio.
2. Open `digital-health-inequalities-europe.Rproj`.
3. In the console run `renv::restore()` to install the exact package versions.
4. Run `source("analysis.R")`.

The full run takes about 5 to 15 minutes, mostly for the bootstrap (999 replications). For a quick test, run `Sys.setenv(N_BOOT = "19")` first. The seed is fixed (`20261209`).

## Where each result comes from

| Article | File in `outputs/` |
|---|---|
| Table 1 (absolute gaps: peaks and Lind-Mehlum test) | `C9_tablo2_mutlak.csv` |
| Table 2 (relative gaps: joint tests and change per 10 points) | `C9_tablo3_marjinal.csv`, `C4_saglamlik_tum_modeller.csv` (rows `varyant = temel`) |
| Table 3 (age gap in Türkiye vs expected) | `C6_aralik_disi_ve_TR.csv` |
| Data coverage | `C1_veri_denetimi.csv`, `C1_model_kapsami.csv` |
| Figure 1 | `Figure_1.png`, `Figure_1.tiff` |
| Figure 2 | `Figure_2.png`, `Figure_2.tiff`, data in `C5_alti_yas_profili.csv` |
| Supplementary: constant odds ratio reference | `C2_analitik_referans.csv`, `C2_baslangic_OR_ceyrekleri.csv` |
| Supplementary: U test and turning points | `C3_U_testi_donum_noktasi.csv` |
| Supplementary: robustness and wild cluster bootstrap | `C4_saglamlik_tum_modeller.csv` |
| Supplementary: Table S9 and Figure S1 | `C6_LOO_ongoru_tum_ulkeler.csv`, `C6_aralik_disi_ve_TR.csv`, `Figure_S1.png` |
| Full regression output | `C7_regresyon_ciktilari.txt` |
| R session information | `C8_oturum.txt` |
| Flagged Eurostat observations | `C1_bayrakli_gozlemler.csv` |

## Codebook

Column names in the output files are in Turkish.

| Column | Meaning |
|---|---|
| `geo`, `yil` | country code, year |
| `gosterge` | service: `bilgi` health information, `randevu` appointments, `kayit` health records |
| `boyut` | dimension: `egitim` education, `gelir` income, `yas` age 16-24 vs 65-74, `yas_25_64` age 25-64 vs 65-74 |
| `S` | national use (% of individuals) |
| `gap` | absolute gap, advantaged minus disadvantaged group (percentage points) |
| `lor` | log odds ratio, advantaged vs disadvantaged group |
| `m` | simple mean of the two groups' use (%) |
| `n`, `ulke`, `gozlem` | observations, countries, observations |
| `tepe`, `donum` | turning point (peak) of the fitted quadratic |
| `alt`, `ust` | lower and upper limit of a 95% interval |
| `egim`, `t` | slope and its t statistic |
| `LM_p` | Lind-Mehlum test p value |
| `wald_p`, `wcb_p` | Wald test p value, wild cluster bootstrap p value |
| `etki10`, `etki10_S25`... | effect of a 10-point rise in national use on the log odds ratio, at the stated level of use |
| `varyant` | robustness variant: `temel` main, `TR_haric` without Türkiye, `kirp_0.1` and `kirp_1` other bounds, `kirpilan_cikarildi` bounded observations removed |
| `beklenen`, `gozlenen`, `artik` | expected, observed, residual |
| `havuz`, `kesit` | pooled model, latest-year cross-section |
| `havuz_disi`, `kesit_disi` | outside the prediction interval: `UST` above, `ALT` below |
| `sira` | rank |
| `bayrak` | Eurostat flag (`u` low reliability, `b` break in series) |

## Use of AI tools

Claude (Anthropic) and ChatGPT (OpenAI) were used to help write and check the code and to edit the text. The author checked all code and results and takes full responsibility for them.

## Licence

Code: MIT licence (see `LICENSE.md`). Data: CC BY 4.0, © European Union (Eurostat).

## Contact

Hilal Gurbet Metin, İstanbul Nişantaşı University, Vocational School of Health Services.
