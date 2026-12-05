# MLI_JMMI_Dashboard

**ICSM Mali – JMMI dashboard.** R Shiny dashboard for the monthly **Initiative conjointe de suivi des marchés (ICSM / JMMI)** of REACH Mali. Field and assessment teams upload Kobo exports in the browser, click **Lancer**, and download formatted Excel workbooks. No R knowledge is needed to use it.

It covers the whole monthly cycle:
- daily monitoring during collection;
- two-pass data cleaning;
- the monthly analysis: median prices, the **food MEB** (basket set by CWG zone, costed per cercle and for all markets), the Market Functionality Score and a descriptive analysis of the whole questionnaire by cercle.

It also produces a one-page summary of the month.

> **Status (December 2026):** built and tested on simulated data; **not deployed yet**. The food basket quantities are **provisional** until validated by the Cash Working Group (CWG). The interface and outputs are in French; this README and the code comments are in English and French.

Adapted from the REACH Central African Republic JMMI dashboard (same interface and modes), with a Mali-specific MEB, cleaning and analysis.

---

## What it does

| Mode (step 1 in the app) | When | Upload | You get |
|---|---|---|---|
| **Suivi quotidien** | every day of collection | Kobo export + Kobo tool | `MLI_ICSM_<mois>_maj_quotidienne_….xlsx`: where prices are still missing, prices per cercle, quality per enumerator |
| **Nettoyage → Pour suivi** (pass 1) | end of collection | Kobo export + tool | `MLI_ICSM_<mois>_suivi_a_verifier_….xlsx`: everything to review in one workbook, for the field team to fill in |
| **Nettoyage → Finale** (pass 2) | after the review | same + the filled workbook + EUR/USD rates | `REACH_MLI_Dataset_ICSM_<Mois>-<Année>.xlsx`: cleaned dataset, logs, prices in XOF, EUR and USD |
| **Analyse mensuelle** | after cleaning | the cleaned dataset (+ last month's analysis, optional) | `REACH_MLI_Analyse_ICSM_<Mois>-<Année>.xlsx` + the summary page `REACH_MLI_Synthese_ICSM_<Mois>-<Année>.html` |

A separate button downloads the full methodology as an HTML page, generated from the same parameters as the calculation.

### Highlights
- **Food MEB.** The basket follows the CWG's 9 zones (the reference cereal and tuber change by zone) and is costed per cercle (market) and for all markets (no region or zone totals). It is given per person and per household of 5, in XOF, EUR and USD.
- **Data sufficiency rules** taken from the CAR dashboard:
  - an item counts in a cercle from **3 prices**, with a fallback price below that (region → CWG zone → national);
  - a cercle's MEB is calculated only if **at least 9 of its 13 items** have 3 prices;
  - the ToR target of **4 prices** per item and market is tracked during collection.
- **Guided review.** One review workbook gathers:
  - logical checks and suspicious values;
  - unusual prices, each shown with every field of its item and a **suggested correction** (e.g. "zéro en trop ? prix saisi / 10 = 555");
  - "autre" answers to recode;
  - manual correction and deletion journals.
- **Exact price recalculation.** Pass 2 re-runs the Kobo tool's own formulas (a vectorised XPath evaluator) after every correction, then adds EUR/USD columns using the HQ naming.
- **Market Functionality Score** (REACH method, IMPACT guidance v4), by cercle, with a provisional classification.
- **Monthly summary page**, with the figures of the REACH factsheet: key figures, a cercle map of the food MEB on a colour-intensity scale, the biggest price changes (when last month's analysis is uploaded), cercles to watch, and **market functionality**: score by cercle and dimension with a map, access barriers, availability, stock alerts, supply difficulties, customers and vendors. A **draft text** (key messages and a short reading of each section) is written by fixed rules from the month's figures, for the team to check and rewrite. Standalone HTML, no extra package.
- **Self-contained workbooks.** The READ_ME gives the context, objectives, research questions, methods and limits (from the ToR and the DAP). Price and MEB evolution tabs appear only when last month's analysis is uploaded.
- **Guardrails:** wrong files, edited exports, absurd exchange rates or a half-filled review workbook stop the run with a plain-French message saying what to do. Softer issues appear as warnings in the app and the run log.

<p align="center">
  <img src="docs/img/synthese_mensuelle.png" alt="Monthly summary page: key figures and the cercle map of the food MEB" width="640">
</p>

<p align="center"><em>Monthly summary page (simulated data). Below: the daily "gaps to fill" sheet, one row per assessed cercle.</em></p>

<p align="center">
  <img src="docs/img/manques_a_combler.png" alt="Daily monitoring sheet Manques_a_combler" width="900">
</p>

---

## Quick start

**Requirements:** R ≥ 4.3 with these packages:
- `shiny`, `shinyjs`, `shinythemes`, `htmltools`, `tidyverse`, `readxl`, `writexl`, `openxlsx`, `openxlsx2`, `labelled`, `srvyr`;
- the IMPACT packages from GitHub.

```r
install.packages(c("shiny", "shinyjs", "shinythemes", "htmltools", "tidyverse", "readxl", "writexl",
                   "openxlsx", "openxlsx2", "labelled", "srvyr", "devtools"))
devtools::install_github("impact-initiatives/cleaningtools")
devtools::install_github("impact-initiatives/analysistools")
devtools::install_github("impact-initiatives/presentresults")
```

**Run the app:** open `MLI_JMMI_Dashboard.Rproj`, then

```r
shiny::runApp()
```

**Try it with the samples** in `sample_input/` (1,000 simulated interviews and the Kobo tool):
1. **Suivi quotidien:** upload the export and the tool.
2. **Nettoyage → Pour suivi:** same files; fill in "Que faire ?" in the downloaded workbook.
3. **Nettoyage → Finale:** same files + the filled workbook.
4. **Analyse mensuelle:** upload the Finale workbook.

`sample_output/` shows what each step produces.

Run times on a laptop with 1,000 interviews:
- daily monitoring: under a minute;
- each cleaning pass: 1–2½ minutes;
- monthly analysis: 3–8 minutes depending on the laptop's load (its questions are shared among up to 6 R processes).

---

## Repository layout

```
├── app.R                    Shiny app: interface, file checks, runs each step in an isolated temp folder
├── 1_suivi_quotidien.R      step 1: daily monitoring
├── 2_nettoyage_final.R      step 2: cleaning, pass 1 (review workbook) and pass 2 (final dataset)
├── 3_analyse_mensuelle.R    step 3: monthly analysis
├── styles.css
├── scripts/                 functions used by the three steps
│   ├── parametres_mli.R     all country settings: currency, rates, thresholds, file names, guardrails
│   ├── meb_mli.R            food MEB by CWG zone
│   ├── mfs.R                Market Functionality Score (choice codes declared at the top)
│   ├── evaluation_xlsform.R recomputes the Kobo calculate fields (XPath evaluator)
│   ├── suivi_qualite.R      daily sheets "Manques_a_combler" and "Enqueteurs"
│   ├── evolution_prix.R     price evolution sheet (with last month's analysis)
│   ├── synthese.R           monthly summary page (HTML, SVG charts and map)
│   ├── methodology.R        downloadable methodology page
│   └── …                    cleaning, analysis and formatting functions (from the CAR dashboard, adapted)
├── ressources/
│   ├── MLI_parametres_meb.xlsx   items and price bounds, CWG zones, the 40 assessed cercles, food basket, thresholds, change log
│   ├── check_list_mli.xlsx       logical checks
│   ├── MLI_regions_svg.csv       simplified region boundaries for the map
│   ├── MLI_cercles_svg.csv       cercle chefs-lieux for the maps
│   └── Checklist-Template_…xlsx  REACH minimum standards checklist
├── sample_input/            simulated Kobo export (with planted errors) + Kobo tool
├── sample_output/           what each step produces from the samples
├── tests/                   end-to-end test, independent recalculation, sample builder
└── docs/                    technical reference, user guide (FR), MFS method (FR), run times (FR), images
```

---

## Configuration

Most changes need no code. They go in:

| What changes | Where |
|---|---|
| USD rate (BCEAO reference rate, every cycle), thresholds, file names | `scripts/parametres_mli.R` |
| Food basket quantities, CWG zones, cereal by cercle, price bounds, assessed cercles, MEB sufficiency thresholds | `ressources/MLI_parametres_meb.xlsx` (log each change in its `journal` sheet) |
| Logical checks | `ressources/check_list_mli.xlsx` |
| Kobo choice codes used by the MFS (after a tool change) | top of `scripts/mfs.R` |

After any change, run the tests (below).

---

## Testing

```bash
Rscript tests/test_pipeline_mli.R          # all four steps exactly as the app runs them + 80 checks (~15 min)
Rscript tests/verifier_resultats.R         # independent recalculation of MEB, prices, MFS and descriptive analysis (~2 min)
Rscript tests/verifier_resultats.R <Dataset.xlsx> <Analyse.xlsx>   # same check on any month's real workbooks
Rscript tests/creer_echantillon_1000.R     # rebuild the sample (after a Kobo tool change)
```

- **`test_pipeline_mli.R`** checks each step's output: sheets, EUR/USD columns, MEB rules, MFS and guardrails.
- **The sample data** is a realistic simulation of the Kobo tool, with **19 known errors** planted in it (`tests/erreurs_plantees.csv`): prices ×10, ×100 or ÷10, a mis-weighed unit, suspicious values, a duplicated interview, and manual corrections.
  - The test fills the review workbook as the field team would.
  - It checks that every error is flagged in pass 1 and every decision is applied in pass 2.
- **`verifier_resultats.R`** recomputes the results independently from the documented method, without the pipeline's calculation functions.

---

## Deployment

**Not deployed.** Deploy only after REACH Mali confirms. The command, from the dashboard folder:

```r
rsconnect::deployApp(appName = "mli_jmmi_dashboard", account = "impact-initiatives",
                     appFiles = setdiff(list.files(recursive = TRUE),
                                        list.files(c("sample_input", "sample_output", "tests", "docs"), recursive = TRUE, full.names = TRUE)))
```

- **Never reuse the CAR dashboard's `rsconnect/` folder:** deploying with it would overwrite the live CAR app.
- **On a small server**, if the analysis runs out of memory, set `PROCESSUS_ANALYSE` to 1 or 2 in `scripts/parametres_mli.R`. Results are identical, only slower.

---

## Documentation

| Document | For | Content |
|---|---|---|
| [docs/TECHNICAL_REFERENCE.md](docs/TECHNICAL_REFERENCE.md) | maintainers | How every result is calculated, verification, guardrails, maintenance checklist, changes from the CAR dashboard, known limitations |
| [docs/GUIDE_UTILISATEUR_FR.md](docs/GUIDE_UTILISATEUR_FR.md) | field and assessment teams (FR) | The monthly steps, filling in the review workbook, what the outputs mean |
| [docs/Methodologie_MFS.md](docs/Methodologie_MFS.md) | analysts (FR) | Market Functionality Score: indicators, thresholds, classification |
| [docs/DUREES_EXECUTION.md](docs/DUREES_EXECUTION.md) | maintainers (FR) | Measured run times |
| Methodology page (button in the app) | partners, CWG (FR) | Basket, sampling, cleaning, MEB by CWG zone, currency, MFS, limitations |

---

## Data and limitations

- **No real data in this repository.** The samples are simulated. Do not commit real Kobo exports.
  - The final dataset drops personal data: GPS, device, shop name, enumerator ID.
  - The daily monitoring workbook keeps pseudonymous enumerator codes and is for internal use only.
- **Provisional MEB.** The food basket quantities are still being validated with the CWG, so costs must not be published as an MEB before validation.
- **Food basket only.** The non-food basket is not computed yet; the parameter workbook already accepts non-food rows.
- **Indicative results.** Markets and traders are sampled purposively. The MFS classification is provisional until two pilot cycles are done (ToR).

---

## Credits

Developed for **REACH Mali** (IMPACT Initiatives), with ACPED and AVS as data collection partners, for the Mali Cash Working Group. Adapted from the REACH Central African Republic JMMI dashboard. Uses the IMPACT R packages [`cleaningtools`](https://github.com/impact-initiatives/cleaningtools), [`analysistools`](https://github.com/impact-initiatives/analysistools) and [`presentresults`](https://github.com/impact-initiatives/presentresults).

No license file is included: contact REACH Mali before reusing the code or outputs.
