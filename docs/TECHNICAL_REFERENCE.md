# Mali ICSM / JMMI Dashboard – technical reference

Maintainer's manual: how each result is calculated, how it was verified, guardrails, maintenance, and the changes from the CAR dashboard. For a short overview and quick start, see the [README](../README.md).

Shiny dashboard for the monthly **ICSM / JMMI (Initiative conjointe de suivi des marchés)** data pipeline of REACH Mali. It is adapted from the REACH Central African Republic JMMI dashboard (`../../02.RCA-JMMI-Dashboard`) and keeps that dashboard's interface and its four modes:
- daily monitoring during collection;
- two-pass data cleaning, with every price also converted to EUR and USD;
- the monthly analysis: median prices, the **food MEB** (basket set by CWG zone, costed per cercle and for all markets), the Market Functionality Score (MFS) and a descriptive analysis of the whole questionnaire by cercle.

Users do not need R. They upload Excel files in the browser, click **Lancer**, and download the resulting workbook.

| | |
|---|---|
| **Status** | Not deployed (see [Deploy](#deploy-to-shinyappsio)) |
| **Interface language** | French (screens, workbooks, messages). This reference and code comments are for maintainers. |
| **Sample data** | 1,000 *simulated* interviews (25 per cercle, the 40 cercles of the CWG list, 3–16 Dec 2026) in Kobo-export layout, collected as in the ToR (4+ prices per item and cercle), with 19 planted errors to test the cleaning. No real data is included. |
| **Results verified** | 4 Dec 2026, by an independent recalculation of the MEB, MFS, prices and descriptive analysis, and by the planted-error test of the cleaning (section 6) |
| **Other documents** (this folder) | [`GUIDE_UTILISATEUR_FR.md`](GUIDE_UTILISATEUR_FR.md): user guide (French) · [`Methodologie_MFS.md`](Methodologie_MFS.md): MFS calculation reference (French) · [`DUREES_EXECUTION.md`](DUREES_EXECUTION.md): measured run times (French) · methodology HTML: button in the app |

**Contents**
1. [What the dashboard does](#1-what-the-dashboard-does)
2. [How the results are calculated](#2-how-the-results-are-calculated)
3. [Folder contents](#3-folder-contents)
4. [Sample files](#4-sample-files)
5. [Running, testing and deploying](#5-running-testing-and-deploying)
6. [Verification of the results](#6-verification-of-the-results)
7. [Guardrails](#7-guardrails)
8. [Maintenance: every new round](#8-maintenance-every-new-round)
9. [Changes from the CAR dashboard](#9-changes-from-the-car-dashboard)
10. [Known limitations](#10-known-limitations)

---

## 1. What the dashboard does

The mode is chosen in **Étape 1 – Que voulez-vous faire ?**

| Mode | When | Inputs | Output |
|---|---|---|---|
| **Suivi quotidien** | During collection, as often as needed | Raw Kobo export + Kobo tool | `MLI_ICSM_<mois>_maj_quotidienne_<date>_<heure>.xlsx` |
| **Nettoyage → Pour suivi** (pass 1) | Once collection is closed | Raw Kobo export + Kobo tool (+ optional previous "suivi à vérifier", to carry decisions forward) | `MLI_ICSM_<mois>_suivi_a_verifier_<date>_<heure>.xlsx`, filled in by the field team |
| **Nettoyage → Finale** (pass 2) | After the field team has filled in the workbook | Same export and tool + the **filled** workbook + EUR/XOF and USD/XOF rates | `REACH_MLI_Dataset_ICSM_<Mois>-<Année>.xlsx` (final cleaned dataset) |
| **Analyse mensuelle** | After cleaning | The final cleaned dataset (+ optional previous month's **analysis** workbook) | `REACH_MLI_Analyse_ICSM_<Mois>-<Année>.xlsx` |

Under **Lancer**, the app shows the estimated duration for the uploaded file; a timer runs during processing. Files are checked before anything runs (section 7).

A separate button downloads the full methodology as a standalone HTML page (`Methodologie_ICSM_Mali_2026.html`), with no run needed. It covers:
- the content of the note *ICSM Mali 2026 – panier de référence et outil de collecte*;
- coverage, cleaning, price aggregation, the food MEB by CWG zone, currency conversion and the MFS;
- limitations and points to validate with the CWG.

Its basket tables are read from the parameter workbook at download time, so they always match the calculation.

### 1.1 Suivi quotidien
Coverage and prices only; nothing is corrected. Sheets:
- **`Manques_a_combler`** (first sheet), one row per assessed cercle (the 40 of the CWG list, sheet `cercles_evalues` of the parameter workbook). It gives:
  - interviews and partner(s);
  - items still below the target of 4 prices, and how many prices are still to collect, e.g. "Tomates 2/4 ; Bananes 0/4";
  - "MEB calculable ?" from the prices already collected: oui / prudence / non, by the rules of section 2.2.

  Rows are sorted by urgency and coloured with a different hue per level:
  - red: no interview, or MEB not calculable;
  - orange: MEB "prudence";
  - yellow: below the 4-price target;
  - green: complete.

  Data cercles missing from the list are added at the end ("Dans la liste du CWG : non").
- **`Enqueteurs`**: one row per enumerator (`enum_id`, a pseudonymous code). It gives interviews per day, median interview length, short (< 15 min) and long interviews, items priced per interview, share of "ne sait pas" (-999), "autre" answers per interview, prices outside the plausible bounds, and refusals.
  - **Points to check**, listed per enumerator:
    - red: many very short interviews, or prices outside the bounds;
    - orange: many "ne sait pas", many "autre", more than 12 interviews a day, or frequent refusals.
  - **Minimum:** shares are judged only from 5 interviews.
  - **Thresholds:** `SEUILS_ENQUETEUR` in `scripts/parametres_mli.R`.
- **`Nombre_Prix`**: number of prices per item, for cercles (= markets), regions, Mali, then communes.
  - Red: no price.
  - Orange: 1–2 prices, not enough for the MEB (which needs 3, section 2.1).
  - Yellow: 3 prices, usable but below the ToR target of 4 prices per item and market. Teams keep visiting traders until each item reaches 4.
  - "n.c.": item not collected in that region (semolina outside the Kidal region).
- **`Prix_Median`**: median price per item, same layout, with a colour scale per item.
- **`Resume`, `Detail`, `Resume_Partenaire_Zone`**: interviews per partner and area.
- **`raw_data`**: the uploaded data, anonymised.

Before counting, duplicates are counted once, non-consent interviews are excluded, and `-999` ("ne sait pas") is blanked. A yellow box lists what was set aside.

### 1.2 Nettoyage des données (two passes)

**Pass 1 – "Pour suivi"** produces the review workbook:
1. **Exact duplicates** (same `_uuid`) stop the run: re-export from Kobo.
2. **Blanked automatically and logged:** "no information" free text (RAS…) and **`-999` = "ne sait pas"** in numeric questions (entered price, days, conversions) and in `<item>_price_item`.
3. **Flagged for review (tab `3_A_verifier`):** non-consent interviews (they are also removed automatically at pass 2), sentinel values (99, 999, 88, 888, -888), stock/restock days above 365, and the logical checks in `ressources/check_list_mli.xlsx`.
4. **Prices (tab `4_Verification_prix`):** statistical outliers on `<item>_price_item`, and prices outside each item's plausible bounds (`articles` sheet of `ressources/MLI_parametres_meb.xlsx`, replacing CAR's single 20,000 ceiling). Each flagged price is shown with every entered field of its item (price, unit, weight, tas, "other unit").
   - **Suggested corrections:** a grey column "Correction suggeree (a verifier)" proposes a likely fix.
     - **How:** a factor of 10, 100 or 1000 that brings the price back to between 0.67× and 1.5× the cercle median (or the CWG zone median when the cercle has fewer than 3 prices). For example "Zero(s) en trop ? Prix saisi / 10 = 555", or, on the unit-weight row, "x 10 = 250".
     - **Otherwise:** "Pas de correction evidente : verifier aupres de l'enqueteur".
     - **In `3_A_verifier`:** 99/999 → probable "ne sait pas"; no consent → delete.
     - **Never automatic:** the team still chooses the action and types the value.
5. **Near-duplicates, missing values and "autre" answers to recode (tab `5_Reponses_autres`).**
6. Tabs `6_Journal_additionnel` / `7_Journal_suppression` take corrections the automatic review did not flag.

**Pass 2 – "Finale"** produces the cleaned dataset:
- **Decisions:** applies the field team's decisions, from tabs 3–5 and the manual journals in tabs 6–7. The workbook must come from the same export, with a decision on every row (section 7).
- **Multiple-choice corrections:** when an answer to a multiple-choice question is corrected, its one-column-per-choice fields (`question/choice`, used by the analysis and the MFS) are reset from the new answer and logged. Before this fix only the main column changed.
- **Non-consent interviews** still present are removed and logged in `deletion_log`.
- **Price recomputation:** the **whole chain of Kobo calculate fields** leading to each `<item>_price_item` (`MLI_<item>_conversion_<unit>_nt` → `<item>_price_item`) is recomputed with the tool's own formulas (`scripts/evaluation_xlsform.R`, a vectorised XPath evaluator). Every recalculated value is logged.
- **EUR and USD columns** for each of the 28 items, placed right after the price and named by the HQ dictionary pattern:
  - `<item>_price_eur_xrate_official = round(<item>_price_item / EUR rate, 2)`;
  - `<item>_price_usd_xrate_official = round(<item>_price_item / USD rate, 2)`.
- **Rates** are recorded in `READ_ME`, and the analysis reuses them:
  - EUR is the fixed CFA peg, 655.957 XOF;
  - USD is the BCEAO reference rate, pre-filled with 601.41 XOF (1 Dec 2026), to update each cycle.
- **Personal data removed:** GPS, device, shop name, enumerator ID, Kobo submitter, notes and tags.
- **Also produced:** the REACH *Minimum Standards* checklist, auto-filled where the script can certify a check.

### 1.3 Analyse mensuelle

| Sheet | Content |
|---|---|
| READ_ME | Rebuilt by the analysis: context, general and specific objectives, research questions, collection, cleaning and analysis methods, limits (text from the ToR and the DAP, constants `READ_ME_*` in `scripts/parametres_mli.R`), then period, coverage, number of interviews, EUR/USD rates, partners, contacts and the index of every sheet in tab order. No warnings (they stay in the app) and no rate source |
| Données nettoyées | `clean_data` with choice labels; individual prices and EUR/USD columns hidden |
| **Coût médian du MEB alimentaire** | Food MEB by cercle (market) and for all markets (no region or CWG-zone rows; region costs stay in `meb_analysis`), per person and per household of 5, in XOF/EUR/USD. Column "Articles avec au moins 3 prix" (e.g. 11/13): red = not calculated (insufficient data), amber = to interpret with caution. The Note of each row lists the items on a fallback price, with their number of prices and source. Calculation rules under the table, with no reference to documents outside the workbook |
| MEB alimentaire par groupe | Same rows, cost by food group (XOF per person) |
| Evolution du MEB alimentaire | **Only when last month's analysis workbook is uploaded and accepted.** Change in cost per person, by cercle and for all markets |
| Prix médian par article | 28 items by cercle + national (median of cercle medians with at least 3 prices); national row also in EUR and USD. Cercle median from 3 prices; below that, the MEB's fallback price: pink = 1–2 prices · red text = no price · "n.c.": not collected in that region |
| Evolution des prix | **Only when last month's analysis workbook is uploaded.** Change of each item's median price, for the whole market set (table) and for each cercle (grid). Colours: red = rise > 10 %, orange = 5–10 %, blue = fall ≥ 5 %, grey = fallback price in either month (unreliable). Last month's prices and fallbacks are read from its "Prix médian par article" sheet (fallbacks = red text, read from the cell styles) |
| Score de Fonctionnalité | MFS by cercle + national, classification marked *provisoire* (published after two pilot cycles) |
| Analyse | Descriptive analysis of the whole questionnaire: a Total column and **one column per cercle**, sorted by region, header "Cercle (Région)"; first three columns frozen. Share of each answer (0–1) with N; for prices, the median of **all individual prices** (see section 2.3) |
| meb_composition | Food basket by CWG zone (items, quantities, price unit), with this month's price coverage; no source column |
| meb_analysis / mfs_analysis | HQ database format: admin2 = cercle, admin1, admin0. Bamako recoded to OCHA P-codes `ML20` / `ML2001`. MEB = food basket for a household of 5 (non-food and total columns empty for now) |

**Monthly synthesis page.** The analysis also writes `REACH_MLI_Synthese_ICSM_<Mois>-<Année>.html`, a one-page French summary to share internally, downloaded with a second button after the analysis. It is built by `scripts/synthese.R`, with inline SVG charts and no extra package.
- **Content:**
  - key figures: national food MEB per person and per household in XOF/EUR/USD, interviews kept and deleted, cercles covered out of 40, cercles with an MEB, national market functionality score (median of the cercles) with its class and the lowest cercle;
  - **draft text** (*projet de texte*), written by fixed rules in `syn_textes()` so the same data always give the same wording: up to six **key messages** under the key figures (MEB level and range, change since last month, price disparities, market functionality, access, supply or transport, stock-out risks, availability, customers), and a **"Lecture"** paragraph at the top of each section. Thresholds are in `SYN_SEUILS_TXT` (e.g. a cercle price at 1.5 times the all-markets median or more, a 5 % price change, 25 % of traders for a key message). The text adds no outside context (security, season, fuel): the team checks, completes and rewrites it before publication;
  - **price gaps between markets**: cercle medians (at least 3 prices) at 1.5 times the all-markets median or more, the items whose price varies most between cercles (interquartile range of the cercle/all-markets ratio), and food versus non-food dispersion;
  - **cercle map of the food MEB** on a **colour-intensity scale**: one dot per cercle at its chef-lieu, one blue hue, light = cheaper to dark = dearer, five classes (quintiles of the calculated cercles, rounded limits shown under the map, with a marker for the whole market set); hatched = assessed but not calculated; labels on the three dearest and three cheapest cercles. Beside it, the five dearest and five cheapest cercles; all cercles in a folding table;
  - the five biggest price rises and falls, only with a previous month;
  - cercles to watch;
  - **market functionality**, laid out like pages 2 to 4 of the REACH factsheet (December 2025):
    - the five dimensions and the classification rule; a cercle map coloured by class (same colours as the workbook, labels on the three lowest scores); cercles per class; the lowest scores with the dimensions below half their maximum;
    - a table of the 40 cercles by dimension, grouped by region, with the national median first and dimensions below half their maximum highlighted;
    - access: share of traders reporting physical access problems for customers (`mfs_ac1_…`) and customers' financial difficulties (`mfs_af2_…`), the reasons cited and the most affected cercles;
    - availability: the eight items most often reported as limited or unavailable, and the most marked item × cercle cases (at least 3 traders);
    - stock alerts: share of traders with less than half their usual stock (`MLI_cfa_stock_level_so`) and item × cercle pairs where the median of (days of stock − restocking days) is negative (at least 3 traders);
    - supply: restocking difficulties last month by product category, the reasons cited, cereals by cercle, and current transport difficulties (`MLI_road_transport_difficulty_sm`);
    - change in customers and vendors since last month (`MLI_customer_number_change_so`, `MLI_shop_number_change_so`).
    Shares are over the traders who answered ("ne sait pas" included), as in the "Analyse" sheet, so every figure can be found in the workbook; cercles are ranked only from 5 respondents. A block is left out without error if its question is missing (tool change);
  - a cleaning summary.
- **Every chart** has a hover tooltip and a table.
- **The maps** read `ressources/MLI_regions_svg.csv` (simplified OCHA region boundaries, drawn in light grey) and `ressources/MLI_cercles_svg.csv` (OCHA cercle chefs-lieux, COD-AB v03 of September 2025; same codes as the tool, Bamako = ML0000), both built once by `06.scripts/MLI_dashboard_carte_regions.R` (project folder, outside the dashboard).
- **An error in the page** gives a warning only; the workbook is always complete.

---

## 2. How the results are calculated

The methodology HTML is the reference for users; this section summarises the rules for maintainers.

### 2.1 Prices
- **Market = cercle** (one main market per cercle; `marketplace` is free text). CAR used the commune.
- **Cercle price** = median of the normalised prices (`<item>_price_item`, per standard unit) in the cercle.
- **Measured locally:** as in the CAR dashboard, an item counts as measured in a cercle from **3 prices** (`min_prix_marche` in the parameter workbook). The ToR ask teams to look for 4: that is the collection target shown in daily monitoring (`objectif_prix_marche`), not the analysis threshold.
- **Fallback price** for an item with 0–2 prices in a cercle. The first available of:
  1. the median of the cercle medians in the region, counting only cercles where the item has at least 3 prices;
  2. the same median for the CWG zone;
  3. the same median for the whole country.
  - CAR uses the national median directly. Mali keeps the region and zone steps because Kidal and the north price differently.
  - The Note column of the MEB sheet lists each item on a fallback price, with its number of prices and source.
- **Region and national medians** (the region and CWG-zone fallbacks, and the national row) = median of the cercle medians of cercles with at least 3 prices, so each market counts once whatever the number of vendors interviewed.

### 2.2 Food MEB
The CWG Mali MEB varies by **old region (9 CWG zones)**: only the reference cereal changes, plus the tuber in Sikasso. Each of the 20 regions of the tool is attached to its old region (`zones_cwg` sheet).
- **Basket:** quantities per person per month from *Panier minimal v2* (2,142 kcal/day, quantities as bought). Meat and fish follow a **60:40 split by value** (4:1 by weight): 7.25 kg beef and 1.81 kg smoked fish, the same everywhere, urban or rural.
- **Cercle cost** = Σ quantity × cercle price, with the cercle's zone basket; household = cost per person × 5 (MSNA 2026 median).
- **Items without 3 prices** take the fallback price (section 2.1). The item and its source are shown in the Note column.
- **Data sufficiency (CAR rule).** CAR calculates a food basket only if at least 6 of its 9 items are measured locally. Scaled to Mali's 13-item basket:
  - **9 or more** of the 13 items measured locally: the cercle's MEB is calculated;
  - **fewer than 9:** the cost is left empty and the Note says "données insuffisantes";
  - **9 or 10 items**, or more than 25 % of the value from fallback prices: the cost is shown "à interpréter avec prudence".
  - Thresholds: `min_articles_locaux`, `max_articles_prudence` and `seuil_part_prix_empruntes` in the parameter workbook.
- **No region or zone rows** in the MEB sheets (zones removed on 4 December 2026, regions on 5 December 2026, at the user's request): the zone only sets the cereal and tuber of the basket, and the region and zone serve as fallback prices. `calculate_meb_alimentaire()` still returns `regions` (same basket priced with the median of cercle medians of the region's cercles with at least 3 prices, same sufficiency rule), used only by `meb_analysis` (admin1 level of the HQ format), and `zones` (unused).
- **National:** the median of the **calculated** cercle costs, because the baskets differ by zone. The national note names the cercles left out.
- **Kidal:** semolina is collected in all four cercles of the Kidal region (tool v11.1), which is exactly the CWG Kidal zone.
- **Non-food basket:** **not computed yet**; it needs more analysis with the CWG. The parameter workbook already accepts non-food rows (`secteur` column).

### 2.3 Descriptive analysis ("Analyse" sheet)
`analysistools::create_analysis` on all questions except per-item unit/tas/conversion fields, for all markets and **by cercle** (`group_var = "admin2_label"`, as CAR uses its sous-préfecture), without weights (purposive sample). Columns are ordered by region (`group_order` / `group_labels` arguments added to `format_analysis_results()`); two cercles with the same name in different regions would share a column, and the analysis warns if that happens.
- Shares are computed over the vendors who answered.
- "Ne sait pas" / "préfère ne pas répondre" rows are hidden but stay in the denominator.
- **Prices in this sheet are the median of all individual prices** of the cercle or of all markets, a descriptive statistic. The official prices ("Prix médian par article", MEB) are the median of cercle medians (and, below 3 prices, a fallback price), so the two can differ.

### 2.4 Market Functionality Score
REACH standard method (IMPACT guidance v4, Nov 2023). The score is computed by cercle on consenting interviews.

| Pillar | Weight | Indicators |
|---|---|---|
| Accessibility | 25 | AC.1 physical access issues · AC.2 dangerous roads · AC.3 groups prevented from accessing the market · AC.4 security incidents |
| Availability | 30 | AV.1 most frequent availability answer per item |
| Affordability | 15 | AF.1 cercle price vs national price · AF.2 customers' financial difficulties · AF.3 ability to forecast prices |
| Resilience | 20 | RE.1 days of stock minus restocking days · RE.3 reliance on a single supplier (10 categories) · RE.4 restocking difficulties |
| Infrastructure | 10 | IN.1 hazardous buildings · IN.2 storage · IN.3 non-cash payment |

Mali adaptations:
- Availability and resilience maximums count only the items and categories asked in the cercle, so semolina does not penalise the other cercles.
- Shares are taken over respondents and compared with thresholds without rounding.
- In AV.1, "ne sait pas" and "préfère ne pas répondre" are dropped before taking the most frequent answer.
- AF.1 compares with the median of cercle medians.
- If the payment question (finance module, first cycle only) is absent, the infrastructure pillar is computed out of 7.

Each national pillar and the national total are separate medians over the cercles, so the pillars do not add up to the total. Thresholds, choice codes and the classification rules are in `Methodologie_MFS.md`.

---

## 3. Folder contents

```
03.MLI-JMMI-Dashboard/
  app.R                      Shiny app: UI, file checks at Lancer, run in an isolated temp folder, error diagnosis
  styles.css                 CAR style + timer and yellow warning box
  1_suivi_quotidien.R        daily monitoring
  2_nettoyage_final.R        cleaning, pass 1 and pass 2
  3_analyse_mensuelle.R      monthly analysis (4_analyse_complete.R before 4 Dec 2026)
  scripts/
    parametres_mli.R         ALL country constants: country, currency, default rates (BCEAO), admin levels, Kobo codes,
                             thresholds, file prefixes, timer estimates, guardrail helpers and thresholds
    evaluation_xlsform.R     vectorised XLSForm (XPath) evaluator: recomputes the calculate chain of each price
    meb_mli.R                food MEB by CWG zone (calculation)
    analyse_feuilles_meb.R   MEB sheets of the analysis workbook
    evolution_prix.R         "Evolution des prix" (with last month's workbook: prices and fallbacks read from its "Prix médian par article")
    synthese.R               monthly synthesis page (HTML, inline SVG charts, cercle maps, market functionality)
    suivi_qualite.R          daily monitoring: "Manques_a_combler" and "Enqueteurs" sheets
    mfs.R                    Market Functionality Score (choice codes declared at the top)
    methodology.R            downloadable HTML methodology (French)
    reparer_xlsx.R           removes Excel threaded comments that openxlsx2 cannot save
    0_configuration.R, fonctions_nettoyage.R, fonctions_analyse.R, format_results.R,
    fonctions_relabel.R, fonctions_verification_outil_kobo.R   (from CAR, adapted)
  ressources/
    MLI_parametres_meb.xlsx  items + price bounds, CWG zones (cereal/tuber by region), the 40 assessed cercles,
                             food basket quantities, parameters, CWG 2023 reference values, change log
    MLI_regions_svg.csv      simplified region boundaries (SVG paths) for the synthesis map
    MLI_cercles_svg.csv      cercle chefs-lieux (SVG coordinates) for the synthesis maps
    check_list_mli.xlsx      logical checks (CAR format)
    Checklist-Template_..._FRENCH.xlsx   REACH minimum standards template
  sample_input/              simulated export + Kobo tool
  sample_output/             workbooks produced by tests/test_pipeline_mli.R on the samples
  tests/
    test_pipeline_mli.R      end-to-end test of the 4 modes (exactly as the app runs them) + checks
    verifier_resultats.R     independent recalculation of the MEB, MFS, prices and descriptive analysis
    creer_echantillon_1000.R    builds sample_input/: simulates 1,000 interviews, then plants known errors
    planter_erreurs.R           plants the known errors and writes their list (erreurs_plantees.csv)
    erreurs_plantees.csv        the planted errors: where, what, the decision the team should take, the expected result
    simuler_classeur_rempli.R   fills the pass-1 workbook as the field team would (planted errors, "autre" recodes,
                                manual journal lines), and writes the results pass 2 must produce
  docs/
    TECHNICAL_REFERENCE.md   this manual
    GUIDE_UTILISATEUR_FR.md  user guide (French)
    Methodologie_MFS.md      MFS calculation reference (French)
    DUREES_EXECUTION.md      measured run times (French)
    img/                     screenshots used by the README
  README.md                  overview and quick start
  MLI_JMMI_Dashboard.Rproj, .gitignore
```

`ressources/MLI_parametres_meb.xlsx` was first built by `06.scripts/MLI_dashboard_parametres_meb.R` (project folder, outside the dashboard) from *JMMI I Mali I Panier minimal v2.xlsx*. Since then it is edited by hand when the CWG decides a change; note each change in its `journal` sheet.

---

## 4. Sample files

### `sample_input/`
- **`ICSM_2026_entretiens_simules_v11.xlsx`**: 1,000 **fictitious** interviews, plus 1 planted duplicate.
  - **Cercles:** 25 interviews in each of the 40 cercles of the CWG list (*CWG_LISTE_PRODUITS_Nov26*; Bamako is `ML0000` in the tool, `ML2001` in the CWG list).
  - **How it is built:** `tests/creer_echantillon_1000.R` runs `06.scripts/ICSM_2026_outil_tests_deploiement.R` in realistic mode, then `tests/planter_erreurs.R`.
  - **Collection as in the ToR (§217):** each item is priced by 5–7 traders per cercle (traders price 7 items on average). Semolina is priced only in the Kidal region.
  - **Planted shortfalls,** to exercise the MEB rules:
    - Kayes: tomatoes and bananas, 2 prices each;
    - Markala: cowpea and eggs, 2; onions, 1;
    - Fangasso: 6 basket items under 3 prices, no shallots;
    - Sikasso: potatoes, exactly 3 prices;
    - Tessalit: semolina, 2 prices.
  - **Prices:** around December 2025 medians, adjusted by CWG region.
  - **"Autre" answers:** rare, with plausible texts, about 1 in 8 of them "RAS" or similar.
  - **Planted errors (19 cases):** listed in `tests/erreurs_plantees.csv`.
    - prices ×10, ×100 and ÷10, and an onion unit weighed at a tenth of its weight;
    - a high but true price;
    - 999 days of stock; vendor ages of 99 and 95; 200 days of rice stock;
    - a duplicated interview;
    - corrections and deletions the team adds by hand in tabs 6 and 7.
- **`2026.12.03-MLI_JMMI_outil_Decembre.xlsx`**: the team's tool (v11 survey/choices, with semolina asked across the Kidal region).

### `sample_output/`
Produced by `Rscript tests/test_pipeline_mli.R`:
- the daily monitoring workbook;
- the pass-1 "à vérifier" workbook;
- the final dataset `REACH_MLI_Dataset_ICSM_Decembre-2026.xlsx`;
- the analysis `REACH_MLI_Analyse_ICSM_Decembre-2026.xlsx`;
- a second analysis (`…_test_evolution.xlsx`) with a made-up "Novembre" previous month: the first run's MEB sheet with costs divided by 1.05, so the evolution is +5.0 % everywhere. A previous month equal to the current one is refused, so the first run cannot be reused as is.

### Walkthrough with the samples
1. **Suivi quotidien:** upload the export and the tool.
2. **Nettoyage → Pour suivi:** same files. Fill in "Que faire ?" in tabs 3–5 of the downloaded workbook.
3. **Nettoyage → Finale:** same files + the filled workbook. Check the EUR/USD rates.
4. **Analyse mensuelle:** upload the Finale workbook; for the evolution sheet, also last month's **analysis** workbook.

---

## 5. Running, testing and deploying

### Requirements
R ≥ 4.3 with:
- shiny, shinyjs, shinythemes, htmltools, tidyverse, readxl, writexl, openxlsx, openxlsx2, labelled, srvyr;
- the IMPACT GitHub packages `cleaningtools`, `analysistools`, `presentresults`.

```r
# install.packages("devtools")
devtools::install_github("impact-initiatives/cleaningtools")
devtools::install_github("impact-initiatives/analysistools")
devtools::install_github("impact-initiatives/presentresults")
```

### Run locally
Open `MLI_JMMI_Dashboard.Rproj` and run `shiny::runApp()`.

### Test without the interface
```
Rscript tests/test_pipeline_mli.R                  # all modes + 80 checks (about 15 minutes on the 1,000-interview sample)
Rscript tests/test_pipeline_mli.R finale,analyse   # selected steps
Rscript tests/verifier_resultats.R                 # independent check of the sample_output workbooks (about 2 minutes)
Rscript tests/verifier_resultats.R <Dataset.xlsx> <Analyse.xlsx>   # same check on any month's workbooks
```
Set the environment variable `MLI_TEST_OUT` to write the test workbooks somewhere other than `sample_output/`.

### Run times
Measured on a laptop, 3 December 2026. The app shows the same figures as its estimate under **Lancer** (`DUREE_ETAPES` in `scripts/parametres_mli.R`).

| Mode | 1,000 interviews (`sample_input/`) | 3,000 interviews |
|---|---|---|
| Suivi quotidien | 17 s | 21 s |
| Pour suivi | 1 min 32 s | 1 min 49 s |
| Finale | 2 min 18 s | 2 min 57 s |
| Analyse mensuelle | 6 min 20 s – 6 min 45 s (955 interviews after cleaning) | 8 min 30 s (2,859 after cleaning) |

**With the realistic sample** (4 Dec 2026, traders pricing about 7 items each instead of 2): suivi 16–42 s, Pour suivi 1–2 min, Finale 1 min 40 s – 2 min 20 s.
- **Analysis:** 21 min before the speed-up (28 min for a second run with a previous month), **4 min 20 s after** (4 min 34 s with a previous month), with identical results.
- **The speed-up** (section 9) gives one survey design per question and shares the questions among 6 R processes. With fewer cores, or `PROCESSUS_ANALYSE <- 1`, the descriptive part takes about 10 minutes.
- **On shinyapps.io**, the gain depends on the cores of the instance; keep the browser tab open during the analysis.

Times vary a lot with the machine's load. Earlier on 4 December 2026, with the old sample, on the same laptop, one full test took 13 s, 26 s, 32 s and 5 min 5 s; a few hours later, the same analysis took 11–12 minutes. The analysis is mostly a fixed cost: the descriptive "Analyse" sheet (about 210 questions × all markets + 40 cercles since the evening of 4 December 2026; it was 17 regions before, about 5 minutes) depends more on the number of questions and cercles than on the number of interviews. By cercle, the analysis took 151–164 s on a quiet laptop and 443–457 s on a busy one (951 interviews, 6 processes), close to the by-region times. All measurements are in `DUREES_EXECUTION.md`.

### Deploy to shinyapps.io
**Parallel processes on the server:** the analysis splits its questions among up to 6 R processes (forks on Linux).
- **Memory:** each process adds roughly 100–200 MB. On a small shinyapps.io instance, if the analysis stops for lack of memory, set `PROCESSUS_ANALYSE` to 2 or 1 in `scripts/parametres_mli.R`; the results are the same.
- **Fallback:** if the server refuses extra processes, the analysis falls back to one process by itself.

**Not deployed.** The CAR `rsconnect/` folder was deliberately **not** copied: it would make `deployApp()` overwrite the live CAR app. When ready, and after confirmation, run:

```r
rsconnect::deployApp(appName = "mli_jmmi_dashboard", account = "impact-initiatives",
                     appFiles = setdiff(list.files(recursive = TRUE), list.files(c("sample_input", "sample_output", "tests", "docs"), recursive = TRUE, full.names = TRUE)))
```

---

## 6. Verification of the results

On 4 December 2026, the sample outputs were checked against a recalculation written from the documented method, without the pipeline's calculation functions (`tests/verifier_resultats.R`, 22/22 checks):

| Result | What was recomputed from `clean_data` and the parameter workbook | Outcome |
|---|---|---|
| Food MEB | Cost of the 40 cercles (sufficiency rule included) and national; regions in `meb_analysis`; household and EUR/USD values; `meb_analysis` | identical (largest difference 4×10⁻¹¹ XOF). 39 cercles calculated, Fangasso "données insuffisantes" (7/13), Markala "prudence" (10/13); 1 region not calculated (San, whose only cercle is Fangasso); national 52,257 XOF per person over 39 cercles |
| MEB Note column | Every item on a fallback price (fewer than 3 prices in the cercle) is listed with its source, and no other | identical (520 cercle × item lines: 508 cercle prices, 6 from the region, 6 from the zone) |
| Median prices | All 1,120 cercle × item cells of "Prix médian par article" (cercle median from 3 prices, fallback price below, "n.c." outside the collection regions) and the national row | identical |
| MFS | 5 pillars, total and classification of the 40 cercles, compared with `calculate_mfs()` and with the rounded sheets; national row; `mfs_analysis` | identical (differences below 10⁻¹⁴) |
| Descriptive analysis | 213 questions: every answer share (49,979 values) and every N, for all markets and the 40 cercles (one column each); the 1,111 price medians | identical |

The cleaning was tested with 19 **planted errors** (`tests/erreurs_plantees.csv`) and a review workbook filled as the field team would (`tests/simuler_classeur_rempli.R`):
- **Pass 1:** all 11 errors that must be caught were flagged: 6 prices (×10, ×100, ÷10, unit weight ÷10, a high true price, a price in an interview to reject), 999 days of stock, ages 99 and 95, 200 days of rice stock, and the duplicated interview.
  - The workbook had 140 price-review rows (30 interviews; the others are natural outliers of the simulation) and 317 "autre" answers, all realistic texts. The "RAS"-type texts had already been blanked automatically.
- **Pass 2:** every decision was applied and logged.
  - prices corrected back to their true value, with `<item>_price_item` and the EUR/USD columns recalculated;
  - a price blanked; a high price kept;
  - 50 interviews deleted: no consent, the rejected one, the duplicate, and 3 manual deletions, with the reasons in `deletion_log`;
  - 15 "autre" answers reassigned to an existing choice (main column and choice columns) and 6 rewritten;
  - the 4 manual corrections of `6_Journal_additionnel`: a price, a single choice, a blank, and a multiple choice.
- **Bug found:** the multiple-choice correction revealed that the per-choice columns were not updated (section 9). It is now fixed.

The check found two errors in the MFS code; both are fixed:
- **AV.1:** "ne sait pas" / "préfère ne pas répondre" were counted when taking the most frequent availability answer. When they were the most frequent answer, the item silently dropped out of the score. This happened for 30 of 1,078 cercle × item pairs and changed the availability pillar in 17 of 40 cercles, by up to 0.8 point.
- **Rounding:** shares were rounded to 0.1 % before the thresholds, so 4.96 % fell into the 5 % band. This had no effect on the sample.

On the simulated data, every cercle comes out as "Problèmes graves" (30) or "Mauvaise fonctionnalité" (10). This is expected: the answers are random, for example 65 % of vendors report a security incident. The scores only show that the mechanics work.

---

## 7. Guardrails
A test agent ran 85 misuse scenarios against the dashboard on 3 December 2026 (wrong files, edited exports, half-filled review workbooks, absurd exchange rates, wrong previous month…). 41 gave a silently wrong result or a crash; the checks below were added in response. They have two levels:
- **Block:** the run stops and the red box shows *what is wrong* and *what to do*. Code: `arret_garde_fou()` in `scripts/parametres_mli.R`, shown by `diagnose_error()` in `app.R`.
- **Warn:** the run finishes. The warning appears in a yellow box under "Succès" and in the step's log; it is no longer written to the workbook's READ_ME (user request, 4 December 2026). Code: `avertir()` in `scripts/parametres_mli.R`.

| Where | Blocks | Warns |
|---|---|---|
| App, at **Lancer** | file in the wrong box, recognised by its sheets (raw export, tool, review workbook, cleaned dataset, analysis, daily output); CSV, `.xls`, unreadable or empty file; EUR ≠ 655.957, EUR/USD swapped, USD outside 400–900; previous month typed but no file | USD outside 520–700; previous review uploaded but its checkbox unticked |
| App, other | — | result and download button cleared when the mode or a file changes; upload limit 100 MB; R messages forced to English so the error patterns also match on a Spanish or French PC |
| Raw export (all modes) | wrong file; 0 interviews; group names in headers; missing `_uuid` / `date` / `consent` / `admin1-3`; tool or data from another country; "." separator for multiple choices; empty date column | — |
| Raw export: cleaning blocks, daily monitoring warns | admin codes unknown to the tool; text in numeric columns ("1 500"); dates more than 31 days in the future or older than last year; more than 5 % of interviews outside the main month | price columns that differ between export and tool (old tool version) |
| Daily monitoring | no interview with consent | duplicates (counted once); non-consent interviews (excluded) |
| Finale | review workbook missing a sheet; export not the one used for "Pour suivi" (uuids in either direction); rows without a decision; "Corriger" with no value; thousands separator in a correction ("1.500"); 0 interviews left; price ≤ 0 or 10× outside the item bounds after cleaning | non-consent interviews removed (logged in `deletion_log`); prices outside the usual bounds |
| Analysis | — | dates from several months (if the dataset was edited by hand); rates missing or doubtful in READ_ME; a cercle's food MEB above 3× or below ⅓ of the median cercle; cercle with no MEB; previous-month workbook unusable, of the same or a later month (no comparison and no Evolution sheets), different from the typed name, or more than one month earlier |

Thresholds are constants in the guardrail section of `scripts/parametres_mli.R`: `TAUX_USD_LIMITES`, `TAUX_USD_PLAUSIBLE`, `FACTEUR_PRIX_IMPOSSIBLE`, `PART_MAX_HORS_MOIS`, `JOURS_FUTUR_MAX`, `FACTEUR_ECART_MEB`.

**Not covered:**
- cercles expected but absent from the data are now **warned** (daily monitoring, Finale, analysis), from the `cercles_evalues` sheet (the 40 cercles of `CWG_LISTE_PRODUITS_Nov26.docx`); data cercles missing from that list are warned too. A missing cercle never blocks the run;
- the review workbook's dropdown options and column headers stay unaccented ("Corriger la reponse"), because pass 2 reads them back by exact text. The workbook's labels are the reference.

---

## 8. Maintenance: every new round
1. **USD rate:** update `DEFAULT_USD_XRATE` and `XRATE_DATE` in `scripts/parametres_mli.R` with the BCEAO reference rate of the collection period. Users can also overwrite it in the app.
2. **Kobo tool changes:**
   - item renamed or added: update the `articles` sheet (and `composantes` for a food item) of `ressources/MLI_parametres_meb.xlsx`;
   - choice code renamed: update `scripts/mfs.R`, section *CHOICE CODES*. The analysis log lists any MFS code missing from the tool; a missing code would silently score 0.
3. **CWG decisions:** quantities, zones, cereal by cercle (sheet `zones_cwg_admin2`) or the non-food basket go in `MLI_parametres_meb.xlsx`. Log each change in its `journal` sheet. If the cercles assessed change, update the sheet `cercles_evalues` (code admin2 of the tool, Bamako = ML0000).
4. **Price bounds:** tighten `prix_min` / `prix_max` after the first cycle.
5. **MEB sufficiency thresholds** (`parametres` sheet): `min_prix_marche` (3), `min_articles_locaux` (9), `max_articles_prudence` (10), `seuil_part_prix_empruntes` (0.25), and `objectif_prix_marche` (4, collection target). For an item that is genuinely scarce (CAR did this for beef), add an optional `min_prix` column to the `articles` sheet with its own threshold.
6. **Logical checks:** add rows to `ressources/check_list_mli.xlsx`.
7. **After any change to the code, the tool or the parameters:** run `tests/test_pipeline_mli.R`, then `tests/verifier_resultats.R`. Also run the verification on the first real month's workbooks. After a tool change, rebuild the sample with `tests/creer_echantillon_1000.R`, which re-simulates and re-plants the errors.
8. **Timer estimates:** if runs on the server are consistently slower or faster than the estimate under **Lancer**, change `FACTEUR_DUREE_SERVEUR` (e.g. `1.5`) rather than the per-step values in `DUREE_ETAPES`.
9. **Guardrail thresholds:** if the USD rate moves durably outside 520–700 XOF, update `TAUX_USD_PLAUSIBLE` (and `TAUX_USD_LIMITES` if needed).

---

## 9. Changes from the CAR dashboard

### Method
| Topic | CAR | Mali |
|---|---|---|
| Admin levels, market | Préfecture / Sous-préfecture / Commune; market = commune | Région / Cercle / Commune; **market = cercle** |
| Currency, rates | XAF; EUR 655.95, USD 584.28 | XOF; EUR 655.957 (peg), USD 601.41 (BCEAO, 1 Dec 2026) |
| EUR/USD columns | from EUR calculate fields of the tool; two naming patterns | generated for all 28 items: `<item>_price_eur_xrate_official` / `<item>_price_usd_xrate_official` |
| Price recomputation | translator for `${}`, `div`, `=`, `if` only | full XPath subset (`selected`, `and/or`, nested `if`, `''`…) over the whole calculate chain |
| "Ne sait pas" | -999 flagged for manual review | -999 blanked automatically and logged |
| Price bounds | 20,000 XAF for every item | per-item bounds (parameter workbook) |
| Basket | PMAS: one national basket (GTTM 2018), costed per commune | **food MEB by CWG zone** (cereal/tuber by zone), costed per cercle; cercle and national rows (no region or zone rows; regions only in `meb_analysis`); non-food pending |
| Data sufficiency | item local from 3 prices (beef: 1); otherwise national median of market medians; food basket if ≥ 6/9 items local, total if ≥ 12/17 | same rule: item local from 3 prices (per-item override possible, none set); fallback region → CWG zone → national; food MEB if ≥ 9/13 items local, "prudence" at 9–10 or > 25 % fallback value; collection target 4 (ToR) kept in daily monitoring |
| MFS codes | CAR codes, 4 supplier categories | Mali codes (`nsp`, `nspr`, `largement_disponible`…), AC.3 as multiple choice, 10 supplier categories, code check in the log |
| MFS maximums | 3 × all items / all categories, in every market | 3 × items / categories asked in the cercle |
| MFS shares | `sum()/n()`, rounded to 0.1 %: one missing answer made the market "Données insuffisantes" | over respondents, not rounded |
| MFS AV.1 | "don't know" counted in the most frequent answer | dropped first |
| MFS AF.1 | compared with the median of all individual prices | compared with the median of cercle medians, as in every other sheet |
| MFS sample | all interviews | consenting interviews only |
| Descriptive analysis | every select question | per-item unit/tas/conversion questions excluded; readable labels for prices |
| Methodology | CAR HTML (PMAS + MFS) | Mali HTML: note *panier et outil* + analysis method |

### Bugs fixed in the inherited code
| Bug | Effect | Fix |
|---|---|---|
| MFS IN.3 selected no column (`ends_with('_payment_modality_sm.')`) | IN.3 always 0 | `contains('_payment_modality_sm.')`; pillar out of 7 if the question is absent |
| `wb_freeze_pane(firstActiveRow = …)` (camelCase) | silently ignored by openxlsx2: no header was ever frozen | `first_active_row` / `first_active_col` |
| Workbooks saved with several tabs selected | an edit in one sheet was copied to the others | READ_ME is the only selected tab |
| Missing `_uuid` rebuilt with `coalesce(end, today)` | `today` is a function, not a date | `_uuid` required, with a clear message |
| Kobo tool with Excel threaded comments | analysis workbook could not be opened by Excel | `scripts/reparer_xlsx.R` strips them after saving (classic notes kept) |
| Loading GIF shown by the server | never appeared (server messages arrive when the run ends) | estimate under **Lancer** + browser-side timer |
| Correction of a multiple-choice answer (review tabs or `6_Journal_additionnel`) | only the main column changed; the `question/choice` columns read by the analysis and the MFS kept the old answer | choice columns reset from the new answer and logged; unknown codes stop the run with a clear message |

### Usability, speed and output
| Topic | CAR | Mali |
|---|---|---|
| Speed | `relabel_choices()` scanned the whole choices sheet per cell (> 10 min on 3,000 interviews); `create_analysis()` copied about 1,060 columns per question × group | one lookup per question (2 s); **one survey design per question**, holding only that question's columns (`create_analysis()` was copying 699 columns for every region of every question: 90 % of the run); questions shared among up to 6 R processes (`PROCESSUS_ANALYSE`); label row of `clean_data` read from the loaded workbook (31 s → 3 s). The analysis went from 25 min to about 5 min on the realistic sample, and every sheet is identical cell for cell |
| Robustness | — | guardrails (section 7); export with labels instead of XML values refused; non-numeric corrections refused with the list of rows; a source field missing from the export keeps Kobo's price (warning); "Supprimer toute l'enquête" on a price row honoured; `label::French (fr)` accepted |
| HQ sheets | joined on labels; grey shades by level | joined on codes; one hue per level; EUR/USD to 2 decimals |
| Daily monitoring | communes grouped by name only | grouped with region and cercle; cercles first; colour legend; "n.c." |
| Output style | months without accents, year as text, cut-off headers and notes | accented months (file names stay unaccented), year as a number, row heights fitted to the text, French number formats |

---

## 10. Known limitations
- **Simulated sample:** prices and answers are random draws; the MEB values and MFS scores in `sample_output/` only demonstrate the mechanics. The collection follows the ToR (4+ prices per item and cercle) except for the planted shortfalls; a real cycle will have more gaps, which daily monitoring is there to catch.
- **ToR §603 vs the CAR rule:** the ToR say that with fewer than 4 prices "la médiane est calculée avec les prix disponibles et signalée". The dashboard now follows the CAR rule instead: a cercle median counts from 3 prices, and below that a fallback price is used. Align the ToR / methodology note with this rule when they are next revised.
- **Parameters still provisional:** price bounds, the fish quantity (implied 4:1 weight ratio until real smoked-fish prices are collected), and the non-food basket (not computed). On the sample, the national food MEB (52,257 XOF per person) is close to 4× the CWG 2023 value (13,225 XOF), because of the basket's composition: beef alone is close to 40 % of the cost. It must not be published as an MEB before CWG validation.
- **Two kinds of price medians:** the "Analyse" sheet gives the median of all individual prices, while the price and MEB sheets use the median of cercle medians (section 2.3).
- **National MFS row:** pillars and total are separate medians over the cercles, so they do not add up.
- **Run time:** the monthly analysis is the longest step: 3–8 minutes on a laptop with 6 processes depending on its load, mostly the descriptive "Analyse" sheet (one column per cercle), and roughly three times longer on a single process. Update the timer estimate (`DUREE_ETAPES`, `FACTEUR_DUREE_SERVEUR`) after the first real month on the server. On shinyapps.io, keep the browser tab open during the run.
- **Workbook size:** "Données nettoyées" is written as text cells; the analysis workbook is about 7 MB for 1,000 interviews and 20 MB for 3,000 (same as CAR).
- **Unanswered follow-up questions** (e.g. "which country?", N = 0) appear in the "Analyse" sheet as a heading with no figures.
