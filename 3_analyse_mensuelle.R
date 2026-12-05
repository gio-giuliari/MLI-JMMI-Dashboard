################################################################################
# ICSM MALI (adapte du tableau de bord JMMI RCA) - 4. ANALYSE MENSUELLE COMPLETE (descriptive + MEB alimentaire par zone du CWG + Score de Fonctionnalite)
################################################################################
# ENTREE      : Sys.getenv("clean_data_file") - le classeur final produit par le nettoyage JMMI (memes
#               feuilles que build_final_workbook() : CHECKLIST_Data_Cleaning, survey, choices, raw_data,
#               clean_data, cleaning_log, deletion_log, variable_tracker, ...) ; Sys.getenv("kobo_tool_file")
#               - l'outil kobo correspondant (feuilles "survey"/"choices") ; Sys.getenv("eur_xrate") et
#               Sys.getenv("usd_xrate") (taux XAF/EUR et XAF/USD saisis dans le tableau de bord). L'annee
#               et le mois du cycle NE SONT PAS des parametres d'entree : ils
#               sont detectes automatiquement depuis la colonne "date" de clean_data (voir
#               get_assessment_period_from_data() dans scripts/fonctions_analyse.R). Optionnels :
#               Sys.getenv("analyse_previous_clean_data_file") + Sys.getenv("analyse_mois_precedent")
#               (pour la feuille "Evolution des paniers du PMAS" - laissee vide si absents).
#               ATTENTION : malgre son nom (conserve pour compatibilite avec les variables d'env
#               existantes), "analyse_previous_clean_data_file" attend un classeur d'ANALYSE JMMI du
#               mois precedent (sortie de ce meme script - lu via sa feuille "Coût médian du PMAS"),
#               PAS un classeur "Finale" de nettoyage/clean_data - voir read_prev_pmas() plus bas.
# SORTIE      : Sys.getenv("output_dir")/REACH_CAR_Analyse_JMMI_<Mois>-<Annee>.xlsx - reprend toutes les
#               feuilles du classeur de nettoyage importe et y ajoute : Données nettoyées, Coût médian du
#               PMAS, Evolution des paniers du PMAS, Prix médian par article, Score de Fonctionnalité,
#               Analyse.
# DESCRIPTION : copie autonome pour rca_jmmi_dashboard (voir en-tete de app.R) de rca_jmmi_analysis/
#               1_analyse_complete.R - meme logique, adaptee aux variables d'environnement du tableau de
#               bord (au lieu des chemins fixes "input/"/"output/" du projet autonome). La liste
#               d'analyse (LOA) utilisee pour la feuille "Analyse" est generee automatiquement depuis
#               l'outil kobo importe (scripts/fonctions_analyse.R::build_loa()), pas depuis un fichier
#               DAP maintenu a la main.
# CONTEXTE    : source d'origine dans rca_jmmi_analysis/1_analyse_complete.R, a recopier ici si elle
#               evolue (voir note d'en-tete de app.R - ce dossier est une copie autonome).
################################################################################

library(tidyverse)
library(readxl)
library(writexl)
library(openxlsx)
library(openxlsx2)
library(analysistools)
library(presentresults)
library(srvyr)

options(scipen = 999)
options(dplyr.summarise.inform = FALSE)

source("scripts/parametres_mli.R", local = TRUE)   # pays, devise, prefixes, seuils
source("scripts/fonctions_analyse.R", local = TRUE)
source("scripts/meb_mli.R", local = TRUE)          # panier alimentaire du MEB par zone du CWG
source("scripts/mfs.R", local = TRUE)
source("scripts/format_results.R", local = TRUE)
# relabel_choices()/relabel_multiple_choice_subcolumn_labels() - re-etiquetage automatique des codes de
# choix dans "Données nettoyées" (voir plus bas) - demande utilisateur explicite : "the etiquetage de
# choix does not deserve a step, it needs to be automatically included in the analysis calculations"
# (etait auparavant une etape separee du tableau de bord - voir app.R, mode retire).
source("scripts/fonctions_relabel.R", local = TRUE)

################################################################################
# PARAMETRES (variables d'environnement - voir run_analyse_pipeline() dans app.R)
################################################################################
INPUT_PATH <- Sys.getenv("clean_data_file")
KOBO_TOOL_FILE <- Sys.getenv("kobo_tool_file")
EUR_XRATE <- as.numeric(Sys.getenv("eur_xrate"))
USD_XRATE <- as.numeric(Sys.getenv("usd_xrate"))
PREVIOUS_INPUT_PATH <- Sys.getenv("analyse_previous_clean_data_file")   # "" si non fourni
PREVIOUS_MOIS <- Sys.getenv("analyse_mois_precedent")

if (!nzchar(INPUT_PATH) || !file.exists(INPUT_PATH)) {
  stop("Classeur d'entree introuvable : le classeur final nettoye n'a pas ete correctement importe.")
}
if (!nzchar(KOBO_TOOL_FILE) || !file.exists(KOBO_TOOL_FILE)) {
  stop("Outil kobo introuvable : l'outil kobo n'a pas ete correctement importe.")
}
# taux de change : ceux du nettoyage "Finale", relus dans la feuille READ_ME du classeur importe (voir
# read_xrates_from_readme()), pour que le PMAS en EUR/USD utilise exactement les memes taux que les prix
# EUR/USD de clean_data. Sys.getenv("eur_xrate")/("usd_xrate") (valeurs par defaut du tableau de bord)
# ne servent plus que de repli, pour un classeur nettoye avant l'ajout de ces lignes - signale au journal.
xrates_nettoyage <- read_xrates_from_readme(INPUT_PATH)
if (!is.na(xrates_nettoyage[["eur"]])) EUR_XRATE <- xrates_nettoyage[["eur"]]
if (!is.na(xrates_nettoyage[["usd"]])) USD_XRATE <- xrates_nettoyage[["usd"]]
cat("\n--> Taux de change utilises : 1 EUR = ", EUR_XRATE, " XOF, 1 USD = ", USD_XRATE, " XOF",
    if (all(!is.na(xrates_nettoyage))) " (repris du classeur nettoye)\n" else
      " (ATTENTION : taux absent(s) du classeur nettoye - valeur(s) par defaut du tableau de bord utilisee(s))\n",
    sep = "")
if (is.na(EUR_XRATE)) stop("Taux de change XOF/EUR invalide.")
if (is.na(USD_XRATE)) stop("Taux de change XOF/USD invalide.")
# garde-fous : taux absents du classeur, ou taux douteux saisis a la Finale (l'analyse ne les modifie pas)
if (any(is.na(xrates_nettoyage))) {
  avertir("Taux de change absents du READ_ME du classeur nettoyé : taux par défaut du tableau de bord utilisés (", EUR_XRATE, " et ", USD_XRATE, " XOF pour 1 EUR et 1 USD).")
}
ct_analyse <- controler_taux(EUR_XRATE, USD_XRATE)
if (!is.null(ct_analyse$bloque) || !is.null(ct_analyse$avert)) {
  avertir(c(ct_analyse$bloque, ct_analyse$avert)[1], " Les montants en EUR et en USD en dépendent : refaites l'étape « Finale » avec le bon taux si besoin.")
}

################################################################################
# CHARGEMENT DE L'OUTIL KOBO
################################################################################
cat("\n- CHARGEMENT de l'outil kobo ...\n")
kobo_survey <- read_excel(KOBO_TOOL_FILE, sheet = "survey", col_types = "text") %>%
  rename_with(tolower) %>%
  filter(!is.na(name)) %>%
  # outil Mali : colonne de libelle "label" (outil RCA : "label::french", nom attendu par tout le pipeline)
  ajouter_colonne_libelle_fr() %>% select(-any_of("label")) %>%   # voir scripts/parametres_mli.R
  mutate(q_type = as.character(lapply(type, function(x) str_split(x, " ")[[1]][1])),
        list_name = as.character(lapply(type, function(x) str_split(x, " ")[[1]][2])))

kobo_choices <- read_excel(KOBO_TOOL_FILE, sheet = "choices", col_types = "text") %>%
  rename_with(tolower) %>%
  standardise_choices_label() %>%  # "label" ou "label::french" (voir scripts/fonctions_analyse.R)
  filter(!is.na(list_name)) %>%
  select(list_name, name, label) %>%
  distinct()
cat("..OK (", nrow(kobo_survey), " questions, ", nrow(kobo_choices), " choix)\n", sep = "")

################################################################################
# LECTURE DU CLASSEUR DE NETTOYAGE (base du classeur final - conserve sa mise en forme d'origine)
################################################################################
cat("\n- LECTURE du classeur de nettoyage :", INPUT_PATH, "...\n")
wb_final <- wb_load(INPUT_PATH)
cleaning_sheet_names <- wb_get_sheet_names(wb_final)
cat("  feuilles trouvees :", paste(cleaning_sheet_names, collapse = ", "), "\n")

# garde-fou : le classeur importe doit etre la sortie "Finale" du NETTOYAGE, pas un classeur d'ANALYSE
# deja produit (par erreur de reimport, ex. l'utilisateur reimporte le fichier telecharge la fois
# precedente). Sans ce controle, wb_add_worksheet() ci-dessous ne detecte PAS le nom de feuille deja
# present (aucune erreur a ce stade) et les wb_merge_cells() suivants finissent par entrer en collision
# avec les fusions DEJA presentes dans l'ancienne feuille de meme nom, avec un message cryptique
# ("Merge intersects with existing merged cells") qui ne dit rien sur la vraie cause - repere/reproduit
# en importatant un classeur d'analyse deja produit comme classeur "Finale".
ANALYSIS_SHEET_NAMES <- c("Coût médian du MEB alimentaire", "MEB alimentaire par groupe", "Détail du MEB alimentaire", "Evolution du MEB alimentaire",
                          "Prix médian par article", "Score de Fonctionnalité", "Checklist_Data_Analysis",
                          "meb_composition", "Données nettoyées", "meb_analysis", "mfs_analysis")
already_analysed_sheets <- intersect(ANALYSIS_SHEET_NAMES, cleaning_sheet_names)
if (length(already_analysed_sheets) > 0) {
  stop("Le classeur importé contient déjà des feuilles d'analyse (", paste(already_analysed_sheets, collapse = ", "),
      ") : il s'agit probablement d'un classeur d'ANALYSE déjà produit, pas du classeur \"Finale\" issu du ",
      "nettoyage. Réimportez le classeur produit par l'étape \"Finale\" du nettoyage (pas un fichier déjà ",
      "téléchargé depuis cette étape \"Analyse\").")
}

# raw_data n'est pas utilise par l'analyse (seulement compte pour le journal) : nombre de lignes lu dans le classeur deja
# charge (wb_final), sans relire toute la feuille (environ 10 s pour 1 000 entretiens)
n_raw_data <- tryCatch(nrow(wb_to_df(wb_final, sheet = "raw_data", cols = 1)), error = function(e) NA_integer_)
clean_data <- read_excel(INPUT_PATH, sheet = "clean_data", skip = 1, col_types = "text")
cat("  raw_data :", n_raw_data, "lignes | clean_data :", nrow(clean_data), "lignes\n")
if ("admin2_code" %in% names(clean_data)) controler_cercles_attendus(clean_data$admin2_code, "dans le jeu de données nettoyé")

# annee/mois du cycle detectes automatiquement depuis les donnees (voir get_assessment_period_from_data()
# dans scripts/fonctions_analyse.R) plutot que demandes a l'utilisateur - cette information est deja
# presente dans le classeur importe (nom de fichier ET feuille README).
# garde-fous : dates futures ou de plusieurs mois -> avertissement (le nettoyage les a deja bloquees ;
# ici seulement si le classeur a ete modifie a la main ou nettoye avant les garde-fous)
controler_periode(clean_data$date, if ("uuid" %in% names(clean_data)) clean_data$uuid else NULL, bloquer = FALSE)
period <- get_assessment_period_from_data(clean_data, date_col = "date")
MOIS <- period$assessment_month_label
ANNEE <- period$assessment_year
# MOIS (sans accents) : nom du fichier et cles internes ; MOIS_AFFICHE (« Décembre ») : cellules et en-tetes
MOIS_AFFICHE <- mois_affiche(MOIS)
ANNEE_NUM <- suppressWarnings(as.integer(ANNEE))   # colonne « Année » en nombre (et non en texte)
cat("  periode detectee automatiquement :", MOIS, ANNEE, "\n")

################################################################################
# "DONNEES NETTOYEES" -- copie de la feuille "clean_data" du classeur de nettoyage importe (meme mise en
# forme, memes colonnes, meme ordre - demande utilisateur : "just copy the clean_data sheet in all its
# formatting, dont change it"), avec (1) les colonnes de prix individuels/taux de change masquees (deja
# affichees ailleurs - "Prix médian par article" pour les prix, taux de change non pertinents pour une
# lecture generale des donnees) et (2) les CODES des questions a choix (select_one/select_multiple)
# remplaces par leur LIBELLE lisible - demande utilisateur explicite : "the etiquetage de choix does not
# deserve a step, it needs to be automatically included in the analysis calculations ... include this
# step in the analysis script" (etait auparavant une etape manuelle separee du tableau de bord -
# "Étiquetage des choix" / 3_relabel_choices.R -, desormais retiree, voir app.R). Seules les VALEURS sont
# modifiees (jamais les noms de colonnes/variables, ni clean_data/raw_data qui restent au format
# technique brut necessaire aux calculs de ce script et a la tracabilite) - voir
# scripts/fonctions_relabel.R (fonctions generiques, deja utilisees et testees pour ce meme usage).
################################################################################
cat("\n- COPIE de la feuille \"clean_data\" (Données nettoyées) ...\n")
wb_final <- wb_clone_worksheet(wb_final, old = "clean_data", new = "Données nettoyées", from = wb_final)

cat("  ..re-etiquetage automatique des codes de choix ...\n")
# ligne des libelles (ligne 1 de clean_data) lue dans le classeur deja charge, sans relire toute la feuille
label_row_clean_data <- wb_to_df(wb_final, sheet = "clean_data", rows = 1, cols = seq_len(ncol(clean_data)), col_names = FALSE)
label_row_clean_data <- as.character(unlist(label_row_clean_data[1, ], use.names = FALSE))
relabelled_nettoyees <- relabel_choices(clean_data, kobo_survey, kobo_choices, verbose = FALSE)
new_label_row_nettoyees <- relabel_multiple_choice_subcolumn_labels(
  colnames(clean_data), label_row_clean_data, kobo_survey, kobo_choices
)
# na = "" : de nombreuses cellules de clean_data sont vides par conception (questions non applicables/
# sautees selon la logique de l'outil kobo - "relevant") - sans ce parametre, wb_add_data() les affiche
# comme une erreur Excel "#N/A" litterale plutot que des cellules vides (comportement par defaut, constate
# empiriquement plus tot dans cette session), ce qui rend "Données nettoyées" illisible - demande
# utilisateur explicite suite a ce constat.
wb_final <- wb_add_data(wb_final, "Données nettoyées", t(new_label_row_nettoyees), start_row = 1, col_names = FALSE, na = "")
wb_final <- wb_add_data(wb_final, "Données nettoyées", relabelled_nettoyees, start_row = 2, col_names = TRUE, na = "")

# colonnes masquees (PAS supprimees - openxlsx2 ne permet pas de decaler des colonnes sans risquer de
# corrompre fusions/styles/formules de la feuille clonee) : prix individuels par article
# (*_price_item), taux de change EUR (*_eur_xrate_official) et USD (*_usd_xrate_official). Les noms de
# colonnes technique proviennent de la ligne 2 du classeur ("clean_data" a ete lu avec skip = 1 - voir
# plus haut), qui correspond donc 1:1 aux colonnes reelles de la feuille (meme ordre, aucune colonne
# ajoutee/retiree par read_excel()).
hide_cols_nettoyees <- which(grepl("_price_item|_eur_xrate|usd_xrate", colnames(clean_data)))
if (length(hide_cols_nettoyees) > 0) {
  wb_final <- wb_set_col_widths(wb_final, "Données nettoyées", cols = hide_cols_nettoyees, hidden = TRUE)
}
cat("  ..OK (", nrow(clean_data), " lignes, ", ncol(clean_data), " colonnes, ", length(hide_cols_nettoyees),
   " colonnes masquees)\n", sep = "")

################################################################################
# MEB ALIMENTAIRE PAR ZONE DU CWG (Mali) : "Coût médian du MEB alimentaire", "MEB alimentaire par groupe",
# "Evolution du MEB alimentaire" (avec le mois precedent seulement) - remplace les feuilles PMAS de la RCA.
# Voir scripts/analyse_feuilles_meb.R (feuilles) et scripts/meb_mli.R (calcul).
################################################################################
source("scripts/analyse_feuilles_meb.R", local = TRUE)

# --- Prix median par article ---
# libelles alignes sur le classeur de reference REACH_CAR_JMMI_Dataset_Analyse_Juin_Juillet_2026 (ex.
# "Seau en plastique" et non "Seau") - "Tomates" present dans ce classeur de reference n'existe plus
# comme variable dans l'outil kobo actuel (RCA_JMMI_2026-08_TOOL.xlsx), donc pas repris ici : voir le
# filtre item_var %in% colnames(clean_data) ci-dessous, qui retire deja automatiquement tout article
# absent de l'outil du mois courant.
# Mali : les 28 articles de l'outil, dans l'ordre et avec les libelles et categories de la feuille « articles »
# du fichier de parametres (ressources/MLI_parametres_meb.xlsx).
PRICE_ITEM_CATALOG <- tibble(item_var = meb_params$articles$variable, label_fr = meb_params$articles$libelle,
                             categorie = meb_params$articles$categorie_libelle)
# pour chaque article, prefere la variable "_price_unit_item" (prix ramene a une unite/quantite
# standardisee, ex. maize_350g_price_unit_item - la meme utilisee pour le calcul du PMAS, voir
# MEB_FOOD_WEIGHTS etc. dans scripts/fonctions_analyse.R) quand elle existe dans l'outil kobo ; sinon
# retombe sur la variable "_price_item" brute (prix pour la quantite telle que rapportee, non
# standardisee).
resolve_price_unit_item <- function(plain_var, cols) {
  base <- sub("_price_item$", "", plain_var)
  candidates <- grep(paste0("^", base, "_.*_price_unit_item$"), cols, value = TRUE)
  if (length(candidates) >= 1) candidates[1] else plain_var
}
PRICE_ITEM_CATALOG$item_var <- vapply(PRICE_ITEM_CATALOG$item_var, resolve_price_unit_item,
                                      character(1), cols = colnames(clean_data))
# ne garde que les articles reellement presents dans ce round (l'outil kobo peut ajouter/retirer des
# articles d'un mois a l'autre)
PRICE_ITEM_CATALOG <- PRICE_ITEM_CATALOG %>% filter(item_var %in% colnames(clean_data))
cat("  (", nrow(PRICE_ITEM_CATALOG), " articles de prix disponibles ce mois-ci)\n", sep = "")

# suffisance des donnees par article/commune (meme convention que le classeur de reference, voir sa
# legende "Moins de 3 cotations rapportées" / "Aucune cotation rapportée") : le prix median LOCAL n'est
# affiche que si au moins PRIX_ITEM_MIN_OBS prix ont ete collectes pour cet article dans cette commune ;
# sinon la mediane NATIONALE BRUTE (tous prix individuels confondus) est affichee a la place, avec un
# marquage visuel applique plus bas (fond rose = 1 ou 2 prix locaux, police rouge sans fond = aucun prix
# local). Cette mediane BRUTE (national_median_item) sert UNIQUEMENT de secours pour les communes trop
# peu couvertes - PAS la reference nationale affichee en bas de tableau, voir national_median_of_markets
# plus bas (demande utilisateur : mediane des medianes de marche, pas mediane recalculee sur tous les
# prix individuels).
# Mali : meme regle que la RCA et que le MEB (scripts/meb_mli.R) - mediane du cercle affichee a partir de 3 prix
# (min_prix_marche du fichier de parametres) ; en dessous, le prix de secours du MEB (fond rose : 1 ou 2 prix ;
# texte rouge : aucun prix). Les deux feuilles affichent ainsi le meme prix pour chaque cercle.
PRIX_ITEM_MIN_OBS <- meb_params$min_prix
price_items <- as.character(PRICE_ITEM_CATALOG$item_var)
n_items <- length(price_items)

item_data <- clean_data %>%
  mutate(admin3_label = unname(setNames(meb_params$zones$zone_cwg, meb_params$zones$admin1)[admin1_code])) %>%   # 3e colonne = zone du CWG
  select(admin1_label, admin2_label, admin3_label, all_of(price_items)) %>%
  # prix nuls ou negatifs ignores, comme dans le calcul du MEB (scripts/meb_mli.R) : memes medianes dans les deux feuilles
  mutate(across(all_of(price_items), ~ { x <- suppressWarnings(as.numeric(.)); if_else(x > 0, x, NA_real_) }))

local_median_item <-item_data %>% group_by(admin1_label, admin2_label, admin3_label) %>%
  summarise(across(all_of(price_items), ~median(., na.rm = TRUE)), .groups = "drop") %>%
  arrange(admin1_label, admin2_label, admin3_label)
local_count_item <- item_data %>% group_by(admin1_label, admin2_label, admin3_label) %>%
  summarise(across(all_of(price_items), ~sum(!is.na(.))), .groups = "drop") %>%
  arrange(admin1_label, admin2_label, admin3_label)
# reference nationale (ligne "Ensemble des marchés évalués" plus bas ET secours pour les communes avec
# trop peu de cotations) : MEDIANE DES MEDIANES DE MARCHE (chaque commune = un marche, voir
# calculate_market_medians() dans fonctions_analyse.R pour la meme methodologie appliquee au PMAS) - PAS
# une mediane recalculee sur l'ensemble des prix individuels regroupes, pour qu'un marche avec beaucoup
# de vendeurs enquetes ne pese pas plus qu'un marche avec peu de vendeurs. Une seule reference nationale
# utilisee pour les deux usages (demande utilisateur explicite, corrige une premiere version qui
# affichait cette mediane des medianes mais secourait quand meme avec la mediane brute sur tous les prix
# individuels confondus).
# Mali : cercles ou l'article est mesure localement (au moins PRIX_ITEM_MIN_OBS prix), comme le niveau national du
# MEB ; repli sur tous les cercles pour un article qu'aucun cercle ne mesure localement
national_median_of_markets <- as_tibble(lapply(setNames(price_items, price_items), function(it) {
  m <- local_median_item[[it]][local_count_item[[it]] >= PRIX_ITEM_MIN_OBS]
  if (length(m)) median(m) else median(local_median_item[[it]], na.rm = TRUE)
}))

prix_median <- local_median_item
# Mali : un cercle sans aucun prix emprunte le prix comme pour le MEB : region (mediane des medianes des cercles),
# puis zone du CWG, puis ensemble des marches - les deux feuilles affichent ainsi le meme prix. Un article collecte
# dans certaines regions seulement (colonne regions_collecte du fichier de parametres, ex. semoule = region de Kidal)
# est laisse vide hors de ces regions (« n.c. » : non collecte).
cercle_admin1 <- clean_data %>% distinct(admin1_label, admin2_label, admin1_code) %>% distinct(admin1_label, admin2_label, .keep_all = TRUE)
a1_of_row <- cercle_admin1$admin1_code[match(paste(prix_median$admin1_label, prix_median$admin2_label), paste(cercle_admin1$admin1_label, cercle_admin1$admin2_label))]
zone_of_row <- unname(setNames(meb_params$zones$zone_cwg, meb_params$zones$admin1)[a1_of_row])
lookup_med <- function(tab, key_col, keys, item) { d <- tab[tab$variable == item, ]; d$mediane[match(keys, d[[key_col]])] }
regions_collecte <- if ("regions_collecte" %in% names(meb_params$articles)) setNames(meb_params$articles$regions_collecte, meb_params$articles$variable) else character(0)
nc_cells <- list(); source_prix <- list()
for (it in price_items) {
  p_reg <- lookup_med(meb_res$medianes_region, "admin1_code", a1_of_row, it); p_zon <- lookup_med(meb_res$medianes_zone, "zone_cwg", zone_of_row, it)
  borrowed <- coalesce(p_reg, p_zon, national_median_of_markets[[it]][1])
  local_ok <- local_count_item[[it]] >= PRIX_ITEM_MIN_OBS
  prix_median[[it]] <- if_else(local_ok, local_median_item[[it]], borrowed)
  source_prix[[it]] <- ifelse(local_ok, "cercle", ifelse(!is.na(p_reg), "région", ifelse(!is.na(p_zon), "zone du CWG", "national")))
  rc <- if (it %in% names(regions_collecte)) regions_collecte[[it]] else NA
  if (!is.na(rc) && nzchar(rc)) {
    hors <- !(a1_of_row %in% strsplit(rc, "[,; ]+")[[1]])
    prix_median[[it]][hors] <- NA_real_; nc_cells[[it]] <- which(hors); source_prix[[it]][hors] <- "n.c."
  }
}
# Mali : prix_cercles_df (objet interne, format long, une ligne par cercle et par article, plus la ligne nationale) :
# nombre de prix, mediane du cercle, prix affiche et sa source. Sert a « Evolution des prix » (mois courant) ; le mois
# precedent est relu dans sa feuille « Prix médian par article » (voir scripts/evolution_prix.R).
codes_cercle <- clean_data %>% distinct(admin1_label, admin2_label, admin2_code) %>% distinct(admin1_label, admin2_label, .keep_all = TRUE)
a2_of_row <- codes_cercle$admin2_code[match(paste(prix_median$admin1_label, prix_median$admin2_label), paste(codes_cercle$admin1_label, codes_cercle$admin2_label))]
prix_cercles_df <- bind_rows(
  bind_rows(lapply(price_items, function(it) tibble(niveau = "cercle", admin1_code = a1_of_row, admin1_label = local_median_item$admin1_label,
                                                     admin2_code = a2_of_row, admin2_label = local_median_item$admin2_label, variable = it,
                                                     n_prix = as.integer(local_count_item[[it]]), mediane_cercle = local_median_item[[it]],
                                                     prix = prix_median[[it]], source = source_prix[[it]]))),
  tibble(niveau = "national", admin1_code = NA_character_, admin1_label = NA_character_, admin2_code = NA_character_, admin2_label = NA_character_,
         variable = price_items, n_prix = NA_integer_, mediane_cercle = NA_real_, prix = unlist(national_median_of_markets[1, price_items]),
         source = paste0("médiane des cercles avec au moins ", PRIX_ITEM_MIN_OBS, " prix"))) %>%
  mutate(article = meb_params$articles$libelle[match(variable, meb_params$articles$variable)],
         unite = meb_params$articles$unite_prix[match(variable, meb_params$articles$variable)],
         mediane_cercle = ifelse(is.nan(mediane_cercle), NA_real_, mediane_cercle)) %>%
  relocate(article, unite, .after = variable)
colnames(prix_median)[-(1:3)] <- PRICE_ITEM_CATALOG$label_fr[match(colnames(prix_median)[-(1:3)], PRICE_ITEM_CATALOG$item_var)]
colnames(prix_median)[1:3] <- c("Région", "Cercle", "Zone du CWG")
n_communes <- nrow(prix_median)

# categorie ecrite UNE SEULE FOIS par bloc (premiere colonne du bloc), le reste vide, puis les cellules
# du bloc sont FUSIONNEES (voir plus bas) - delimitee en plus par une bordure MEDIUM a gauche du debut
# de chaque nouveau bloc (sauf le tout premier)
first_of_block <- !duplicated(PRICE_ITEM_CATALOG$categorie)
cat_header_items <- ifelse(first_of_block, PRICE_ITEM_CATALOG$categorie, "")
cat_header <- c("", "", "", cat_header_items)
item_header <- c("Région", "Cercle", "Zone du CWG", paste0(PRICE_ITEM_CATALOG$label_fr, " (", meb_params$articles$unite_prix[match(PRICE_ITEM_CATALOG$item_var, meb_params$articles$variable)], ")"))

wb_final <- wb_add_worksheet(wb_final, "Prix médian par article")
wb_final <- wb_add_data(wb_final, "Prix médian par article", t(cat_header), start_row = 2, col_names = FALSE, na = "")
wb_final <- wb_add_data(wb_final, "Prix médian par article", t(item_header), start_row = 3, col_names = FALSE, na = "")
wb_final <- wb_add_data(wb_final, "Prix médian par article", prix_median, start_row = 4, col_names = FALSE, na = "")

# limites de chaque bloc de categorie contigu (ligne 2) - reutilisees plus bas pour la bordure MEDIUM de
# separation entre blocs (a gauche du premier bloc de chaque categorie, sauf la toute premiere qui
# commence au bord de la feuille ; a droite de la derniere colonne de chaque bloc, reprise sur l'entete
# ET toutes les lignes de donnees, meme convention que le classeur de reference)
cat_blocks <- rle(PRICE_ITEM_CATALOG$categorie)
block_end <- cumsum(cat_blocks$lengths)
block_start <- block_end - cat_blocks$lengths + 1
block_start_cols <- 3 + block_start
block_end_cols <- 3 + block_end

# fusionne chaque bloc de categorie (Produits alimentaires / non alimentaires / supplementaires) en une
# seule cellule (demande explicite de l'utilisateur - le classeur de reference original ne fusionne pas
# ces cellules, mais le rendu fusionne est prefere ici)
for (b in seq_along(cat_blocks$values)) {
  if (block_end_cols[b] > block_start_cols[b]) {
    wb_final <- wb_merge_cells(wb_final, "Prix médian par article", dims = wb_dims(rows = 2, cols = block_start_cols[b]:block_end_cols[b]))
  }
}

# ligne "Ensemble des marchés évalués" (national, calculee sur l'ensemble des prix collectes - jamais
# marquee rose/rouge puisqu'elle EST la reference nationale utilisee pour les substitutions ci-dessus)
national_row_r <- 4 + n_communes
# ecrit le libelle (texte) et les valeurs (numeriques) separement - les combiner dans un seul c() les
# forcerait TOUS en texte (coercion de type habituelle de c()), ce qui empecherait le format numerique
# XAF applique plus bas de s'afficher (un format numerique n'a aucun effet sur une cellule texte)
wb_final <- wb_add_data(wb_final, "Prix médian par article", data.frame("Ensemble des marchés évalués"),
                        start_row = national_row_r, start_col = 1, col_names = FALSE)
wb_final <- wb_add_data(wb_final, "Prix médian par article", national_median_of_markets,
                        start_row = national_row_r, start_col = 4, col_names = FALSE, na = "")
wb_final <- wb_merge_cells(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 1:3))
# Mali : la meme ligne nationale en euros et en dollars US (taux du nettoyage, voir READ_ME)
for (k in 1:2) {
  rate <- c(EUR_XRATE, USD_XRATE)[k]
  wb_final <- wb_add_data(wb_final, "Prix médian par article", data.frame(c(paste0(LIBELLE_ENSEMBLE, " - en euros (", EUR_XRATE, " XOF/EUR)"), paste0(LIBELLE_ENSEMBLE, " - en dollars US (", USD_XRATE, " XOF/USD)"))[k]),
                          start_row = national_row_r + k, start_col = 1, col_names = FALSE)
  wb_final <- wb_add_data(wb_final, "Prix médian par article", national_median_of_markets / rate, start_row = national_row_r + k, start_col = 4, col_names = FALSE, na = "")
  wb_final <- wb_merge_cells(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r + k, cols = 1:3))
  wb_final <- wb_add_numfmt(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r + k, cols = 4:(3 + n_items)),
                            numfmt = c("#,##0.00\\ \"€\"", "#,##0.00\\ \"$\"")[k])
  wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r + k, cols = 1:(3 + n_items)), name = "Segoe UI", size = 11, italic = TRUE)
}

# legende (identique au classeur de reference, meme texte et memes styles - voir plus bas)
legend_r1 <- national_row_r + 4
legend_r2 <- legend_r1 + 1
wb_final <- wb_add_data(wb_final, "Prix médian par article", data.frame("*"), start_row = legend_r1, start_col = 1, col_names = FALSE)
wb_final <- wb_add_data(wb_final, "Prix médian par article",
                        data.frame(paste0("1 à ", PRIX_ITEM_MIN_OBS - 1, " prix rapportés dans le cercle (moins de ", PRIX_ITEM_MIN_OBS, ") - prix de secours affiché, comme pour le MEB")),
                        start_row = legend_r1, start_col = 2, col_names = FALSE)
wb_final <- wb_add_data(wb_final, "Prix médian par article", data.frame("*"), start_row = legend_r2, start_col = 1, col_names = FALSE)
wb_final <- wb_add_data(wb_final, "Prix médian par article",
                        data.frame(paste0("Aucun prix rapporté dans le cercle - prix de secours, comme pour le MEB : médiane des médianes des cercles de la région où l'article a au moins ", PRIX_ITEM_MIN_OBS, " prix, puis de la zone du CWG, puis de l'ensemble des marchés (ligne du bas). n.c. = article non collecté dans cette région (ex. semoule hors de la région de Kidal).")),
                        start_row = legend_r2, start_col = 2, col_names = FALSE)

################ mise en forme (reprise a l'identique du classeur de reference, styles extraits du XML OOXML) ################
last_col <- 3 + n_items
# gris fonce (texte du corps/national) et bleu pale (fond des en-tetes d'articles) : couleurs extraites
# du theme du classeur de reference (theme "1" tinte +0.35 -> #595959 ; theme "8"/accent5 #4BACC6 tinte
# +0.8 -> #DBEEF4), pas de simple approximation a l'oeil
GREY_TEXT <- "FF595959"
LIGHT_BLUE_FILL <- "FFDBEEF4"

# categorie (ligne 2) : police Roboto Condensed 16 gras rouge (EF5958) sur la cellule de libelle
# (cellules du bloc fusionnees ci-dessus), alignee a GAUCHE avec un retrait, bordure MEDIUM a gauche du
# debut de chaque nouveau bloc (sauf le tout premier)
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = 2, cols = 4:last_col),
                        name = "Roboto Condensed", size = 16, bold = TRUE, color = wb_color(hex = "FFEF5958"))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = 2, cols = 4:last_col),
                              horizontal = "left", vertical = "center", indent = 1)
# wb_add_border() applique a un dims MULTI-CELLULE (colonnes non contigues separees par des virgules)
# perd silencieusement les cotes demandes sur la TOUTE PREMIERE cellule de la liste (bug constate
# empiriquement, teste isolement) - boucle donc sur chaque colonne separement (1 appel par colonne, dims
# alors toujours une plage a une seule colonne, contigue si plusieurs lignes) plutot qu'un seul appel
# multi-cellule, ici et pour tous les separateurs de bloc ci-dessous.
if (length(block_start_cols) > 1) {
  for (col in block_start_cols[-1]) {
    wb_final <- wb_add_border(wb_final, "Prix médian par article", dims = wb_dims(rows = 2, cols = col),
                              left_border = "medium", top_border = "none", right_border = "none", bottom_border = "none")
  }
}
# libelle de categorie sur 2 lignes si le bloc est trop etroit (ex. une categorie d'un ou deux articles)
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = 2, cols = 4:last_col), horizontal = "left", vertical = "center", indent = 1, wrap_text = "1")
wb_final <- wb_set_row_heights(wb_final, "Prix médian par article", rows = 2, heights = if (any(nchar(cat_blocks$values) * 1.25 + 2 > cat_blocks$lengths * 14)) 42 else 24)

# en-tete colonnes (ligne 3) : DEUX tons, comme le classeur de reference - colonnes admin (Préfecture/
# Sous-Préfecture/Commune) en fond corail + texte blanc ; colonnes d'articles en fond bleu pale + texte
# gris fonce
wb_final <- wb_add_fill(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = 1:3), color = wb_color(hex = "FFEE5958"))
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = 1:3), name = "Roboto Condensed", size = 13, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
wb_final <- wb_add_fill(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = 4:last_col), color = wb_color(hex = LIGHT_BLUE_FILL))
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = 4:last_col), name = "Roboto Condensed", size = 13, bold = TRUE, color = wb_color(hex = GREY_TEXT))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = 1:last_col), horizontal = "center", vertical = "center", wrap_text = "1")
for (col in block_end_cols) {
  wb_final <- wb_add_border(wb_final, "Prix médian par article", dims = wb_dims(rows = 3, cols = col),
                            right_border = "medium", left_border = "none", top_border = "none", bottom_border = "none")
}
# hauteur selon le plus long libelle d'article (~12 caracteres par ligne en Roboto Condensed 13 gras, colonne de 14)
wb_final <- wb_set_row_heights(wb_final, "Prix médian par article", rows = 3, heights = max(38, 17 * max(ceiling(nchar(item_header[-(1:3)]) / 12)) + 8))

# corps des donnees (lignes 4 a la ligne nationale) : police Segoe UI 12 gris fonce, format numerique
# avec separateur de milliers, centre pour les prix / gauche pour les libelles admin, meme separateur
# vertical MEDIUM entre blocs de categorie que l'entete ci-dessus
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = 4:national_row_r, cols = 1:last_col), name = "Segoe UI", size = 12, color = wb_color(hex = GREY_TEXT))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = 4:(national_row_r - 1), cols = 1:3), horizontal = "left", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = 4:(national_row_r - 1), cols = 4:last_col), horizontal = "center", vertical = "center")
wb_final <- wb_add_numfmt(wb_final, "Prix médian par article", dims = wb_dims(rows = 4:(national_row_r - 1), cols = 4:last_col), numfmt = "#,##0;[Red]#,##0")
for (col in block_end_cols) {
  wb_final <- wb_add_border(wb_final, "Prix médian par article", dims = wb_dims(rows = 4:(national_row_r - 1), cols = col),
                            right_border = "medium", left_border = "none", top_border = "none", bottom_border = "none")
}
wb_final <- wb_set_row_heights(wb_final, "Prix médian par article", rows = 4:(national_row_r - 1), heights = 22)

# ligne nationale : police Roboto Condensed 14 gras (comme le classeur de reference, pas Segoe UI),
# format XAF, libelle centre, bordure MEDIUM en haut ET en bas pour la delimiter clairement des communes
# individuelles (meme convention que les separateurs entre blocs de "Coût médian du PMAS")
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 1:last_col), name = "Roboto Condensed", size = 14, bold = TRUE, color = wb_color(hex = GREY_TEXT))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 1:3), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 4:last_col), horizontal = "center", vertical = "center")
wb_final <- wb_add_numfmt(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 4:last_col), numfmt = "#,##0\\ [$XOF];[Red]#,##0\\ [$XOF]")
wb_final <- wb_add_border(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = 1:last_col),
                          top_border = "medium", bottom_border = "medium", left_border = "none", right_border = "none")
for (col in block_end_cols) {
  wb_final <- wb_add_border(wb_final, "Prix médian par article", dims = wb_dims(rows = national_row_r, cols = col),
                            top_border = "medium", bottom_border = "medium", right_border = "medium", left_border = "none")
}
wb_final <- wb_set_row_heights(wb_final, "Prix médian par article", rows = national_row_r, heights = 29.5)

# marquage rose ("moins de 3 cotations") / rouge ("aucune cotation") des cellules substituees par la
# mediane nationale - regroupe les cellules a marquer par style pour appliquer wb_add_fill()/
# wb_add_font() en un minimum d'appels (dims accepte une liste de cellules separees par des virgules)
pink_cells <- character(0)
red_cells <- character(0)
for (j in seq_along(price_items)) {
  it <- price_items[j]
  col_num <- 3 + j
  counts <- local_count_item[[it]]
  for (i in seq_len(n_communes)) {
    if (i %in% nc_cells[[it]]) next   # « n.c. » (article non collecte dans la region) : ni rose ni rouge
    if (counts[i] == 0) {
      red_cells <- c(red_cells, wb_dims(rows = 3 + i, cols = col_num))
    } else if (counts[i] < PRIX_ITEM_MIN_OBS) {
      pink_cells <- c(pink_cells, wb_dims(rows = 3 + i, cols = col_num))
    }
  }
}
if (length(pink_cells) > 0) {
  pink_dims <- paste(pink_cells, collapse = ",")
  wb_final <- wb_add_fill(wb_final, "Prix médian par article", dims = pink_dims, color = wb_color(hex = "FFFFC7CE"))
  wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = pink_dims, name = "Segoe UI", size = 12, color = wb_color(hex = "FFFF0000"))
}
if (length(red_cells) > 0) {
  red_dims <- paste(red_cells, collapse = ",")
  wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = red_dims, name = "Segoe UI", size = 12, color = wb_color(hex = "FFFF0000"))
}
for (it in names(nc_cells)) {
  col_num <- 3 + match(it, price_items)
  for (k in nc_cells[[it]]) wb_final <- wb_add_data(wb_final, "Prix médian par article", data.frame("n.c."), start_row = 3 + k, start_col = col_num, col_names = FALSE)
  wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = paste(vapply(nc_cells[[it]], function(k) wb_dims(rows = 3 + k, cols = col_num), ""), collapse = ","), name = "Segoe UI", size = 10, italic = TRUE, color = wb_color(hex = "FF808080"))
}
cat("  (marquage donnees insuffisantes : ", length(pink_cells), " cellules < ", PRIX_ITEM_MIN_OBS, " prix, ",
   length(red_cells), " cellules sans aucune cotation)\n", sep = "")

# legende : memes styles que les cellules marquees ci-dessus (le "*" reprend exactement le style d'une
# cellule reelle marquee), texte explicatif en italique
wb_final <- wb_add_fill(wb_final, "Prix médian par article", dims = wb_dims(rows = legend_r1, cols = 1), color = wb_color(hex = "FFFFC7CE"))
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = legend_r1, cols = 1), name = "Segoe UI", size = 12, color = wb_color(hex = "FFFF0000"))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = legend_r1, cols = 1), horizontal = "center", vertical = "center")
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = legend_r2, cols = 1), name = "Segoe UI", size = 12, color = wb_color(hex = "FFFF0000"))
wb_final <- wb_add_cell_style(wb_final, "Prix médian par article", dims = wb_dims(rows = legend_r2, cols = 1), horizontal = "center", vertical = "center")
wb_final <- wb_add_font(wb_final, "Prix médian par article", dims = wb_dims(rows = c(legend_r1, legend_r2), cols = 2), name = "Segoe UI", size = 12, italic = TRUE)

wb_final <- wb_set_col_widths(wb_final, "Prix médian par article", cols = 1:3, widths = c(24, 24, 18))
wb_final <- wb_set_col_widths(wb_final, "Prix médian par article", cols = 4:last_col, widths = rep(14, n_items))
wb_final <- wb_freeze_pane(wb_final, "Prix médian par article", first_active_row = 4, first_active_col = 4)
cat("  ..OK (Prix médian par article :", n_communes, "cercles)\n")

# Mali : « Evolution des prix », seulement avec le classeur du mois precedent (prix_cercles_df reste un objet interne)
source("scripts/evolution_prix.R", local = TRUE)

################################################################################
# "SCORE DE FONCTIONNALITE" (MFS - voir scripts/mfs.R)
################################################################################
cat("\n- CALCUL du Score de Fonctionnalité des Marchés (SFM/MFS) ...\n")
check_mfs_codes(kobo_choices, kobo_survey)
# Mali : marche = cercle. calculate_mfs() regroupe par admin1_label x admin2_label x admin3_label : admin3_label
# est remplace par la zone du CWG (constante dans un cercle), donc un score par cercle.
clean_mfs <- clean_data %>% mutate(admin3_label = unname(setNames(meb_params$zones$zone_cwg, meb_params$zones$admin1)[admin1_code]))
# les questions du SFM ne sont posees qu'avec le consentement : un entretien sans consentement encore present
# (non supprime au nettoyage) a des reponses vides qui rendraient tous les scores NA (calculate_mfs() n'ignore
# pas les valeurs manquantes)
if ("consent" %in% names(clean_mfs)) {
  n_sans <- sum(!clean_mfs$consent %in% "oui")
  if (n_sans > 0) cat("  ..", n_sans, " entretien(s) sans consentement exclu(s) du calcul du SFM\n", sep = "")
  clean_mfs <- clean_mfs %>% filter(consent %in% "oui")
}
mfs_raw <- calculate_mfs(clean_mfs)

score_fonctionnalite <- mfs_raw %>%
  ungroup() %>%  # calculate_mfs() renvoie un tibble encore groupe (summarise() ne retire qu'un niveau de
                 # regroupement a la fois) - sans ungroup(), transmute() garderait admin1_label/admin2_label
                 # en plus des colonnes explicitement listees ci-dessous
  transmute(
    `Année` = ANNEE_NUM, Mois = MOIS_AFFICHE, Pays = PAYS,
    `Région` = admin1_label, Cercle = admin2_label, `Zone du CWG` = admin3_label,
    `Accessibilité des marchés (score maximum : 25)` = round(mfs_accessibility_pillar_score, 0),
    `Disponibilité des produits (score maximum : 30)` = round(mfs_availability_pillar_score, 0),
    `Abordabilité des prix des produits (score maximum : 15)` = round(mfs_affordability_pillar_score, 0),
    `Résilience des circuits d'approvisionnement (score maximum : 20)` = round(mfs_resilience_pillar_score, 0),
    `Niveau des infrastructures du marché (score maximum : 10)` = round(mfs_infrastructure_pillar_score, 0),
    `Total Score SFM` = round(mfs_score / 100, 2),
    !!paste0("Classification SFM ", MOIS_AFFICHE, " ", ANNEE, " (provisoire)") := functionality
  ) %>%
  arrange(`Région`, Cercle)

classif_col_name <- paste0("Classification SFM ", MOIS_AFFICHE, " ", ANNEE, " (provisoire)")   # TdR : categories publiees apres 2 cycles pilotes

# ligne nationale : MEDIANE DES SCORES PAR MARCHE (chaque commune/marche compte pour une seule
# observation) pour chaque pilier et pour le score total - meme principe que la mediane des medianes
# utilisee pour le PMAS ci-dessus (demande utilisateur explicite : "median of the scores by market"). La
# classification de cette ligne nationale est recalculee en reprenant EXACTEMENT la meme logique que
# calculate_mfs() (scripts/mfs.R lignes ~462-491) appliquee aux valeurs medianes : un pilier est "bas"
# s'il est sous 50% de son maximum (12.5/15/7.5/10/5), puis Fonctionnalité complete/limitee/Mauvaise/
# Problemes graves selon le score total median et le nombre de piliers bas.
mfs_national_pillars <- mfs_raw %>%
  ungroup() %>%
  summarise(across(c(mfs_accessibility_pillar_score, mfs_availability_pillar_score,
                     mfs_affordability_pillar_score, mfs_resilience_pillar_score,
                     mfs_infrastructure_pillar_score, mfs_score), ~median(., na.rm = TRUE)))

nat_low_dims <- sum(
  mfs_national_pillars$mfs_accessibility_pillar_score < 12.5,
  mfs_national_pillars$mfs_availability_pillar_score < 15,
  mfs_national_pillars$mfs_affordability_pillar_score < 7.5,
  mfs_national_pillars$mfs_resilience_pillar_score < 10,
  mfs_national_pillars$mfs_infrastructure_pillar_score < 5
)
nat_score <- mfs_national_pillars$mfs_score
# MFS_LVL_* (scripts/mfs.R, source()e plus haut) : memes 5 chaines EXACTES que calculate_mfs(), plus
# jamais retapees a la main ici (voir commentaire dans mfs.R).
nat_functionality <- case_when(
  is.na(nat_score) ~ MFS_LVL_INSUFFICIENT,
  nat_score < 25 | nat_low_dims >= 3 ~ MFS_LVL_SEVERE,
  nat_score < 50 | nat_low_dims >= 2 ~ MFS_LVL_POOR,
  nat_score > 80 & nat_low_dims == 0 ~ MFS_LVL_FULL,
  TRUE ~ MFS_LVL_LIMITED
)

score_fonctionnalite_national <- tibble(
  `Année` = ANNEE_NUM, Mois = MOIS_AFFICHE, Pays = PAYS,
  `Région` = LIBELLE_ENSEMBLE, Cercle = NA_character_, `Zone du CWG` = NA_character_,
  `Accessibilité des marchés (score maximum : 25)` = round(mfs_national_pillars$mfs_accessibility_pillar_score, 0),
  `Disponibilité des produits (score maximum : 30)` = round(mfs_national_pillars$mfs_availability_pillar_score, 0),
  `Abordabilité des prix des produits (score maximum : 15)` = round(mfs_national_pillars$mfs_affordability_pillar_score, 0),
  `Résilience des circuits d'approvisionnement (score maximum : 20)` = round(mfs_national_pillars$mfs_resilience_pillar_score, 0),
  `Niveau des infrastructures du marché (score maximum : 10)` = round(mfs_national_pillars$mfs_infrastructure_pillar_score, 0),
  `Total Score SFM` = round(nat_score / 100, 2),
  !!classif_col_name := nat_functionality
)

wb_final <- wb_add_worksheet(wb_final, "Score de Fonctionnalité")
wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", score_fonctionnalite, na = "")

# ligne separatrice grise (fine) entre les communes et la ligne nationale, meme convention que "Coût
# médian du PMAS" ci-dessus
n_mfs_communes <- nrow(score_fonctionnalite)
sep_row_mfs <- n_mfs_communes + 2
national_row_mfs <- sep_row_mfs + 1
wb_final <- wb_add_fill(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = sep_row_mfs, cols = 1:13), color = wb_color(hex = "FFBFBFBF"))
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = sep_row_mfs, heights = 6)

wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", score_fonctionnalite_national,
                        start_row = national_row_mfs, col_names = FALSE, na = "")
# fusionne Préfecture/Sous-préfecture/Commune sur la ligne nationale (seule colonne D remplie), meme
# convention que "Coût médian du PMAS"
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 4:6))

# mise en forme reprise du classeur de reference REACH_CAR_JMMI_Dataset_Analyse_Juin_Juillet_2026 (memes
# constantes que "Coût médian du PMAS" ci-dessus : en-tete fond rouge corail FFEE5958 + police Roboto
# Condensed 14 gras texte blanc ; corps police Segoe UI 12 BODY_GREY, colonnes de pilier en entiers (le
# score maximum de chaque pilier - 25/30/15/20/10 - est indique directement dans l'en-tete de colonne,
# demande utilisateur, plutot qu'un affichage en pourcentage qui masquerait ces poids differents) ;
# "Total Score SFM" reste en pourcentage (c'est bien un pourcentage du score total sur 100, contrairement
# aux piliers qui ont chacun un maximum different) et en gras 14pt (comme les colonnes "Total" de PMAS).
# Pas de ligne/colonne
# d'espacement au debut (contrairement au classeur de reference) : convention deja etablie par "Coût
# médian du PMAS" dans ce classeur, gardee identique ici pour la coherence entre les deux feuilles. Pas
# non plus des 3 niveaux d'agregation Sous-Prefecture/Prefecture/National du classeur de reference
# (calculate_mfs() ne groupe qu'au niveau Commune) - demande utilisateur portant sur la mise en forme,
# pas sur le calcul ; a envisager separement si ces niveaux sont souhaites.
n_mfs <- n_mfs_communes
last_row_mfs <- national_row_mfs
classif_col <- which(colnames(score_fonctionnalite) == classif_col_name)
full_dims_mfs <- wb_dims(rows = 1:last_row_mfs, cols = 1:13)

wb_final <- wb_add_border(wb_final, "Score de Fonctionnalité", dims = full_dims_mfs, inner_hgrid = "thin", inner_vgrid = "thin")
wb_final <- wb_add_border(wb_final, "Score de Fonctionnalité", dims = "A1:M1",
                          left_border = "thin", left_color = wb_color(hex = "FFFFFFFF"),
                          right_border = "thin", right_color = wb_color(hex = "FFFFFFFF"),
                          top_border = "thin", top_color = wb_color(hex = "FFFFFFFF"),
                          bottom_border = "thin", bottom_color = wb_color(hex = "FF000000"))
wb_final <- wb_add_fill(wb_final, "Score de Fonctionnalité", dims = "A1:M1", color = wb_color(hex = "FFEE5958"))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = "A1:M1", name = "Roboto Condensed", size = 14, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = "A1:M1", horizontal = "center", vertical = "center", wrap_text = "1")
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = 1, heights = 84)   # en-tetes de pilier sur 4 lignes

# corps (communes uniquement - PAS la ligne separatrice ni la ligne nationale, stylees separement plus bas)
body_rows_mfs <- 2:(n_mfs + 1)
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = 1:13), name = "Segoe UI", size = 12, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = 12), name = "Segoe UI", size = 14, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = classif_col), name = "Segoe UI", size = 14, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = c(1,2,3,7:12)), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = 4:6), horizontal = "left", vertical = "center", indent = 1)
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = classif_col), horizontal = "left", vertical = "center", wrap_text = "1")
wb_final <- wb_add_numfmt(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = 7:11), numfmt = "0")
wb_final <- wb_add_numfmt(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = body_rows_mfs, cols = 12), numfmt = "0%")

# ligne nationale : meme mise en forme marquee que la ligne nationale de "Coût médian du PMAS" (police
# Roboto Condensed 18 gras, bordure EPAISSE noire en haut ET en bas) - le libelle fusionne
# (Préfecture:Commune) y est CENTRE, contrairement aux lignes de donnees ou ces colonnes sont indentees a
# gauche.
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 1:13), name = "Roboto Condensed", size = 18, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = c(1,2,3,7:12)), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 4:6), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = classif_col), horizontal = "left", vertical = "center", wrap_text = "1")
wb_final <- wb_add_numfmt(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 7:11), numfmt = "0")
wb_final <- wb_add_numfmt(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 12), numfmt = "0%")
wb_final <- wb_add_border(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = national_row_mfs, cols = 1:13),
                          top_border = "thick", bottom_border = "thick", left_border = "none", right_border = "none")

# code couleur de la classification (fond plein par categorie, meme palette que le classeur de reference
# - "Donnees insuffisantes" n'a pas de fond, seulement un texte rouge, contrairement aux 4 autres) -
# applique APRES le style de corps general ci-dessus pour le remplacer sur cette seule colonne/ces
# seules lignes. Cle = MFS_LVL_* (scripts/mfs.R), jamais la chaine retapee a la main (voir commentaire
# dans mfs.R).
MFS_CATEGORY_STYLES <- list()
MFS_CATEGORY_STYLES[[MFS_LVL_SEVERE]] <- list(fill = "FFFF0000", font_color = "FFFFFFFF")   # texte blanc : lisible sur le rouge
MFS_CATEGORY_STYLES[[MFS_LVL_POOR]] <- list(fill = "FFF79646")
MFS_CATEGORY_STYLES[[MFS_LVL_LIMITED]] <- list(fill = "FFFFFFBF")
MFS_CATEGORY_STYLES[[MFS_LVL_FULL]] <- list(fill = "FF249EA0")
MFS_CATEGORY_STYLES[[MFS_LVL_INSUFFICIENT]] <- list(font_color = "FFFF0000")
classif_values <- score_fonctionnalite[[classif_col_name]]
for (cat_name in names(MFS_CATEGORY_STYLES)) {
  cat_rows <- which(classif_values == cat_name) + 1  # +1 pour la ligne d'en-tete
  if (isTRUE(nat_functionality == cat_name)) cat_rows <- c(cat_rows, national_row_mfs)  # ligne nationale
  if (length(cat_rows) == 0) next
  cat_style <- MFS_CATEGORY_STYLES[[cat_name]]
  if (!is.null(cat_style$fill)) {
    wb_final <- wb_add_fill(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = cat_rows, cols = classif_col), color = wb_color(hex = cat_style$fill))
  }
  if (!is.null(cat_style$font_color)) {
    wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = cat_rows, cols = classif_col), name = "Segoe UI", size = 14, bold = TRUE, color = wb_color(hex = cat_style$font_color))
  }
}

wb_final <- wb_set_col_widths(wb_final, "Score de Fonctionnalité", cols = 1:13,
                              widths = c(10, 15, 10, 24, 24, 16, 19, 18, 21, 26, 25, 18, 36))
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = body_rows_mfs, heights = 20)
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = national_row_mfs, heights = 24)
wb_final <- wb_freeze_pane(wb_final, "Score de Fonctionnalité", first_active_row = 2)
cat("  ..OK (", nrow(score_fonctionnalite), " cercles, ",
   sum(is.na(score_fonctionnalite$`Total Score SFM`)), " avec donnees insuffisantes, 1 ligne nationale [",
   nat_functionality, "])\n", sep = "")

# legende visuelle sous le tableau (memes couleurs que MFS_CATEGORY_STYLES/la colonne "Classification
# SFM" ci-dessus, seuils de score simplifies fournis par l'utilisateur pour la legende - le calcul reel
# de calculate_mfs() combine score total ET nombre de dimensions basses, voir docs/Methodologie_MFS.md, mais
# la legende reste une lecture simplifiee par seuil de score, comme dans le classeur de reference)
legend_title_row <- last_row_mfs + 3
legend_header_row <- legend_title_row + 2
legend_data_rows <- (legend_header_row + 1):(legend_header_row + 4)
legend_cols <- 1:6  # A:F
legend_range_cols <- 1:4   # A:D - "Plage de score" (texte long : 4 colonnes, renvoi a la ligne)
legend_class_cols <- 5:6  # E:F - "Classification"

wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité",
                        data.frame("Classification des marchés en fonction du score de fonctionnalité"),
                        start_row = legend_title_row, start_col = 1, col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_title_row, cols = legend_cols))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_title_row, cols = legend_cols[1]),
                        name = "Segoe UI", size = 14, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_title_row, cols = legend_cols[1]), vertical = "center")

# en-tetes des 2 colonnes (demande utilisateur : la legende passe d'un texte fusionne par ligne a un
# tableau a 2 colonnes - plage de score / classification - chacune toujours coloree par categorie)
wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("Plage de score"), start_row = legend_header_row, start_col = legend_range_cols[1], col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_header_row, cols = legend_range_cols))
wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("Classification"), start_row = legend_header_row, start_col = legend_class_cols[1], col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_header_row, cols = legend_class_cols))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_header_row, cols = c(legend_range_cols[1], legend_class_cols[1])),
                        name = "Segoe UI", size = 12, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = legend_header_row, cols = legend_cols), horizontal = "left", vertical = "center", indent = 1)

MFS_LEGEND_ITEMS <- list(
  list(range = "Score < 25 %, ou au moins 3 piliers sous 50 % de leur maximum", classification = MFS_LVL_SEVERE, fill = MFS_CATEGORY_STYLES[[MFS_LVL_SEVERE]]$fill),
  list(range = "Score de 25 % à moins de 50 %, ou 2 piliers sous 50 % de leur maximum", classification = MFS_LVL_POOR, fill = MFS_CATEGORY_STYLES[[MFS_LVL_POOR]]$fill),
  list(range = "Score de 50 % à 80 % (ou plus de 80 % avec un pilier sous 50 %)", classification = MFS_LVL_LIMITED, fill = MFS_CATEGORY_STYLES[[MFS_LVL_LIMITED]]$fill),
  list(range = "Score supérieur à 80 % et aucun pilier sous 50 %", classification = MFS_LVL_FULL, fill = MFS_CATEGORY_STYLES[[MFS_LVL_FULL]]$fill)
)
for (i in seq_along(MFS_LEGEND_ITEMS)) {
  item <- MFS_LEGEND_ITEMS[[i]]
  r <- legend_data_rows[i]
  wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame(item$range), start_row = r, start_col = legend_range_cols[1], col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = legend_range_cols))
  wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame(item$classification), start_row = r, start_col = legend_class_cols[1], col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = legend_class_cols))
  wb_final <- wb_add_fill(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = legend_cols), color = wb_color(hex = item$fill))
  wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = c(legend_range_cols[1], legend_class_cols[1])),
                          name = "Segoe UI", size = 12, bold = TRUE, color = wb_color(hex = BODY_GREY))
  wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = legend_cols), horizontal = "left", vertical = "center", indent = 1, wrap_text = "1")
  if (identical(item$classification, MFS_LVL_SEVERE)) wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = c(legend_range_cols[1], legend_class_cols[1])), name = "Segoe UI", size = 12, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
}
wb_final <- wb_add_border(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = c(legend_header_row, legend_data_rows), cols = legend_cols),
                          inner_hgrid = "thin", inner_vgrid = "thin", top_border = "thin", bottom_border = "thin", left_border = "thin", right_border = "thin")
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = c(legend_title_row, legend_header_row), heights = 22)
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = legend_data_rows, heights = 36)

# tableau des poids ET definitions des dimensions du SFM (demande utilisateur - les poids sont deja
# indiques dans les en-tetes de colonne ci-dessus, repris ici sous forme de tableau ; la colonne
# "Définition" reprend la traduction francaise complete (pas un resume) des questions-guides de la
# methodologie MFS de REACH pour chaque dimension, fournies par l'utilisateur en anglais - voir
# docs/Methodologie_MFS.md pour le document source.
weights_title_row <- legend_data_rows[length(legend_data_rows)] + 3
weights_header_row <- weights_title_row + 2
weights_data_rows <- (weights_header_row + 1):(weights_header_row + 5)
name_cols <- 1:3
max_col <- 4
def_cols <- 5:13

wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("SFM : poids et définitions des dimensions"),
                        start_row = weights_title_row, start_col = 1, col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_title_row, cols = 1:13))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_title_row, cols = 1),
                        name = "Segoe UI", size = 14, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_title_row, cols = 1), vertical = "center")

wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("Dimension"), start_row = weights_header_row, start_col = name_cols[1], col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_header_row, cols = name_cols))
wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("Score maximum"), start_row = weights_header_row, start_col = max_col, col_names = FALSE)
wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame("Définition"), start_row = weights_header_row, start_col = def_cols[1], col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_header_row, cols = def_cols))
wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_header_row, cols = c(name_cols[1], max_col, def_cols[1])),
                        name = "Segoe UI", size = 12, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_header_row, cols = 1:13), horizontal = "left", vertical = "center", indent = 1)

MFS_DIMENSION_DEFS <- list(
  list(name = "Accessibilité des marchés", max = 25,
       def = paste(
         "Tous les acteurs du marché, y compris les clients, ont-ils un accès physique à ce marché (c'est-à-dire que la plupart des personnes peuvent se rendre sur les marchés et/ou dans les commerces et y entrer depuis leur lieu d'hébergement sans effort physique ou coût majeur, et que les clients sont physiquement capables de ramener les biens achetés chez eux en quantité suffisante) ?",
         "Tous les acteurs du marché, y compris les clients, ont-ils un accès social à ce marché (c'est-à-dire qu'ils ne sont pas empêchés d'accéder aux marchés et/ou aux commerces, ou d'obtenir des biens, en raison de leur genre, de leur appartenance ethnique, de leur affiliation, ou d'autres caractéristiques physiques ou sociales) ?",
         "Ce marché et les routes qui y mènent sont-ils sûrs et sécurisés (c'est-à-dire que les clients et les autres acteurs du marché peuvent se rendre sur les marchés et/ou dans les commerces sans mettre leur sécurité en danger) ?"
       )),
  list(name = "Disponibilité des produits", max = 30,
       def = "Les vendeurs de ce marché peuvent-ils fournir de manière fiable tous les articles essentiels dont les ménages locaux ont besoin d'acheter régulièrement ?"),
  list(name = "Abordabilité des prix des produits", max = 15,
       def = paste(
         "Les clients ont-ils un accès financier à ce marché (c'est-à-dire que les articles essentiels y sont vendus de manière constante à des prix qu'un ménage local moyen peut se permettre) ?",
         "Les prix des articles essentiels sont-ils stables sur ce marché (c'est-à-dire qu'ils évoluent assez lentement pour permettre aux vendeurs et aux clients de planifier leurs dépenses futures) ?"
       )),
  list(name = "Résilience des circuits d'approvisionnement", max = 20,
       def = paste(
         "Les chaînes d'approvisionnement des articles essentiels sur ce marché fonctionnent-elles de manière fiable ?",
         "Les vendeurs de ce marché sont-ils systématiquement en mesure de réapprovisionner les articles essentiels qu'ils vendent avant d'en manquer ?",
         "Les acteurs de ce marché s'approvisionnent-ils en biens auprès de villes et/ou d'itinéraires d'approvisionnement variés, ou la plupart des biens arrivent-ils sur ce marché via un itinéraire d'approvisionnement unique susceptible d'être perturbé ?"
       )),
  list(name = "Niveau des infrastructures du marché", max = 10,
       def = paste(
         "Les infrastructures physiques dans et autour de ce marché (bâtiments, routes, etc.) sont-elles en assez bon état pour soutenir les activités normales de subsistance et de commerce ?",
         "Les vendeurs de ce marché ont-ils accès à des installations de stockage sécurisées et verrouillables pour conserver leur stock ?",
         "Une infrastructure financière existe-t-elle sur ce marché pour soutenir des modalités de paiement alternatives, au-delà de l'argent liquide physique et du crédit informel ?"
       ))
)
for (i in seq_along(MFS_DIMENSION_DEFS)) {
  d <- MFS_DIMENSION_DEFS[[i]]
  r <- weights_data_rows[i]
  wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame(d$name), start_row = r, start_col = name_cols[1], col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = name_cols))
  wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame(paste0(d$max, " / 100")), start_row = r, start_col = max_col, col_names = FALSE)
  wb_final <- wb_add_data(wb_final, "Score de Fonctionnalité", data.frame(d$def), start_row = r, start_col = def_cols[1], col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = def_cols))
  wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = c(name_cols[1], max_col, def_cols[1])),
                          name = "Segoe UI", size = 11, color = wb_color(hex = BODY_GREY))
  wb_final <- wb_add_font(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = name_cols[1]),
                          name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = BODY_GREY))
  wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = r, cols = 1:13), horizontal = "left", vertical = "top", indent = 1, wrap_text = "1")
}
wb_final <- wb_add_cell_style(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = weights_data_rows, cols = max_col), horizontal = "center")
wb_final <- wb_add_border(wb_final, "Score de Fonctionnalité", dims = wb_dims(rows = c(weights_header_row, weights_data_rows), cols = 1:13),
                          inner_hgrid = "thin", inner_vgrid = "thin", top_border = "thin", bottom_border = "thin", left_border = "thin", right_border = "thin")
# hauteur de ligne proportionnelle a la longueur du texte de definition (traduction complete, pas un
# resume - la largeur fusionnee E:M fait environ 210 caracteres, ~15px par ligne de texte a 11pt)
def_chars_per_line <- 190   # Mali : E:M = 203 unites de largeur (colonnes Cercle/Zone retouchees)
def_row_heights <- pmax(30, ceiling(nchar(sapply(MFS_DIMENSION_DEFS, function(d) d$def)) / def_chars_per_line) * 15 + 10)
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = weights_data_rows, heights = def_row_heights)
wb_final <- wb_set_row_heights(wb_final, "Score de Fonctionnalité", rows = c(weights_title_row, weights_header_row), heights = 22)

################################################################################
# "ANALYSE" (LOA descriptive - reinstauree, demande utilisateur : mise en forme via
# scripts/format_results.R::format_analysis_results() (fournie par l'utilisateur, deplacee ici depuis la
# racine du projet, couleur d'accent changee de #A04040 a #D2CBB8 sur demande), LOA inspiree de
# RCA_JMMI_loa.xlsx, chaque variable desagregee au niveau national (colonne "Total") ET par
# sous-prefecture (une colonne par sous-prefecture) - format_analysis_results() distingue nativement les
# lignes group_var = NA (colonne "Total"/nationale) des lignes group_var = "admin2_label" (une colonne
# par groupe), sans jamais fusionner deux variables techniques differentes entre elles - contrairement a
# l'ancienne approche par pivot_wider() sur les libelles (abandonnee) qui fusionnait a tort les variables
# techniques partageant un meme libelle generique reutilise par article dans l'outil kobo (ex. "Précisez
# la préfecture de provenance:" repete pour 23 articles differents) et faisait planter l'export xlsx.
################################################################################
cat("\n- ANALYSE DESCRIPTIVE (feuille 'Analyse') ...\n")

# la loa generee melange, pour chaque variable, une passe nationale (group_var = NA, placee en premier)
# et une passe par sous-prefecture (group_var = "admin2_label") - voir build_loa() dans
# scripts/fonctions_analyse.R. price_vars reprend le catalogue deja resolu par la feuille "Prix median
# par article" ci-dessus (memes variables techniques "<item>_price_item", deja filtrees aux articles
# reellement presents ce mois-ci) plutot que de re-deviner les noms de colonnes de prix depuis l'outil
# kobo - evite toute divergence entre les deux feuilles.
# Mali : par cercle (marche = cercle), comme la RCA (une colonne par sous-prefecture) - demande utilisateur du 04/12/2026
# (etait par region). Colonnes rangees par region puis cercle, en-tete « Cercle (Région) ».
my_loa <- build_loa(kobo_survey, group_var = "admin2_label", price_vars = as.character(PRICE_ITEM_CATALOG$item_var))
ordre_cercles <- clean_data %>% distinct(admin1_label, admin2_label) %>% filter(!is.na(admin2_label)) %>%
  distinct(admin2_label, .keep_all = TRUE) %>% arrange(admin1_label, admin2_label)
if (anyDuplicated(clean_data %>% distinct(admin1_label, admin2_label) %>% pull(admin2_label))) {
  avertir("Deux cercles de régions différentes portent le même nom : ils sont regroupés dans une seule colonne de la feuille « Analyse ».")
}
missing_vars <- setdiff(my_loa$analysis_var, colnames(clean_data))
if (length(missing_vars) > 0) {
  cat("  (", length(missing_vars), " variable(s) de l'outil absente(s) de clean_data, ignorees)\n", sep = "")
  my_loa <- my_loa %>% filter(analysis_var %in% colnames(clean_data))
}
cat("  LOA generee :", nrow(my_loa), "lignes (", n_distinct(my_loa$analysis_var), "variables, ensemble + cercles)\n")

# clean_data est lu entierement en texte (voir LECTURE DU CLASSEUR ci-dessus) - les variables de prix
# (analysis_type = "median") doivent etre numeriques pour srvyr::survey_median(), sans quoi
# create_analysis() echoue ("Character vectors not allowed in survey functions") - constate a l'usage.
# Copie de clean_data (pas de modification en place : les autres feuilles de ce script utilisent
# clean_data en texte, ex. l'etiquetage "Donnees nettoyees").
median_vars_present <- intersect(unique(my_loa$analysis_var[my_loa$analysis_type == "median"]), colnames(clean_data))
analyse_data <- clean_data %>% mutate(across(all_of(median_vars_present), as.numeric))

# Mali (vitesse) : le plan de sondage ne garde que les colonnes analysees (variables de la loa, colonnes
# binaires "<question>/<choix>" des choix multiples, variables de regroupement). create_analysis() copie le
# plan entier a chaque sous-groupe et chaque question : avec les ~1 060 colonnes de clean_data, ces copies
# prenaient ~88 % du temps de l'analyse (profil Rprof, 26 min sur 3 000 entretiens). Resultats identiques.
grp_vars_loa <- unique(trimws(unlist(strsplit(na.omit(my_loa$group_var), ","))))
sm_vars_loa <- unique(my_loa$analysis_var[my_loa$analysis_type == "prop_select_multiple"])
sm_child_cols <- colnames(analyse_data)[grepl("/", colnames(analyse_data), fixed = TRUE) &
                                          sub("/.*$", "", colnames(analyse_data)) %in% sm_vars_loa]
cols_design <- intersect(colnames(analyse_data), unique(c(my_loa$analysis_var, sm_child_cols, grp_vars_loa)))
analyse_data <- analyse_data[, cols_design, drop = FALSE]
cat("  plan de sondage :", ncol(analyse_data), "colonnes (sur", ncol(clean_data), ")\n")

# Mali (vitesse, 2e etape) : un plan de sondage PAR QUESTION, limite a ses propres colonnes (la variable, ses colonnes
# « <question>/<choix> » si c'est un choix multiple, la variable de regroupement). create_analysis() decoupe et copie
# tout le plan pour chaque groupe (group_split) : avec les 699 colonnes du plan commun, ces copies faisaient encore
# 90 % du temps de l'analyse (profil Rprof du 04/12/2026 : 1 326 s sur 1 520). Memes fonctions analysistools, memes
# lignes et memes valeurs pour chaque question, lignes de la loa traitees dans le meme ordre : resultats identiques.
# Plan sans poids ni strates (echantillonnage raisonne) : l'avertissement « assuming equal probability » de
# survey::svydesign(), attendu, n'est pas repete 213 fois dans le journal.
colonnes_question <- function(v, type) unique(c(v, if (type == "prop_select_multiple") sm_child_cols[startsWith(sm_child_cols, paste0(v, "/"))], grp_vars_loa))
blocs_loa <- cumsum(c(TRUE, my_loa$analysis_var[-1] != my_loa$analysis_var[-nrow(my_loa)]))   # lignes consecutives d'une meme question
taches_analyse <- lapply(split(seq_len(nrow(my_loa)), blocs_loa), function(k) {
  loa_q <- my_loa[k, , drop = FALSE]
  list(loa = loa_q, data = analyse_data[, intersect(colnames(analyse_data), colonnes_question(loa_q$analysis_var[1], loa_q$analysis_type[1])), drop = FALSE])
})
analyser_question <- function(t) {
  plan_q <- suppressWarnings(srvyr::as_survey_design(t$data))
  analysistools::create_analysis(plan_q, loa = t$loa, sm_separator = "/")$results_table
}
environment(analyser_question) <- globalenv()   # envoyee aux processus sans l'environnement du script (classeur, donnees)
# Mali (vitesse, 3e etape) : les questions sont independantes -> reparties entre plusieurs processus R (PROCESSUS_ANALYSE,
# scripts/parametres_mli.R). Meme fonction create_analysis(), memes donnees, resultats remis dans l'ordre de la loa :
# resultats identiques. Windows : processus R separes (PSOCK) ; Linux (shinyapps.io) : processus copies (fork).
# En cas d'echec (serveur qui interdit les processus), repli sur un seul processus.
n_proc_analyse <- if (PROCESSUS_ANALYSE >= 1) PROCESSUS_ANALYSE else {
  pc <- suppressWarnings(parallel::detectCores(logical = FALSE)); if (is.na(pc)) 1 else max(1, min(6, pc - 1)) }
n_proc_analyse <- min(n_proc_analyse, length(taches_analyse))
t_analyse <- Sys.time(); res_analyse <- NULL
if (n_proc_analyse > 1) {
  res_analyse <- tryCatch({
    if (.Platform$OS.type == "unix") {
      r <- parallel::mclapply(taches_analyse, analyser_question, mc.cores = n_proc_analyse, mc.preschedule = FALSE)
      err <- vapply(r, function(z) inherits(z, "try-error") || is.null(z), logical(1))
      if (any(err)) stop(if (inherits(r[[which(err)[1]]], "try-error")) as.character(r[[which(err)[1]]]) else "resultat vide")
      r
    } else {
      cl <- parallel::makePSOCKcluster(n_proc_analyse)
      tryCatch({
        parallel::clusterEvalQ(cl, { suppressMessages({ library(dplyr); library(srvyr); library(analysistools) }); NULL })
        parallel::parLapplyLB(cl, taches_analyse, analyser_question)
      }, finally = parallel::stopCluster(cl))
    }
  }, error = function(e) {
    cat("  (analyse en parallele impossible : ", conditionMessage(e), " - analyse sur un seul processus)\n", sep = "")
    n_proc_analyse <<- 1
    NULL
  })
}
if (is.null(res_analyse)) res_analyse <- lapply(taches_analyse, analyser_question)
my_results <- list(results_table = do.call(rbind, res_analyse))
cat("  analyse descriptive : ", length(taches_analyse), " calculs (", n_distinct(my_loa$analysis_var), " questions, ensemble et cercles), ", n_proc_analyse, " processus, ",
    round(as.numeric(difftime(Sys.time(), t_analyse, units = "secs"))), " s\n", sep = "")

# format_analysis_results() lit les libelles DIRECTEMENT depuis survey/choices (pas besoin de
# create_label_dictionary()/add_label_columns_to_results_table() ni de pivot_wider() sur les libelles -
# elle construit les lignes en iterant par analysis_var technique, donc jamais de collision entre deux
# variables qui partageraient le meme libelle). kobo_choices n'a qu'une colonne "label" generique (pas
# de suffixe de langue), kobo_survey n'a que "label::french" (pas de version anglaise dans cet outil) :
# harmonisees ici sous le nom "label" (copie locale de kobo_survey, ne touche pas l'original utilise
# ailleurs dans ce script) pour que label_col="label" designe la meme colonne dans les deux feuilles,
# comme l'exige format_analysis_results() (voir scripts/format_results.R).
kobo_survey_label <- kobo_survey %>% select(-q_type, -list_name) %>% rename(label = `label::french`)
# prix standardises (<article>_price_item) : champs calculate sans libelle dans l'outil -> la feuille affichait le
# nom technique (« rice_price_item »). Libelle tire du fichier de parametres ; la statistique est la mediane de
# TOUS les prix releves (region / ensemble), differente de la mediane des medianes des cercles des autres feuilles.
k_art <- match(kobo_survey_label$name, meb_params$articles$variable)
sans_lib <- !is.na(k_art) & (is.na(kobo_survey_label$label) | !nzchar(trimws(kobo_survey_label$label)))
kobo_survey_label$label[sans_lib] <- paste0("Prix - ", meb_params$articles$libelle[k_art[sans_lib]], " (XOF par ",
  meb_params$articles$unite_prix[k_art[sans_lib]], ") : médiane de tous les prix relevés")

analyse_tmp_path <- tempfile(fileext = ".xlsx")
format_analysis_results(
  results_table = my_results$results_table,
  survey        = kobo_survey_label,
  choices       = kobo_choices,
  output_path   = analyse_tmp_path,
  label_col     = "label",
  sheet_name    = "Analyse",
  group_order   = ordre_cercles$admin2_label,
  group_labels  = setNames(paste0(ordre_cercles$admin2_label, "\n(", ordre_cercles$admin1_label, ")"), ordre_cercles$admin2_label)
)
wb_analyse <- wb_load(analyse_tmp_path)
wb_final <- wb_clone_worksheet(wb_final, old = "Analyse", new = "Analyse", from = wb_analyse)
unlink(analyse_tmp_path)
n_admin2 <- n_distinct(my_loa$group_var[!is.na(my_loa$group_var)])
cat("  ..OK (", n_distinct(my_loa$analysis_var), " variables, national + ", n_admin2, " niveau(x) de desagregation)\n", sep = "")

################################################################################
# "Checklist_Data_Analysis" - feuille "CHECKLIST_Data_Cleaning" du MODELE de checklist (fichier
# ressources/Checklist-Template_..._FRENCH.xlsx), clonee telle quelle (vierge, pas l'auto-evaluation
# deja remplie par le script de nettoyage) sous un nouveau nom - demande utilisateur : "Checklist_Data_
# Analysis" plutot que le nom complet du fichier modele (limite Excel de 31 caracteres pour un nom
# d'onglet, largement depassee par le nom du fichier).
CHECKLIST_TEMPLATE_FILE <- Sys.getenv("checklist_template")
if (nzchar(CHECKLIST_TEMPLATE_FILE) && file.exists(CHECKLIST_TEMPLATE_FILE)) {
  cat("\n- AJOUT de la feuille \"Checklist_Data_Analysis\" (auto-evaluation pre-remplie) ...\n")
  wb_checklist_template <- wb_load(CHECKLIST_TEMPLATE_FILE)
  wb_final <- wb_clone_worksheet(wb_final, old = "CHECKLIST_Data_Cleaning", new = "Checklist_Data_Analysis",
                                 from = wb_checklist_template)

  # pre-remplissage de la colonne A ("Checks (y/n/na)") - demande utilisateur : "precompilee comme
  # CHECKLIST_Data_Cleaning". Les memes numeros de ligne/libelles que CHECKLIST_Data_Cleaning (feuille
  # clonee a l'identique du modele ci-dessus) recoivent les MEMES valeurs y/n/na que
  # fill_checklist_data_cleaning() (voir rca_jmmi_cleaning/scripts/fonctions_nettoyage.R, ~lignes
  # 1888-1945) : ces normes minimales restent valables telles quelles a ce stade car le classeur d'analyse
  # final reprend integralement les feuilles deja verifiees au nettoyage (Données nettoyées, cleaning_log,
  # deletion_log, ...), inchangees. Traduction directe en openxlsx2 (wb_add_data) de la version openxlsx
  # (writeData) du script de nettoyage - meme fonction, wb_final etant ici un objet openxlsx2.
  set_check_analysis <- function(row, value) {
    wb_final <<- wb_add_data(wb_final, "Checklist_Data_Analysis", x = value,
                             start_row = row, start_col = 1, col_names = FALSE)
  }
  # Documentation, Transparence et Reproductibilite
  for (r in 7:14) set_check_analysis(r, "y")
  set_check_analysis(15, "na"); set_check_analysis(16, "na")
  set_check_analysis(18, "y"); set_check_analysis(19, "y")
  set_check_analysis(21, "na"); set_check_analysis(22, "y")
  # Qualite et Exactitude des Donnees
  for (r in c(27:34, 36:42)) set_check_analysis(r, "y")
  set_check_analysis(50, "na"); set_check_analysis(51, "na")
  # Verification du Nettoyage des Donnees
  for (r in 46:49) set_check_analysis(r, "y")
  # Points supplementaires
  set_check_analysis(55, "y"); set_check_analysis(56, "na")
  for (r in 57:59) set_check_analysis(r, "y")
  set_check_analysis(61, "y"); set_check_analysis(62, "y"); set_check_analysis(63, "y")
  set_check_analysis(64, "na"); set_check_analysis(65, "y")
  cat("  ..OK\n")
}

################################################################################
# "meb_composition" (Mali) - composition du panier alimentaire par zone du CWG : article, quantite par
# personne et par mois, unite du prix, et couverture des prix ce mois-ci (cercles de la zone ou l'article a au moins 3 prix : mesure localement pour le MEB).
################################################################################
cat("\n- CONSTRUCTION du tableau de reference \"meb_composition\" ...\n")
zones_presentes <- sort(unique(meb_res$cercles$zone_cwg))
composition_meb <- bind_rows(lapply(zones_presentes, function(zn) {
  ct <- meb_res$cercles %>% filter(zone_cwg == zn) %>% slice(1)
  cercles_zone <- meb_res$cercles$admin2_code[meb_res$cercles$zone_cwg == zn]
  basket_lines(meb_params, ct$cereale, ct$tubercule) %>%
    mutate(`Zone du CWG` = zn, `Régions` = paste(sort(unique(meb_params$zones$region[meb_params$zones$zone_cwg == zn])), collapse = ", "),
           Article = lbl_item(sub("_price_item$", "", variable)),
           `Cercles avec au moins 3 prix ce mois-ci` = vapply(variable, function(v) sum(meb_res$medianes_cercle$admin2_code %in% cercles_zone & meb_res$medianes_cercle$variable == v & meb_res$medianes_cercle$local), integer(1)),
           `Cercles de la zone` = length(cercles_zone))
})) %>% transmute(`Zone du CWG`, `Régions`, Groupe = groupe, Article, Variable = variable,
                  `Quantité par personne et par mois` = quantite_par_personne_mois, `Unité du prix` = unite,
                  `Cercles avec au moins 3 prix ce mois-ci`, `Cercles de la zone`)   # colonne Source retiree (demande utilisateur, 04/12/2026)
names(composition_meb)[8] <- paste0("Cercles avec au moins ", meb_params$min_prix, " prix ce mois-ci")   # seuil du fichier de parametres
wb_final <- wb_add_worksheet(wb_final, "meb_composition")
wb_final <- wb_add_data(wb_final, "meb_composition", composition_meb)
wb_final <- wb_add_font(wb_final, "meb_composition", dims = wb_dims(rows = 1, cols = 1:ncol(composition_meb)), bold = TRUE)
wb_final <- wb_add_fill(wb_final, "meb_composition", dims = wb_dims(rows = 1, cols = 1:ncol(composition_meb)), color = wb_color(hex = "FFD9D9D9"))
wb_final <- wb_add_numfmt(wb_final, "meb_composition", dims = wb_dims(rows = 2:(nrow(composition_meb) + 1), cols = 6), numfmt = "0.000")
wb_final <- wb_set_col_widths(wb_final, "meb_composition", cols = 1:ncol(composition_meb), widths = c(14, 30, 13, 28, 26, 14, 18, 14, 12))
wb_final <- wb_freeze_pane(wb_final, "meb_composition", first_active_row = 2)
zone_band <- c("FFFCE9D6", "FFDCE9F5")
for (k in seq_along(zones_presentes)) {
  rows <- which(composition_meb$`Zone du CWG` == zones_presentes[k]) + 1
  wb_final <- wb_add_fill(wb_final, "meb_composition", dims = wb_dims(rows = rows, cols = 1:ncol(composition_meb)), color = wb_color(hex = zone_band[(k - 1) %% 2 + 1]))
}
no_price <- which(composition_meb[[8]] == 0) + 1
if (length(no_price)) wb_final <- wb_add_font(wb_final, "meb_composition", dims = paste(vapply(no_price, function(x) wb_dims(rows = x, cols = 8), ""), collapse = ","), bold = TRUE, color = wb_color(hex = "FFFF0000"))
cat("  ..OK (", nrow(composition_meb), " lignes, ", length(zones_presentes), " zones du CWG)\n", sep = "")

################################################################################
# "meb_analysis" / "mfs_analysis" - REPLIQUE DU MODELE EXTERNE REACH (voir 07_sample_output_file.xlsx,
# feuilles "meb_analysis"/"mfs_analysis" - demande utilisateur explicite : "look at the meb_analysis and
# mfs_analysis and replicate it exactly"), ajoutees a la toute fin du classeur. 4 niveaux d'agregation
# empiles (admin3/admin2/admin1/admin0) - PAS les libelles Prefecture/Sous-Prefecture/Commune utilises
# ailleurs dans ce classeur, mais les codes/libelles PCode + le mot-cle de niveau attendu par le modele.
# Methodologie d'agregation (demande utilisateur explicite) : "always take the market medians and take
# their median or report the same value if we only have one value" - CHAQUE niveau (admin2/admin1/admin0)
# est calcule INDEPENDAMMENT comme la mediane des valeurs de marche (admin3) qui lui appartiennent,
# JAMAIS en cascade via un niveau intermediaire deja agrege (evite qu'une mediane de mediane de mediane
# ne s'eloigne de la vraie mediane des marches) - voir aggregate_admin_levels() ci-dessous.
################################################################################
cat("\n- CONSTRUCTION des feuilles \"meb_analysis\"/\"mfs_analysis\" (modele externe REACH) ...\n")


# Mali : marche = cercle (admin2). Niveaux empiles : admin2 (cercle, tel quel), admin1 et admin0 = mediane des
# valeurs des cercles qui leur appartiennent (jamais en cascade). Codes P de Bamako recodes vers ceux d'OCHA
# (base HQ) - voir PCODE_RECODE_OCHA dans scripts/parametres_mli.R. admin3 (commune) : vide.
admin2_codes <- clean_data %>% distinct(admin1_code, admin1_label, admin2_code, admin2_label)
admin1_codes <- admin2_codes %>% distinct(admin1_code, admin1_label)
recode_ocha <- function(x) ifelse(!is.na(x) & x %in% names(PCODE_RECODE_OCHA), unname(PCODE_RECODE_OCHA[x]), x)
aggregate_admin_levels <- function(cercle_df, value_cols) {
  # jointure sur la paire region + cercle (deux cercles homonymes dans deux regions ne sont pas confondus)
  d2 <- cercle_df %>% left_join(admin2_codes, by = c("admin1_label", "admin2_label"))
  r2 <- d2 %>% mutate(admin_level_aggregation = "admin2") %>% arrange(admin1_label, admin2_label)
  r1 <- d2 %>% group_by(admin1_code) %>% summarise(across(all_of(value_cols), ~median(., na.rm = TRUE)), .groups = "drop") %>%
    left_join(admin1_codes, by = "admin1_code") %>% mutate(admin_level_aggregation = "admin1", admin2_code = NA_character_, admin2_label = NA_character_) %>% arrange(admin1_label)
  r0 <- d2 %>% summarise(across(all_of(value_cols), ~median(., na.rm = TRUE))) %>%
    mutate(admin_level_aggregation = "admin0", admin1_code = NA_character_, admin1_label = NA_character_, admin2_code = NA_character_, admin2_label = NA_character_)
  bind_rows(r2, r1, r0) %>% mutate(admin3_code = NA_character_, admin3_label = NA_character_, admin1_code = recode_ocha(admin1_code), admin2_code = recode_ocha(admin2_code)) %>%
    select(admin_level_aggregation, admin1_code, admin1_label, admin2_code, admin2_label, admin3_code, admin3_label, all_of(value_cols))
}

# "year"/"month" au format impose par le modele (annee en entier, mois en anglais complet) - MOIS/ANNEE
# (utilises partout ailleurs dans ce classeur) sont en francais/texte, traduits ici uniquement pour ces 2
# feuilles.
MOIS_EN_LOOKUP <- c(Janvier = "January", Fevrier = "February", Mars = "March", Avril = "April", Mai = "May",
                    Juin = "June", Juillet = "July", Aout = "August", Septembre = "September",
                    Octobre = "October", Novembre = "November", Decembre = "December")
ANALYSIS_YEAR_INT <- as.integer(ANNEE)
ANALYSIS_MONTH_EN <- unname(MOIS_EN_LOOKUP[MOIS])

# mise en forme commune aux 2 feuilles (demande utilisateur : "format the table nicer with the red first
# row and generally good coloring or bordering ... to distinguish the different level of analysis, do not
# add empty rows") - PAS de ligne vide entre les 4 blocs (admin3/admin2/admin1/admin0, toujours dans cet
# ordre - voir aggregate_admin_levels()) : chaque niveau recoit son propre fond (de plus en plus fonce a
# mesure que le niveau d'agregation monte), et une bordure MOYENNE marque chaque changement de niveau a la
# place d'une ligne separatrice.
style_admin_level_sheet <- function(wb, sheet, df, value_groups = NULL) {
  n_col <- ncol(df)
  last_row <- nrow(df) + 1
  level_col <- df$admin_level_aggregation

  wb <- wb_add_fill(wb, sheet, dims = wb_dims(rows = 1, cols = 1:n_col), color = wb_color(hex = "FFEE5958"))
  wb <- wb_add_font(wb, sheet, dims = wb_dims(rows = 1, cols = 1:n_col), name = "Roboto Condensed", size = 12, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
  wb <- wb_add_cell_style(wb, sheet, dims = wb_dims(rows = 1, cols = 1:n_col), horizontal = "center", vertical = "center", wrap_text = "1")
  wb <- wb_set_row_heights(wb, sheet, rows = 1, heights = 32)

  wb <- wb_add_border(wb, sheet, dims = wb_dims(rows = 1:last_row, cols = 1:n_col), inner_hgrid = "thin", inner_vgrid = "thin")
  wb <- wb_add_font(wb, sheet, dims = wb_dims(rows = 2:last_row, cols = 1:n_col), name = "Segoe UI", size = 11, color = wb_color(hex = "FF262626"))
  wb <- wb_add_cell_style(wb, sheet, dims = wb_dims(rows = 1:last_row, cols = 1:n_col), horizontal = "center", vertical = "center")

  # une teinte differente par niveau (et non des nuances d'une meme couleur) : blanc (commune), bleu clair (cercle),
  # vert clair (region), jaune clair (national)
  level_fills <- c(admin3 = "FFFFFFFF", admin2 = "FFDDEBF7", admin1 = "FFE2EFDA", admin0 = "FFFFF2CC")
  for (lvl in names(level_fills)) {
    rows <- which(level_col == lvl) + 1
    if (length(rows) == 0) next
    wb <- wb_add_fill(wb, sheet, dims = wb_dims(rows = rows, cols = 1:n_col), color = wb_color(hex = level_fills[[lvl]]))
  }
  # ligne nationale (admin0) en gras, meme convention que les autres lignes nationales de ce classeur
  admin0_rows <- which(level_col == "admin0") + 1
  if (length(admin0_rows) > 0) {
    wb <- wb_add_font(wb, sheet, dims = wb_dims(rows = admin0_rows, cols = 1:n_col), name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = "FF262626"))
  }

  # bordure MOYENNE a la 1ere ligne de chaque nouveau bloc de niveau (admin3 -> admin2 -> admin1 -> admin0)
  # - update = TRUE est ESSENTIEL ici (constate empiriquement, teste isolement) : par defaut,
  # wb_add_border() REMPLACE integralement la bordure des cellules touchees par ce qui est explicitement
  # passe dans CET appel (les cotes non passes deviennent vides, quel que soit ce qui avait ete pose par
  # un appel precedent - ex. l'inner_hgrid/inner_vgrid du tableau entier plus haut) ; update = TRUE fusionne
  # au contraire avec la bordure deja presente, ne touchant que les cotes explicitement donnes.
  n3 <- sum(level_col == "admin3"); n2 <- sum(level_col == "admin2")
  n1 <- sum(level_col == "admin1"); n0 <- sum(level_col == "admin0")
  block_starts <- c(2 + n3, 2 + n3 + n2, 2 + n3 + n2 + n1)
  block_starts <- block_starts[c(n2, n1, n0) > 0 & block_starts <= last_row]
  for (br in block_starts) {
    wb <- wb_add_border(wb, sheet, dims = wb_dims(rows = br, cols = 1:n_col), top_border = "medium", update = TRUE)
  }

  # demande utilisateur : bordures plus epaisses autour de chaque groupe de colonnes "variables" (meb :
  # local_currency / eur_xrate_official / usd_xrate_official ; mfs : les scores) - encadre chaque groupe
  # d'une bordure MOYENNE (gauche de sa 1ere colonne, droite de sa derniere), update = TRUE (voir
  # commentaire ci-dessus) pour fusionner avec la grille/bordures deja posees plutot que les remplacer.
  if (!is.null(value_groups)) {
    col_names <- colnames(df)
    for (grp in value_groups) {
      idx <- match(grp, col_names)
      idx <- idx[!is.na(idx)]
      if (length(idx) == 0) next
      wb <- wb_add_border(wb, sheet, dims = wb_dims(rows = 2:last_row, cols = min(idx)), left_border = "medium", update = TRUE)
      wb <- wb_add_border(wb, sheet, dims = wb_dims(rows = 2:last_row, cols = max(idx)), right_border = "medium", update = TRUE)
    }
  }

  wb <- wb_freeze_pane(wb, sheet, first_active_row = 2)
  wb <- wb_set_col_widths(wb, sheet, cols = 1:n_col, widths = 18)
  wb
}

# --- meb_analysis --------------------------------------------------------------------------------------
# Mali : panier alimentaire seulement, pour un menage de 5 personnes (le panier non alimentaire n'est pas encore
# calcule : meb_nfi_* et meb_total_* vides). Cercles et national : feuille « Coût médian du MEB alimentaire » ;
# regions : panier regional (mediane des medianes des cercles), comme dans cette feuille.
meb_hq <- function(df) tibble(admin2_label = df$admin2_label, admin1_code = df$admin1_code, admin2_code = df$admin2_code,
  meb_food_local_currency = df$meb_food_menage, meb_nfi_local_currency = NA_real_, meb_total_local_currency = NA_real_,
  meb_food_eur_xrate_official = df$meb_food_menage / EUR_XRATE, meb_nfi_eur_xrate_official = NA_real_, meb_total_eur_xrate_official = NA_real_,
  meb_food_usd_xrate_official = df$meb_food_menage / USD_XRATE, meb_nfi_usd_xrate_official = NA_real_, meb_total_usd_xrate_official = NA_real_)
meb_value_cols <- c("meb_food_local_currency", "meb_nfi_local_currency", "meb_total_local_currency", "meb_food_eur_xrate_official",
                    "meb_nfi_eur_xrate_official", "meb_total_eur_xrate_official", "meb_food_usd_xrate_official", "meb_nfi_usd_xrate_official", "meb_total_usd_xrate_official")

meb_lv <- bind_rows(
  # jointure sur le code du cercle (et non le libelle)
  meb_hq(meb_res$cercles) %>% select(-admin2_label) %>% left_join(admin2_codes %>% select(-admin1_code), by = "admin2_code") %>% mutate(admin_level_aggregation = "admin2"),
  meb_hq(meb_res$regions) %>% select(-admin2_label, -admin2_code) %>% left_join(admin1_codes, by = "admin1_code") %>% mutate(admin_level_aggregation = "admin1", admin2_code = NA_character_, admin2_label = NA_character_),
  meb_hq(meb_res$national) %>% select(-admin2_label, -admin2_code) %>% mutate(admin_level_aggregation = "admin0", admin1_code = NA_character_, admin1_label = NA_character_, admin2_code = NA_character_, admin2_label = NA_character_))
meb_analysis <- meb_lv %>%
  # XOF arrondi a l'unite ; EUR et USD a 2 decimales (229 EUR au lieu de 228,67 sinon)
  mutate(across(all_of(grep("_local_currency$", meb_value_cols, value = TRUE)), ~round(., 0)),
         across(all_of(grep("_xrate_official$", meb_value_cols, value = TRUE)), ~round(., 2)),
         admin3_code = NA_character_, admin3_label = NA_character_,
         admin1_code = recode_ocha(admin1_code), admin2_code = recode_ocha(admin2_code),
         year = ANALYSIS_YEAR_INT, month = ANALYSIS_MONTH_EN, country = PAYS_ISO3, currency_code = DEVISE) %>%
  select(admin_level_aggregation, year, month, country, admin1_code, admin1_label, admin2_code, admin2_label,
         admin3_code, admin3_label, currency_code, all_of(meb_value_cols))

wb_final <- wb_add_worksheet(wb_final, "meb_analysis")
wb_final <- wb_add_data(wb_final, "meb_analysis", meb_analysis, na = "")
meb_value_groups <- list(
  local_currency = grep("_local_currency$", meb_value_cols, value = TRUE),
  eur_xrate_official = grep("_eur_xrate_official$", meb_value_cols, value = TRUE),
  usd_xrate_official = grep("_usd_xrate_official$", meb_value_cols, value = TRUE)
)
wb_final <- style_admin_level_sheet(wb_final, "meb_analysis", meb_analysis, value_groups = meb_value_groups)
cat("  ..OK (meb_analysis :", nrow(meb_analysis), "lignes,", ncol(meb_analysis), "colonnes)\n")

# --- mfs_analysis ---------------------------------------------------------------------------------------
p_commune_mfs <- mfs_raw %>%
  ungroup() %>%
  transmute(
    admin1_label, admin2_label,
    mfs_accessibility_score = mfs_accessibility_pillar_score,
    mfs_availability_score = mfs_availability_pillar_score,
    mfs_affordability_score = mfs_affordability_pillar_score,
    mfs_resilience_score = mfs_resilience_pillar_score,
    mfs_infrastructure_score = mfs_infrastructure_pillar_score,
    mfs_total_score = mfs_score
  )
mfs_value_cols <- setdiff(colnames(p_commune_mfs), c("admin1_label", "admin2_label"))

# classification (mfs_functionality_classification) : uniquement au niveau marche (admin3) - "optional,
# also there is no need to aggregate it at admin1 admin2 and admin0" (modele externe) ; libelles traduits
# en anglais pour correspondre exactement au modele (voir la logique originale/en anglais dans
# calculate_mfs(), scripts/mfs.R : "Categorising outcomes").
MFS_CLASSIF_EN <- setNames(
  c("Full_functionality", "Limited_functionality", "Poor_functionality", "Severe_issues", "Insufficient_data"),
  c(MFS_LVL_FULL, MFS_LVL_LIMITED, MFS_LVL_POOR, MFS_LVL_SEVERE, MFS_LVL_INSUFFICIENT)
)
classif_by_admin3 <- mfs_raw %>% ungroup() %>%
  transmute(admin1_label, admin2_label, mfs_functionality_classification = unname(MFS_CLASSIF_EN[functionality]))

mfs_analysis <- aggregate_admin_levels(p_commune_mfs, mfs_value_cols) %>%
  mutate(across(all_of(mfs_value_cols), ~round(., 0)),  # demande utilisateur : arrondi a l'entier
        year = ANALYSIS_YEAR_INT, month = ANALYSIS_MONTH_EN, country = PAYS_ISO3) %>%
  left_join(classif_by_admin3, by = c("admin1_label", "admin2_label")) %>% mutate(mfs_functionality_classification = case_when(admin_level_aggregation == "admin2" ~ mfs_functionality_classification, admin_level_aggregation == "admin0" ~ unname(MFS_CLASSIF_EN[nat_functionality]), TRUE ~ NA_character_)) %>%
  select(admin_level_aggregation, year, month, country, admin1_code, admin1_label, admin2_code, admin2_label,
        admin3_code, admin3_label, all_of(mfs_value_cols), mfs_functionality_classification)

wb_final <- wb_add_worksheet(wb_final, "mfs_analysis")
wb_final <- wb_add_data(wb_final, "mfs_analysis", mfs_analysis, na = "")
mfs_value_groups <- list(scores = mfs_value_cols)
wb_final <- style_admin_level_sheet(wb_final, "mfs_analysis", mfs_analysis, value_groups = mfs_value_groups)
cat("  ..OK (mfs_analysis :", nrow(mfs_analysis), "lignes,", ncol(mfs_analysis), "colonnes)\n")

################################################################################
# FEUILLE READ_ME (reconstruite par l'analyse) : contexte, objectifs, methodologie, valeurs du cycle, index des feuilles
################################################################################
# Mali (04/12/2026, demande utilisateur) : le READ_ME est reecrit entierement ici plutot que complete. Meme texte que
# le jeu de donnees nettoye (constantes READ_ME_* de scripts/parametres_mli.R, tirees des TdR et du DAP 2026), plus la
# methodologie d'analyse. Ni avertissements (ils restent affiches dans le tableau de bord) ni source des taux de
# change, ni renvoi a un document exterieur au classeur. Periode, partenaires et contacts repris du READ_ME du classeur
# importe (valeurs saisies par l'equipe conservees) ; couverture et nombre d'enquetes recalcules depuis clean_data ;
# descriptions des feuilles du nettoyage reprises de son index. Index des feuilles dans l'ordre final des onglets.
desired_order <- c("READ_ME", "Lisez_moi",
                   "Données nettoyées", "Coût médian du MEB alimentaire", "MEB alimentaire par groupe",
                   "Evolution du MEB alimentaire", "Prix médian par article", "Evolution des prix",
                   "Score de Fonctionnalité", "Analyse",
                   "CHECKLIST_Data_Cleaning", "Checklist_Data_Analysis",
                   "survey", "choices", "raw_data", "clean_data",
                   "cleaning_log", "deletion_log", "variable_tracker",
                   "meb_composition", "meb_analysis", "mfs_analysis")  # demande utilisateur : toujours en tout dernier
cat("\n- READ_ME (contexte, objectifs, methodologie, index des feuilles) ...\n")
readme_sheet_name <- intersect(c("READ_ME", "Lisez_moi"), wb_get_sheet_names(wb_final))[1]
old_rm <- if (is.na(readme_sheet_name)) NULL else tryCatch(wb_to_df(wb_final, sheet = readme_sheet_name, col_names = FALSE), error = function(e) NULL)
val_rm <- function(lib) {
  if (is.null(old_rm) || ncol(old_rm) < 2) return(NULL)
  k <- which(trimws(as.character(old_rm[[1]])) == lib)[1]
  v <- if (is.na(k)) NA else as.character(old_rm[[2]][k])
  if (is.na(v) || !nzchar(trimws(v))) NULL else v
}
desc_nettoyage <- list()
if (!is.null(old_rm) && ncol(old_rm) >= 2) {
  k0 <- which(as.character(old_rm[[1]]) %in% "Onglets")[1]
  if (!is.na(k0) && k0 < nrow(old_rm)) for (k in (k0 + 1):nrow(old_rm)) {
    nm <- as.character(old_rm[[1]][k]); ds <- as.character(old_rm[[2]][k])
    if (!is.na(nm) && nzchar(nm) && !is.na(ds) && nzchar(ds)) desc_nettoyage[[nm]] <- ds
  }
}
dates_cycle <- suppressWarnings(as.Date(substr(as.character(clean_data$date), 1, 10)))
n_panier <- nrow(basket_lines(meb_params, meb_params$zones$cereale[1], meb_params$zones$tubercule[1]))
methode_analyse <- paste0(
  "- Marché = cercle. Prix de chaque article : médiane des prix relevés dans le cercle, à partir de ", meb_params$min_prix,
  " prix ; en dessous, prix de secours (médiane des cercles de la région, puis de la zone du CWG, puis de l'ensemble des marchés). ",
  "Régions et ensemble des marchés : médiane des médianes des cercles.\n",
  "- Panier alimentaire du MEB : panier du CWG, dont la céréale et le tubercule de référence changent avec la zone du CWG ; coût = somme (quantité × prix) par personne et par mois, et pour un ménage de ",
  meb_params$taille_menage, ". Calculé pour un cercle si au moins ", meb_params$min_articles, " des ", n_panier, " articles du panier ont au moins ", meb_params$min_prix,
  " prix ; ensemble des marchés = médiane des coûts des cercles. Quantités provisoires, en cours de validation par le CWG.\n",
  "- Score de fonctionnalité des marchés (SFM) : méthode REACH, cinq dimensions notées sur 100 (accessibilité 25, disponibilité 30, abordabilité 15, résilience 20, infrastructures 10), par cercle ; classification provisoire, publiée après deux cycles pilotes.\n",
  "- Analyse descriptive : toutes les questions, pour l'ensemble des marchés et pour chaque cercle, sans pondération (part des commerçants ayant donné chaque réponse ; médiane ou moyenne pour les valeurs numériques).\n",
  "- Montants en euros et en dollars US aux taux ci-dessous. Évolution d'un mois à l'autre seulement quand le classeur d'analyse du mois précédent est importé.")
sections_rm <- readme_sections_nettoyage(
  collection_start = format(min(dates_cycle, na.rm = TRUE)), collection_end = format(max(dates_cycle, na.rm = TRUE)),
  admin1_covered = clean_data$admin1_label, admin2_covered = clean_data$admin2_label, partners_covered = character(0),
  final_survey_count = nrow(clean_data), eur_xrate = EUR_XRATE, usd_xrate = USD_XRATE, methode_analyse = methode_analyse,
  periode = val_rm("Période de collecte"),
  partenaires = { p <- val_rm("Partenaires participants"); if (is.null(p)) "Coordonné par REACH avec le Cash Working Group (CWG)." else p },
  contacts = val_rm(READ_ME_LIB_CONTACTS))

ANALYSIS_SHEET_DESCRIPTIONS <- list(
  "READ_ME" = "Cette feuille.",
  "Checklist_Data_Analysis" = "Auto-évaluation des normes minimales, reprise à l'étape d'analyse - remplie automatiquement pour les vérifications que le script peut certifier, le reste à compléter par le réviseur.",
  "Données nettoyées" = "Copie de clean_data (mêmes données et mise en forme), codes de réponse remplacés par leurs libellés ; colonnes de prix individuels et de prix en euros/dollars masquées (détaillées dans les feuilles de prix et du MEB).",
  "Coût médian du MEB alimentaire" = paste0("Coût du panier alimentaire du MEB, par cercle, par région et pour l'ensemble des marchés, par personne et pour un ménage de ", meb_params$taille_menage, ", en XOF, euros et dollars US. Le panier dépend de la zone du CWG (céréale et tubercule de référence). Règles de calcul sous le tableau."),
  "MEB alimentaire par groupe" = "Mêmes lignes, coût par groupe d'aliments (céréales, tubercules, légumineuses, viande, poisson, œufs, lait, légumes, fruits, huile, sucre), en XOF par personne et par mois.",
  "Evolution du MEB alimentaire" = if (isTRUE(evo_done)) paste0("Évolution du coût par personne depuis ", lab_prev, ", par cercle, par région et pour l'ensemble des marchés.") else NULL,
  "Prix médian par article" = paste0("Prix médian des 28 articles, par cercle (marché) et pour l'ensemble des marchés (médiane des médianes des cercles avec au moins ", PRIX_ITEM_MIN_OBS, " prix), en XOF par unité standard ; ligne de l'ensemble aussi en euros et en dollars US. Médiane du cercle à partir de ", PRIX_ITEM_MIN_OBS, " prix ; en dessous, prix de secours comme pour le MEB : fond rose = 1 à ", PRIX_ITEM_MIN_OBS - 1, " prix dans le cercle, texte rouge = aucun prix ; n.c. : article non collecté dans la région."),
  "Evolution des prix" = if (isTRUE(evo_prix_done)) paste0("Évolution du prix médian de chaque article depuis ", lab_prev, ", pour l'ensemble des marchés et pour chaque cercle (rouge : hausse de plus de 10 % ; orange : 5 à 10 % ; bleu : baisse de 5 % ou plus ; gris : prix de secours dans l'un des deux mois).") else NULL,
  "Score de Fonctionnalité" = "Score de Fonctionnalité des Marchés (SFM), par cercle et pour l'ensemble des marchés (médiane des scores des cercles). Classification provisoire, publiée après deux cycles pilotes.",
  "Analyse" = "Analyse descriptive de l'ensemble du questionnaire : ensemble des marchés (colonne Total) et une colonne par cercle, rangés par région.",
  "meb_composition" = paste0("Composition du panier alimentaire par zone du CWG (articles, quantités par personne et par mois, unité du prix) et nombre de cercles de la zone où chaque article a au moins ", meb_params$min_prix, " prix ce mois-ci."),
  "meb_analysis" = paste0("MEB au format standard REACH, empilé par niveau (admin2 = cercle, admin1, admin0), ménage de ", meb_params$taille_menage, " personnes, en XOF (arrondi à l'unité), euros et dollars US (2 décimales). Panier alimentaire seulement : colonnes non alimentaires et totales vides pour l'instant. Codes de Bamako : ML20 / ML2001."),
  "mfs_analysis" = "Score de Fonctionnalité des Marchés au format standard REACH, empilé par niveau (admin2 = cercle, admin1, admin0)."
)
ANALYSIS_SHEET_DESCRIPTIONS <- Filter(Negate(is.null), ANALYSIS_SHEET_DESCRIPTIONS)

if (!is.na(readme_sheet_name)) wb_final <- wb_remove_worksheet(wb_final, readme_sheet_name)
RM <- "READ_ME"
wb_final <- wb_add_worksheet(wb_final, RM)
feuilles_index <- c(intersect(desired_order, wb_get_sheet_names(wb_final)), setdiff(wb_get_sheet_names(wb_final), desired_order))
index_rm <- lapply(feuilles_index, function(nm) {
  d <- if (!is.null(ANALYSIS_SHEET_DESCRIPTIONS[[nm]])) ANALYSIS_SHEET_DESCRIPTIONS[[nm]] else desc_nettoyage[[nm]]
  c(nm, if (is.null(d)) "" else d)
})
rm_titre <- paste0(PAYS, " - Initiative conjointe de suivi des marchés (ICSM / JMMI) - Données nettoyées et analyse mensuelle")
rm_sous <- paste0("Collecte de données de ", MOIS_AFFICHE, " ", ANNEE)
cell <- function(r, c) wb_dims(rows = r, cols = c)
wb_final <- wb_add_data(wb_final, RM, rm_titre, dims = cell(1, 1), col_names = FALSE)
wb_final <- wb_add_data(wb_final, RM, rm_sous, dims = cell(2, 1), col_names = FALSE)
for (rr in 1:2) {
  wb_final <- wb_merge_cells(wb_final, RM, dims = cell(rr, 1:2))
  wb_final <- wb_add_fill(wb_final, RM, dims = cell(rr, 1:2), color = wb_color(hex = c("FF818183", "FFD1D3D4")[rr]))
  wb_final <- wb_add_font(wb_final, RM, dims = cell(rr, 1:2), size = 16, bold = TRUE, color = wb_color(hex = c("FFFFFFFF", "FF000000")[rr]))
  wb_final <- wb_add_cell_style(wb_final, RM, dims = cell(rr, 1:2), horizontal = "center", vertical = "center")
}
wb_final <- wb_set_row_heights(wb_final, RM, rows = 1:2, heights = 24)
r <- 3
for (s in sections_rm) {
  wb_final <- wb_add_data(wb_final, RM, s[1], dims = cell(r, 1), col_names = FALSE)
  wb_final <- wb_add_data(wb_final, RM, s[2], dims = cell(r, 2), col_names = FALSE)
  wb_final <- wb_add_font(wb_final, RM, dims = cell(r, 1), bold = TRUE)
  wb_final <- wb_add_cell_style(wb_final, RM, dims = cell(r, 1:2), vertical = "top", wrap_text = "1")
  wb_final <- wb_set_row_heights(wb_final, RM, rows = r, heights = estimate_wrapped_row_height(s[2], col_width_chars = 100))
  r <- r + 1
}
r <- r + 1
wb_final <- wb_add_data(wb_final, RM, "Contenu", dims = cell(r, 1), col_names = FALSE)
wb_final <- wb_merge_cells(wb_final, RM, dims = cell(r, 1:2))
wb_final <- wb_add_fill(wb_final, RM, dims = cell(r, 1:2), color = wb_color(hex = "FF818183"))
wb_final <- wb_add_font(wb_final, RM, dims = cell(r, 1:2), size = 12, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
wb_final <- wb_add_cell_style(wb_final, RM, dims = cell(r, 1:2), horizontal = "center", vertical = "center")
r <- r + 1
wb_final <- wb_add_data(wb_final, RM, t(c("Onglets", "Description")), dims = cell(r, 1:2), col_names = FALSE)
wb_final <- wb_add_fill(wb_final, RM, dims = cell(r, 1:2), color = wb_color(hex = "FFEE5859"))
wb_final <- wb_add_font(wb_final, RM, dims = cell(r, 1:2), size = 14, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
r <- r + 1
for (s in index_rm) {
  wb_final <- wb_add_data(wb_final, RM, s[1], dims = cell(r, 1), col_names = FALSE)
  wb_final <- wb_add_data(wb_final, RM, s[2], dims = cell(r, 2), col_names = FALSE)
  wb_final <- wb_add_font(wb_final, RM, dims = cell(r, 1), bold = TRUE)
  wb_final <- wb_add_cell_style(wb_final, RM, dims = cell(r, 1:2), vertical = "top", wrap_text = "1")
  wb_final <- wb_set_row_heights(wb_final, RM, rows = r, heights = estimate_wrapped_row_height(s[2], col_width_chars = 100))
  r <- r + 1
}
wb_final <- wb_set_col_widths(wb_final, RM, cols = 1:2, widths = c(38, 100))
wb_final <- wb_freeze_pane(wb_final, RM, first_active_row = 3)
cat("  ..OK (", length(sections_rm), " lignes d'introduction, ", length(index_rm), " feuilles dans l'index)\n", sep = "")

################################################################################
# ORDRE FINAL DES FEUILLES ET SAUVEGARDE
################################################################################
# couleur des onglets (demande utilisateur) : rouge = feuille de presentation (READ_ME/Lisez_moi, selon la
# langue du classeur importe) ; vert = feuilles d'ANALYSE ajoutees par ce script (donnees nettoyees + les 5
# feuilles de resultats "principales" - Coût médian du PMAS, Evolution des paniers du PMAS (demande
# utilisateur explicite, ajoutee ici - etait grise auparavant), Prix médian par article, Score de
# Fonctionnalité, Analyse - "Composition du PMAS" reste grise, non citee par l'utilisateur) ; gris = tout
# le reste (checklists, feuilles techniques du nettoyage : survey, choices, raw_data, clean_data,
# cleaning_log, deletion_log, variable_tracker). Rouge/vert reprennent des couleurs deja utilisees ailleurs
# dans ce classeur (FFEE5958 = rouge corail des en-tetes de tableau, FFBFBFBF = gris des lignes
# separatrices) pour rester coherent visuellement ; vert = vert standard Office (aucun vert n'est deja
# utilise ailleurs dans ce classeur).
# IMPORTANT : ceci doit s'executer AVANT wb_set_order() ci-dessous - constate empiriquement, wb_set_order()
# change l'ordre renvoye par wb_get_sheet_names() mais PAS l'ordre physique de la liste wb$worksheets ;
# apres un reordonnancement, match(nom, wb_get_sheet_names(wb)) pointe donc vers le mauvais element de
# wb$worksheets (les couleurs se retrouvent sur les mauvais onglets). Avant tout reordonnancement, les deux
# ordres coincident encore (chaque feuille vient d'etre ajoutee dans l'ordre), donc l'association nom <->
# indice physique est fiable ici.
TAB_COLOR_RED   <- "FFEE5958"
TAB_COLOR_GREEN <- "FF00B050"
TAB_COLOR_GREY  <- "FFBFBFBF"
tab_sheets_red   <- c("READ_ME", "Lisez_moi")
tab_sheets_green <- c("Coût médian du MEB alimentaire", "MEB alimentaire par groupe", "Evolution du MEB alimentaire", "Prix médian par article",
                      "Evolution des prix", "Score de Fonctionnalité", "Analyse", "Données nettoyées")

set_tab_color <- function(wb, sheet_name, hex) {
  idx <- match(sheet_name, wb_get_sheet_names(wb))
  if (!is.na(idx)) wb$worksheets[[idx]]$sheetPr <- sprintf('<sheetPr><tabColor rgb="%s"/></sheetPr>', hex)
  wb
}
for (sn in wb_get_sheet_names(wb_final)) {
  hex <- if (sn %in% tab_sheets_red) TAB_COLOR_RED else if (sn %in% tab_sheets_green) TAB_COLOR_GREEN else TAB_COLOR_GREY
  wb_final <- set_tab_color(wb_final, sn, hex)
}

# ordre des onglets : desired_order, defini avec le READ_ME (plus haut)
current_sheets <- wb_get_sheet_names(wb_final)
final_order <- intersect(desired_order, current_sheets)
final_order <- c(final_order, setdiff(current_sheets, final_order))  # garde-fou : n'oublie aucune feuille
wb_final <- wb_set_order(wb_final, match(final_order, current_sheets))
# Mali : les feuilles copiees de l'outil Kobo et des checklists arrivent marquees « selectionnees » : Excel
# ouvrait alors le classeur avec 4 onglets groupes (une saisie dans l'un modifiait les autres). Le classeur
# s'ouvre maintenant sur READ_ME, seul onglet selectionne.
wb_final <- wb_set_active_sheet(wb_final, "READ_ME")
wb_final <- wb_set_selected(wb_final, "READ_ME")
# openxlsx2 ecrit l'onglet actif d'apres la position INTERNE de la feuille, pas d'apres l'ordre des onglets fixe par
# wb_set_order() : READ_ME etant reconstruit (ajoute en dernier), Excel ouvrait mfs_analysis groupe avec READ_ME.
# L'onglet actif est donc remis a la position de READ_ME dans l'ordre affiche.
wb_final$workbook$bookViews <- gsub('activeTab="[0-9]+"', paste0('activeTab="', match("READ_ME", final_order) - 1L, '"'), wb_final$workbook$bookViews)

output_dir <- Sys.getenv("output_dir")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
mois_slug <- if (nzchar(MOIS)) MOIS else "mois"
annee_slug <- if (nzchar(ANNEE)) ANNEE else format(Sys.Date(), "%Y")
# nom de fichier demande par l'utilisateur : "REACH_CAR_Analyse_JMMI_<Mois>-<Annee>.xlsx" (mois/annee
# detectes automatiquement depuis les donnees, voir get_assessment_period_from_data() plus haut - pas
# de date du jour dans le nom, contrairement a l'ancien format).
out_path <- file.path(output_dir, paste0(PREFIXE_ANALYSE, mois_slug, "-", annee_slug, ".xlsx"))
wb_save(wb_final, out_path, overwrite = TRUE)
# Mali : openxlsx2 declare les fils de discussion (« threaded comments ») des feuilles survey/choices sans la
# partie « persons » : Excel refusait d'ouvrir le classeur d'analyse. Voir scripts/reparer_xlsx.R.
source("scripts/reparer_xlsx.R", local = TRUE)
if (strip_threaded_comments(out_path)) cat("  ..fils de discussion Excel des feuilles survey/choices retires (classeur lisible par Excel)\n")
cat("\n--> Classeur d'analyse complet exporte :", out_path, "\n")

################################################################################
# PAGE DE SYNTHESE MENSUELLE (HTML) - scripts/synthese.R
################################################################################
# Produite apres le classeur : une erreur ici ne l'empeche jamais (avertissement seulement).
synthese_path <- file.path(output_dir, paste0(PREFIXE_SYNTHESE, mois_slug, "-", annee_slug, ".html"))
tryCatch({
  source("scripts/synthese.R", local = TRUE)
  etat_fr <- c(calcule = "calculé", prudence = "à interpréter avec prudence", insuffisant = "données insuffisantes", non_calcule = "non calculé (prix manquant)")
  lg <- function(df, sh) tryCatch(wb_to_df(wb_final, sheet = sh), error = function(e) NULL)
  cl_log <- lg(wb_final, "cleaning_log"); dl_log <- lg(wb_final, "deletion_log")
  txt_cl <- if (!is.null(cl_log)) paste(cl_log$issue, cl_log$feedback) else character(0)
  types_autre <- c("Recoding other response", "Rewriting other response", "Removing other response")
  n_auto <- sum(grepl("Convertie automatiquement", txt_cl)); n_recalc <- sum(grepl("^Valeur recalculee", cl_log$issue))
  n_autre <- if (!is.null(cl_log)) sum(cl_log$change_type %in% types_autre & grepl("other|autre", cl_log$variable) & !grepl("/", cl_log$variable)) else 0
  n_equipe <- if (!is.null(cl_log)) sum(cl_log$change_type %in% c("change_response", "blank_response") & !grepl("Valeur recalculee|Colonne du choix|Convertie automatiquement|0 jour", txt_cl)) else 0
  n_supp <- if (!is.null(dl_log)) nrow(dl_log) else NA; n_refus <- if (!is.null(dl_log)) sum(grepl("consentement", dl_log$reason_deletion, ignore.case = TRUE)) else NA
  detail_secours <- meb_res$detail %>% filter(source != "local") %>% group_by(admin2_code) %>%
    summarise(manques = paste0(lbl_item(sub("_price_item$", "", variable)), " (", coalesce(n_prix, 0L), ")", collapse = ", "), .groups = "drop")
  surveiller <- meb_res$cercles %>% filter(statut != "calcule") %>% left_join(detail_secours, by = "admin2_code") %>%
    arrange(match(statut, c("non_calcule", "insuffisant", "prudence")), admin1_label) %>%
    transmute(`Région` = admin1_label, Cercle = admin2_label, `État` = unname(etat_fr[statut]),
              `Articles avec assez de prix` = paste0(n_articles_locaux, "/", n_articles_panier), `Articles sous le seuil (nombre de prix)` = manques)
  sfm_ordre <- c(MFS_LVL_FULL, MFS_LVL_LIMITED, MFS_LVL_POOR, MFS_LVL_SEVERE, MFS_LVL_INSUFFICIENT)
  sfm_coul <- setNames(vapply(sfm_ordre, function(k) { f <- MFS_CATEGORY_STYLES[[k]]$fill; if (is.null(f)) "#c2c2c2" else paste0("#", substr(f, 3, 8)) }, ""), sfm_ordre)
  sfm_txt <- setNames(ifelse(sfm_ordre %in% c(MFS_LVL_SEVERE, MFS_LVL_FULL), "#ffffff", "#0b0b0b"), sfm_ordre)
  carte_reg <- if (file.exists("ressources/MLI_regions_svg.csv")) read.csv("ressources/MLI_regions_svg.csv", encoding = "UTF-8", stringsAsFactors = FALSE) else NULL
  # chefs-lieux des cercles (un point par cercle sur les cartes du MEB et du SFM)
  points_cer <- if (file.exists("ressources/MLI_cercles_svg.csv")) read.csv("ressources/MLI_cercles_svg.csv", encoding = "UTF-8", stringsAsFactors = FALSE) else NULL
  # SFM par cercle (valeurs non arrondies : la page arrondit a l'affichage, et le surlignage « sous la moitié du
  # maximum » suit exactement la regle de classification)
  codes_cer <- clean_data %>% distinct(admin1_label, admin2_label, admin2_code) %>% filter(!is.na(admin2_label)) %>% distinct(admin1_label, admin2_label, .keep_all = TRUE)
  sfm_syn <- mfs_raw %>% ungroup() %>% left_join(codes_cer, by = c("admin1_label", "admin2_label")) %>%
    transmute(admin2_code, region = admin1_label, cercle = admin2_label, acc = mfs_accessibility_pillar_score, dis = mfs_availability_pillar_score,
              abo = mfs_affordability_pillar_score, res = mfs_resilience_pillar_score, inf = mfs_infrastructure_pillar_score, total = mfs_score, classe = functionality) %>%
    as.data.frame()
  sfm_nat_syn <- with(mfs_national_pillars, list(acc = mfs_accessibility_pillar_score, dis = mfs_availability_pillar_score, abo = mfs_affordability_pillar_score,
                                                 res = mfs_resilience_pillar_score, inf = mfs_infrastructure_pillar_score, total = mfs_score, classe = nat_functionality))
  # libelle d'un article (racine du nom de variable) : fichier de parametres, sinon libelle de la question de disponibilite
  lib_article_syn <- function(stem) {
    l <- unname(art_lbl[stem]); manq <- is.na(l)
    if (any(manq)) { q <- kobo_survey$`label::french`[match(paste0(stem[manq], "_availability_market_item"), kobo_survey$name)]
                     l[manq] <- ifelse(is.na(q), stem[manq], sub("^Q[0-9.]+\\s*", "", q)) }
    l
  }
  fonct_syn <- tryCatch(syn_indicateurs_fonct(clean_mfs, kobo_survey, kobo_choices, lib_article_syn),
                        error = function(e) { avertir("Synthèse : indicateurs de fonctionnalité non calculés (", conditionMessage(e), ")."); NULL })
  # textes d'interpretation : couts par groupe d'aliments (ensemble des marches), prix par cercle, evolutions par cercle
  groupes_syn <- { g <- unlist(meb_res$national[1, grep("^groupe__", names(meb_res$national))]); setNames(as.numeric(g), sub("^groupe__", "", names(g))) }
  prix_syn <- prix_cercles_df %>%
    transmute(niveau, region = admin1_label, cercle = admin2_label, variable, article, unite, n_prix, mediane_cercle, prix, source,
              alimentaire = tolower(as.character(meb_params$articles$alimentaire[match(variable, meb_params$articles$variable)])) %in% c("oui", "true", "vrai", "1")) %>%
    as.data.frame()
  meb_evo_syn <- if (isTRUE(evo_done)) { e <- as.data.frame(evo); data.frame(niveau = e$Niveau, region = e$`Région`, cercle = e$Cercle, prec = e[[5]], cur = e[[6]], evolution = e$`Évolution`) } else NULL
  evo_cer_syn <- if (isTRUE(evo_prix_done)) ev %>% filter(niveau == "cercle") %>% transmute(region = admin1_label, cercle = admin2_label, article, evolution, secours) %>% as.data.frame() else NULL
  dates_col <- suppressWarnings(as.Date(clean_data$date))
  d_syn <- list(
    periode = paste(MOIS_AFFICHE, ANNEE), fichier = basename(out_path), taille = meb_params$taille_menage, eur = EUR_XRATE, usd = USD_XRATE,
    date_debut = format(min(dates_col, na.rm = TRUE), "%d/%m/%Y"), date_fin = format(max(dates_col, na.rm = TRUE), "%d/%m/%Y"),
    n_entretiens = nrow(clean_data), n_supprimes = n_supp, n_cercles = n_distinct(clean_data$admin2_code),
    n_attendus = { ce <- lire_cercles_evalues(); if (is.null(ce)) NA_integer_ else nrow(ce) },
    meb_nat = meb_res$national$meb_food_personne,
    n_meb_ok = sum(!is.na(meb_res$cercles$meb_food_personne)), n_meb_prudence = sum(meb_res$cercles$statut == "prudence"),
    n_meb_insuff = sum(meb_res$cercles$statut %in% c("insuffisant", "non_calcule")),
    min_articles = meb_params$min_articles, min_prix = meb_params$min_prix, objectif_prix = meb_params$objectif_prix,
    cercles = meb_res$cercles %>% transmute(admin2_code, region = admin1_label, cercle = admin2_label, cout = meb_food_personne, etat = unname(etat_fr[statut])) %>% as.data.frame(),
    carte = carte_reg, points = points_cer,
    evo = if (isTRUE(evo_prix_done)) setNames(evo_prix_nat, c("article", "unite", "prec", "cur", "evolution")) else NULL,
    lab_prev = if (isTRUE(evo_prix_done)) lab_prev else NA,
    surveiller = surveiller,
    sfm = sfm_syn, sfm_nat = nat_functionality, sfm_nat_score = nat_score, sfm_nat_dims = sfm_nat_syn, sfm_couleurs = sfm_coul, sfm_texte = sfm_txt,
    sfm_niveaux = list(grave = MFS_LVL_SEVERE, mauvaise = MFS_LVL_POOR),
    fonct = fonct_syn,
    groupes = groupes_syn, prix_cercles = prix_syn, meb_evo = meb_evo_syn, evo_cercles = evo_cer_syn,
    nettoyage = c(paste0(syn_n(n_supp), " entretiens supprimés", if (!is.na(n_refus)) paste0(", dont ", n_refus, " sans consentement") else ""),
                  paste0(syn_n(n_equipe), " valeurs corrigées ou vidées par l'équipe de suivi (classeur « suivi à vérifier » et journaux manuels)"),
                  paste0(syn_n(n_auto), " réponses « ne sait pas » (-999) ou sans contenu (RAS…) vidées automatiquement"),
                  paste0(syn_n(n_recalc), " prix ramenés à l'unité standard recalculés après la correction d'un prix ou d'une unité"),
                  paste0(syn_n(n_autre), " réponses « autre » reclassées, réécrites ou supprimées")))
  # maintenance : avec la variable d'environnement MLI_SYNTHESE_RDS (chemin d'un fichier .rds), les donnees de la page
  # sont sauvegardees pour retravailler sa mise en page sans relancer l'analyse :
  # source("scripts/synthese.R"); writeLines(build_synthese_html(readRDS(<fichier>)), "page.html", useBytes = TRUE)
  if (nzchar(Sys.getenv("MLI_SYNTHESE_RDS"))) saveRDS(d_syn, Sys.getenv("MLI_SYNTHESE_RDS"))
  writeLines(build_synthese_html(d_syn), synthese_path, useBytes = TRUE)
  cat("--> Page de synthese exportee :", synthese_path, "\n")
}, error = function(e) avertir("Page de synthèse non produite (le classeur d'analyse est complet) : ", conditionMessage(e)))
