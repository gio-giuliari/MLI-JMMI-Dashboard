################################################################################
# ICSM MALI (adapte du tableau de bord JMMI RCA) - SUIVI QUOTIDIEN (PENDANT LA COLLECTE)
################################################################################
# ENTREE      : export kobo brut et outil kobo televerses dans le tableau de bord
# SORTIE      : output/1_suivi_couverture_et_prix/MLI_ICSM_<mois>_maj_quotidienne_<horodatage>.xlsx -
#               un seul classeur. Nombre_Prix et Prix_Median (commune en premier, avec les colonnes de
#               contexte region/cercle) sont les feuilles prioritaires, placees en premier/
#               cote a cote, avec un en-tete sur deux lignes (libelle de la question puis nom de
#               colonne) et des bannieres de section entre communes/cercles/regions/
#               national ; Prix_Median a une echelle de couleur rouge (prix eleve) / vert (prix bas)
#               calculee separement pour chaque article. Suivent Resume, Detail et
#               Resume_Partenaire_Zone (style standard, inchange), puis raw_data (jeu de donnees brutes
#               importe, anonymise de la meme maniere que raw_data dans le classeur final - voir
#               2_nettoyage_final.R -, en-tete sur deux lignes), pour retrouver le detail d'une ligne
#               signalee sans devoir rouvrir l'export kobo brut.
# DESCRIPTION : Ne fait AUCUNE verification/nettoyage - uniquement un suivi de la couverture de la
#               collecte (nombre d'enquetes/de prix par commune/partenaire) et des prix medians par
#               article, pour un pilotage au jour le jour.
# OBJECTIF    : Donner a l'equipe une photo rapide de l'avancement de la collecte (ou manque-t-il des
#               prix ? les prix semblent-ils plausibles ?) sans melanger cela avec le nettoyage des
#               donnees, qui se fait entierement a la fin de la collecte (voir 2_nettoyage_final.R).
# CONTEXTE    : A executer autant de fois que necessaire pendant que la collecte est en cours (ex.
#               chaque jour). Remplace l'ancien 1_verification_pendant_collecte.R, qui melangeait ce
#               suivi avec des verifications intermediaires - le projet a ete simplifie pour que toutes
#               les verifications se fassent en une seule fois, a la fin de la collecte.
################################################################################

rm(list=ls())

# chargement des packages, des fonctions et de la liste de variables predefinies
source("scripts/0_configuration.R", local = TRUE)

################################################################################
# CHARGEMENT DU JEU DE DONNEES BRUT
################################################################################

raw_data_all <- read_raw_data(Sys.getenv("raw_dataset")) %>%
  add_admin_org_labels()

# garde-fous (suivi : avertissements, le traitement continue - voir scripts/parametres_mli.R)
n_doublons <- sum(duplicated(raw_data_all$uuid))
if (n_doublons > 0) {
  raw_data_all <- raw_data_all %>% distinct(uuid, .keep_all = TRUE)
  avertir(n_doublons, " enquête(s) en double dans l'export (même identifiant) : elles ne sont comptées qu'une fois.")
}
# copie avant l'exclusion des refus et la mise a vide des -999 : feuille « Enqueteurs » (refus, « ne sait pas »)
raw_data_brut <- raw_data_all
n_sans_consentement <- sum(raw_data_all$consent %in% CONSENT_NO)
if (n_sans_consentement > 0) {
  raw_data_all <- raw_data_all %>% filter(!consent %in% CONSENT_NO)
  avertir(n_sans_consentement, " enquête(s) sans consentement exclue(s) des comptes et des prix médians (à supprimer au nettoyage).")
}
if (nrow(raw_data_all) == 0) {
  arret_garde_fou("Aucune enquête utilisable", "Aucune enquête avec consentement dans le fichier de données brutes.",
                  "Vérifiez l'export Kobo (formulaire, filtres de date), puis réimportez-le.")
}
controler_periode(raw_data_all$date, raw_data_all$uuid, bloquer = FALSE)

#-------------------------------------------------------------------------------
# mois/cycle d'evaluation : derive de la plus ancienne valeur de la variable kobo "date" (le jour de
# la visite du marche), et non d'une valeur codee en dur dans .Renviron, pour que le nom de fichier
# reflete toujours ce qui a ete reellement collecte.
period <- get_assessment_period(raw_data_all, date_col = "date")
assessment_month <- period$assessment_month

#-------------------------------------------------------------------------------
# recuperer les noms des colonnes de prix (utilise par Nombre_Prix et Prix_Median)
items_list <- kobo_survey %>%
  filter(type == "calculate" & str_ends(name, "_price_item")) %>%
  pull(name)

# Mali : -999 = « ne sait pas » (prix saisi, jours) - mis a vide pour ne compter que les vrais prix et ne
# pas fausser les medianes (le nettoyage final fait la meme conversion, journalisee).
for (col in intersect(c(cols_numeric, items_list), colnames(raw_data_all))) {
  v <- suppressWarnings(as.numeric(raw_data_all[[col]]))
  raw_data_all[[col]][!is.na(v) & v == NSP_NUMERIQUE] <- NA
}

################################################################################
# SUIVI DE LA COUVERTURE (nombre d'enquetes/de prix par commune et par partenaire)
################################################################################

# tableau detaille
detail_df <- raw_data_all %>%
  count(admin1_label, admin2_label, admin3_label, organisation_name_label) %>%
  pivot_wider(names_from = organisation_name_label, values_from = n, values_fill = 0) %>%
  rowwise() %>% mutate(Total = sum(c_across(where(is.numeric)))) %>% ungroup() %>%
  bind_rows(summarise(., across(where(is.numeric), sum, na.rm = TRUE), .groups = "drop") %>%
              mutate(admin1_label = "Total", admin2_label = NA, admin3_label = NA))

# tableau resume
summary_df <- raw_data_all %>%
  count(organisation_name_label, name = "nombre_enquetes") %>%
  arrange(desc(nombre_enquetes)) %>%
  bind_rows(tibble(organisation_name_label = "Total", nombre_enquetes = sum(.$nombre_enquetes)))

# nombre de prix par article (commune en premier - voir get_num_prices())
num_prices_df <- get_num_prices(raw_data_all)

# prix median par article (commune en premier - voir get_median_prices())
median_prices_df <- get_median_prices(raw_data_all)

# resume partenaire vs zone
partner_region_summary <- create_partner_region_summary(raw_data_all)

# Mali : en-tetes en francais pour les feuilles Resume, Detail et Resume_Partenaire_Zone
summary_df <- rename(summary_df, Partenaire = organisation_name_label, `Nombre d'enquêtes` = nombre_enquetes)
detail_df <- rename(detail_df, `Région` = admin1_label, Cercle = admin2_label, Commune = admin3_label)
partner_region_summary <- rename(partner_region_summary, Partenaire = organisation_name_label)

# articles collectes dans certaines regions seulement (colonne regions_collecte de la feuille « articles » du
# fichier de parametres, ex. semoule = region de Kidal ML08) : « n.c. » (non collecte) ailleurs, jamais en rouge
regions_collecte <- tryCatch({
  a <- read_excel(FICHIER_PARAMETRES_MEB, sheet = "articles", col_types = "text")
  if (!"regions_collecte" %in% names(a)) list() else {
    a <- a[!is.na(a$regions_collecte) & nzchar(trimws(a$regions_collecte)), ]
    setNames(strsplit(trimws(a$regions_collecte), "[,; ]+"), a$variable)
  }
}, error = function(e) list())
regions_collecte <- regions_collecte[names(regions_collecte) %in% items_list]
code_admin1 <- raw_data_all %>% distinct(admin1_label, admin1_code)
lignes_non_collecte <- function(df, item) {
  lbl <- ifelse(df$niveau_admin %in% c("commune", "cercle"), df$region, ifelse(df$niveau_admin == "region", df$zone, NA_character_))
  a1 <- code_admin1$admin1_code[match(lbl, code_admin1$admin1_label)]
  which(!is.na(a1) & !(a1 %in% regions_collecte[[item]]))
}

# Mali : « Manques_a_combler » (ou relever encore des prix, MEB calculable ?) et « Enqueteurs » (qualite par
# enqueteur) - voir scripts/suivi_qualite.R. Liste des cercles evalues : feuille cercles_evalues du fichier de parametres.
source("scripts/meb_mli.R", local = TRUE)
source("scripts/suivi_qualite.R", local = TRUE)
meb_params_suivi <- read_meb_params(FICHIER_PARAMETRES_MEB)
cercles_evalues <- lire_cercles_evalues()
manques_df <- construire_manques(raw_data_all, intersect(items_list, colnames(raw_data_all)), meb_params_suivi, cercles_evalues, regions_collecte)
enqueteurs_df <- construire_enqueteurs(raw_data_brut, intersect(items_list, colnames(raw_data_brut)), meb_params_suivi, cols_numeric, other_db$name)
cat("--> Manques a combler :", sum(manques_df$`État` != "Complet"), "cercle(s) sur", nrow(manques_df), "avec des prix a relever ;",
    if (is.null(enqueteurs_df)) "pas de colonne d'enqueteur" else paste(nrow(enqueteurs_df), "enqueteur(s),", sum(nzchar(enqueteurs_df$`Points à vérifier`)), "avec des points a verifier"), "\n")
controler_cercles_attendus(raw_data_all$admin2_code, "pour le moment")

# donnees brutes a inclure dans le classeur, anonymisees de la meme maniere que raw_data dans le
# classeur final (voir 2_nettoyage_final.R) - permet de retrouver le detail d'une ligne signalee dans
# Nombre_Prix/Prix_Median sans devoir rouvrir l'export kobo brut.
remove_cols_raw <- c(
  intersect(colnames(raw_data_all), filter(kobo_survey, type %in% c("geopoint"))$name),
  colnames(raw_data_all)[str_detect(colnames(raw_data_all), paste0("^_(", paste(c("gps", filter(kobo_survey, type == "geopoint")$name), collapse = "|"), ")"))], PII_COLS
)
remove_cols_raw <- intersect(remove_cols_raw, colnames(raw_data_all))
raw_data_export <- select(raw_data_all, -all_of(remove_cols_raw))
# "_id" a deja ete renommee "id" dans read_raw_data() si presente - ne renommer "_index" en "id" que
# si ce n'est pas deja le cas, sinon collision si l'export a les deux (voir 2_nettoyage_final.R)
if ("_index" %in% colnames(raw_data_export) && !"id" %in% colnames(raw_data_export)) {
  raw_data_export <- rename(raw_data_export, id = `_index`)
}

################################################################################
# ECRITURE DU CLASSEUR
################################################################################

if (!dir.exists("output/1_suivi_couverture_et_prix")) dir.create("output/1_suivi_couverture_et_prix", recursive = TRUE)
output_file <- paste0("./output/1_suivi_couverture_et_prix/", PREFIXE_SUIVI, assessment_month,
                      "_maj_quotidienne_", format(Sys.time(), "%Y-%m-%d_%Hh%M"), ".xlsx")

wb <- createWorkbook()

# Nombre_Prix et Prix_Median sont les deux feuilles les plus importantes du suivi quotidien (couverture
# et plausibilite des prix) - regroupees cote a cote, en premier dans le classeur. Elles utilisent
# write_priority_sheet() (en-tete standard sur deux lignes - libelle puis nom de colonne - avec des
# bannieres de section entre communes/sous-prefectures/prefectures/national) plutot que
# add_styled_sheet() ; les autres feuilles gardent le style simple habituel.
bannieres_np <- NIVEAU_ADMIN_LABELS
bannieres_np[["cercle"]] <- paste0(bannieres_np[["cercle"]], " - rouge : aucun prix ; orange : 1 à ", MIN_PRIX_MARCHE - 1,
                                   " prix (pas assez pour le MEB, qui en demande ", MIN_PRIX_MARCHE, ") ; jaune : ", MIN_PRIX_MARCHE, " à ", OBJECTIF_PRIX_MARCHE - 1,
                                   " prix (sous l'objectif des TdR : ", OBJECTIF_PRIX_MARCHE, " prix par article et par marché) ; n.c. : article non collecté dans la région")
bannieres_np[["region"]] <- paste0(bannieres_np[["region"]], " - rouge : aucun prix dans la région")
ecrire_manques(wb, manques_df)
np_rows <- write_priority_sheet(wb, "Nombre_Prix", num_prices_df, banner_labels = bannieres_np)
mp_rows <- write_priority_sheet(wb, "Prix_Median", median_prices_df)
ecrire_enqueteurs(wb, enqueteurs_df)
add_styled_sheet(wb, "Resume", summary_df)
add_styled_sheet(wb, "Detail", detail_df)
add_styled_sheet(wb, "Resume_Partenaire_Zone", partner_region_summary)
write_labeled_data_sheet(wb, "raw_data", apply_var_labels(raw_data_export))

worksheetOrder(wb) <- match(
  intersect(c("Manques_a_combler", "Nombre_Prix", "Prix_Median", "Enqueteurs", "Resume", "Detail", "Resume_Partenaire_Zone", "raw_data"), names(wb)),
  names(wb)
)
activeSheet(wb) <- "Manques_a_combler"

# Nombre_Prix (Mali), au niveau du cercle (= le marche) : rouge = aucun prix, orange = 1 a MIN_PRIX_MARCHE - 1 prix (pas assez
# pour le MEB), jaune = MIN_PRIX_MARCHE a OBJECTIF_PRIX_MARCHE - 1 prix (utilisable, sous l'objectif des TdR : 4 prix).
# au niveau commune avec 1 ou 2 prix (le niveau le plus fin, ou combler un manque est le plus urgent).
# cols est recalcule par nom (et non par position fixe) car num_prices_df a aussi des colonnes de
# contexte (zone, prefecture, sous_prefecture, niveau_admin) avant les colonnes d'articles ; rows
# utilise np_rows (renvoye par write_priority_sheet()) car les bannieres de section decalent les
# lignes reelles par rapport a l'ordre des lignes dans num_prices_df.
num_prix_cols <- which(colnames(num_prices_df) %in% items_list)
# Mali : couleurs au niveau du cercle (le marche) uniquement - rouge = aucun prix, jaune = 1 a 3 prix -, et
# rouge pour une region ou le Mali sans aucun prix. Les communes (detail) ne sont pas colorees : avant, les
# ~230 lignes de communes etaient presque toutes rouges et masquaient les vrais manques. Chaque niveau forme
# un bloc de lignes contigu (voir NIVEAU_ADMIN_LABELS) : conditionalFormatting() d'openxlsx s'applique a
# la plage min:max des lignes donnees, d'ou un appel par niveau.
rows_niveau <- function(lvl) np_rows[num_prices_df$niveau_admin == lvl]
if (length(rows_niveau("cercle"))) {
  apply_conditional_formatting("Nombre_Prix", rows = rows_niveau("cercle"), cols = num_prix_cols, rule = "=0", style = "#EE5859")
  if (MIN_PRIX_MARCHE > 1) apply_conditional_formatting("Nombre_Prix", rows = rows_niveau("cercle"), cols = num_prix_cols,
                                                        rule = paste0("=", seq_len(MIN_PRIX_MARCHE - 1)), style = "#F69E61")
  if (OBJECTIF_PRIX_MARCHE > MIN_PRIX_MARCHE) apply_conditional_formatting("Nombre_Prix", rows = rows_niveau("cercle"), cols = num_prix_cols,
                                                                           rule = paste0("=", MIN_PRIX_MARCHE:(OBJECTIF_PRIX_MARCHE - 1)), style = "#f8dd4c")
}
for (lvl in c("region", "national")) {
  if (length(rows_niveau(lvl))) apply_conditional_formatting("Nombre_Prix", rows = rows_niveau(lvl), cols = num_prix_cols, rule = "=0", style = "#EE5859")
}

# « n.c. » (texte : jamais colore) la ou l'article n'est pas collecte (ex. semoule hors de la region de Kidal)
style_nc <- createStyle(fontColour = "#808080", textDecoration = "italic", halign = "center")
for (it in names(regions_collecte)) {
  for (sh in c("Nombre_Prix", "Prix_Median")) {
    df_sh <- if (sh == "Nombre_Prix") num_prices_df else median_prices_df
    rows_sh <- if (sh == "Nombre_Prix") np_rows else mp_rows
    col_it <- which(colnames(df_sh) == it)
    if (length(col_it) != 1) next
    for (i in lignes_non_collecte(df_sh, it)) {
      writeData(wb, sh, "n.c.", startRow = rows_sh[i], startCol = col_it, colNames = FALSE)
      addStyle(wb, sh, style_nc, rows = rows_sh[i], cols = col_it, stack = TRUE)
    }
  }
}

# Prix_Median : echelle de couleur rouge (prix eleve) -> vert (prix bas), calculee separement pour
# chaque article (voir apply_price_color_scale()) pour un reperage visuel immediat sans avoir besoin
# de lire chaque chiffre
prix_cols <- which(colnames(median_prices_df) %in% items_list)
apply_price_color_scale(wb, "Prix_Median", rows = mp_rows, cols = prix_cols)
# prix medians arrondis a l'unite (XOF) avec separateur de milliers
addStyle(wb, "Prix_Median", createStyle(numFmt = "#,##0"), rows = mp_rows, cols = prix_cols, gridExpand = TRUE, stack = TRUE)

saveWorkbook(wb, output_file, overwrite = TRUE)

cat("\n--> Suivi quotidien ecrit dans :", output_file, "\n")
