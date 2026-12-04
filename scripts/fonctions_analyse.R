################################################################################
# ICSM MALI (adapte du tableau de bord JMMI RCA) - FONCTIONS PARTAGEES POUR L'ANALYSE MENSUELLE
################################################################################
# Fonctions utilisees par 1_analyse_complete.R : detection automatique de la periode d'evaluation,
# etiquetage du jeu de donnees, generation automatique de la liste d'analyse (LOA) a partir de l'outil
# kobo, et calculs du Panier Minimum de Aliments et Services (PMAS/MEB).
################################################################################

##############################################################################################################
# PERIODE D'EVALUATION (annee/mois)
##############################################################################################################
# Determine l'annee et le mois du cycle directement depuis la colonne "date" du classeur nettoye importe
# (le jour de la visite du marche), plutot que de demander a l'utilisateur de les retaper - cette
# information est deja presente dans le classeur (nom de fichier ET feuille README), la deriver
# directement des donnees est plus fiable qu'un re-parsing du nom de fichier ou du texte libre du README.
# Meme logique que get_assessment_period() dans scripts/fonctions_nettoyage.R du pipeline de nettoyage,
# dupliquee ici (plutot que sourcee depuis l'autre pipeline) pour que ce script d'analyse reste autonome.
get_assessment_period_from_data <- function(df, date_col = "date") {
  mois_fr <- c("Janvier", "Fevrier", "Mars", "Avril", "Mai", "Juin",
              "Juillet", "Aout", "Septembre", "Octobre", "Novembre", "Decembre")

  d <- as.Date(df[[date_col]])
  d <- d[!is.na(d)]
  if (length(d) == 0) {
    stop("Impossible de determiner automatiquement l'annee/le mois du cycle : la colonne '", date_col,
        "' du classeur importe ne contient aucune date valide.")
  }
  # Mali : mois le plus frequent (et non la date la plus ancienne) - quelques entretiens d'essai dates de la fin
  # du mois precedent ne doivent pas changer le mois du cycle ; en cas d'egalite, le plus ancien
  ym <- table(format(d, "%Y-%m"))
  ym <- sort(names(ym)[ym == max(ym)])[1]

  list(
    assessment_month_label = mois_fr[as.integer(substr(ym, 6, 7))],
    assessment_year = substr(ym, 1, 4)
  )
}

##############################################################################################################
# LECTURE DE L'OUTIL KOBO
##############################################################################################################
# feuille "choices" : colonne de libelle "label" ou "label::french" ("label::french" retenue si les deux
# existent) - meme logique que standardise_choices_label() dans scripts/fonctions_nettoyage.R, dupliquee
# ici (plutot que sourcee depuis l'autre pipeline) pour que ce script d'analyse reste autonome.
standardise_choices_label <- function(choices) {
  if (exists("ajouter_colonne_libelle_fr")) choices <- ajouter_colonne_libelle_fr(choices)   # "label::French (fr)" (outil multilingue)
  if ("label::french" %in% names(choices)) {
    choices <- choices %>% select(-any_of("label")) %>% rename(label = `label::french`)
  }
  if (!"label" %in% names(choices)) {
    stop("Feuille \"choices\" de l'outil kobo : aucune colonne \"label\" ni \"label::french\" trouvee.")
  }
  choices
}

##############################################################################################################
# TAUX DE CHANGE DU NETTOYAGE
##############################################################################################################
# taux EUR/XAF et USD/XAF saisis a l'etape "Finale" du nettoyage, relus dans la feuille READ_ME du classeur
# final (ecrits par write_read_me_sheet() dans scripts/fonctions_nettoyage.R - memes libelles, dupliques
# ici pour que ce script d'analyse reste autonome). Renvoie c(eur=, usd=) - NA pour un taux absent (classeur
# nettoye avant l'ajout de ces lignes) ou illisible.
XRATE_README_LABELS <- c(eur = "Taux de change EUR/XOF (XOF pour 1 EUR)",
                         usd = "Taux de change USD/XOF (XOF pour 1 USD)")

read_xrates_from_readme <- function(path) {
  out <- c(eur = NA_real_, usd = NA_real_)
  sheet <- intersect(c("READ_ME", "Lisez_moi"), readxl::excel_sheets(path))[1]
  if (is.na(sheet)) return(out)
  readme <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE, col_types = "text"))
  if (ncol(readme) < 2) return(out)
  for (k in names(XRATE_README_LABELS)) {
    row <- which(trimws(readme[[1]]) == XRATE_README_LABELS[[k]])[1]
    if (!is.na(row)) out[[k]] <- suppressWarnings(as.numeric(readme[[2]][row]))
  }
  out[!is.na(out) & out <= 0] <- NA_real_
  out
}

##############################################################################################################
# ETIQUETAGE (name -> label, code -> label) - "Donnees nettoyees"
##############################################################################################################

# convertit une colonne "calculate"/"integer"/"decimal" en numerique (les select_one/select_multiple
# restent du texte, pour etre recodes en libelles par recode_column_labels() ci-dessous)
convert_column_type <- function(df, col, tool_survey) {
  if (col %in% tool_survey$name) {
    q <- tool_survey[tool_survey$name == col, ]
    if (q$q_type[1] %in% c("calculate", "integer", "decimal")) return(suppressWarnings(as.numeric(df[[col]])))
  }
  df[[col]]
}

# transforme un nom de colonne technique (et son eventuel suffixe "/code" pour les binaires
# select_multiple) en libelle francais lisible - reprend le meme decoupage "/" que le reste du pipeline
# de nettoyage (voir REACH_CAR_JMMI_scripts/rca_jmmi_cleaning)
name2label_question <- function(tool_survey, tool_choices, col) {
  if (str_detect(col, "/")) {
    name <- str_split(col, "/")[[1]][1]
    c_name <- paste0(tail(str_split(col, "/")[[1]], -1), collapse = "/")
  } else {
    name <- col
    c_name <- NA
  }
  if (name %in% tool_survey$name) {
    q <- tool_survey[tool_survey$name == name, ][1, ]
    label <- q$`label::french`
    if (is.na(label) || q$q_type == "note") label <- name
    if (!is.na(c_name)) {
      c_label <- tool_choices$label[tool_choices$list_name == q$list_name & tool_choices$name == c_name]
      label <- if (length(c_label) == 0 || is.na(c_label[1])) label else paste0(label, "/", c_label[1])
    }
  } else {
    label <- col
  }
  label
}

# recode les valeurs d'une question select_one/select_multiple (code -> libelle francais) - les
# colonnes binaires des select_multiple (suffixe "/code") sont laissees telles quelles (0/1), seul le
# NOM de colonne est retraduit en libelle par name2label_question() ci-dessus
recode_column_labels <- function(df, tool_survey, tool_choices) {
  for (col in colnames(df)) {
    if (str_detect(col, "/")) next  # colonne binaire select_multiple : valeur 0/1, pas de recodage
    if (!col %in% tool_survey$name) next
    q <- tool_survey[tool_survey$name == col, ][1, ]
    if (q$q_type != "select_one" || is.na(q$list_name)) next
    choices <- tool_choices %>% filter(list_name == q$list_name) %>% select(name, label)
    df[[col]] <- choices$label[match(as.character(df[[col]]), choices$name)] %>%
      { ifelse(is.na(.) & !is.na(df[[col]]), df[[col]], .) }  # code inconnu -> garder tel quel plutot que perdre l'info
  }
  df
}

# construit le jeu de donnees etiquete ("Donnees nettoyees") : valeurs recodees en libelles + noms de
# colonnes traduits en libelles - a partir du clean_data brut (codes techniques)
build_labeled_dataset <- function(clean_data, kobo_survey, kobo_choices) {
  df <- clean_data
  for (col in colnames(df)) df[[col]] <- convert_column_type(df, col, kobo_survey)
  df <- recode_column_labels(df, kobo_survey, kobo_choices)
  new_names <- vapply(colnames(df), function(col) name2label_question(kobo_survey, kobo_choices, col), character(1))
  colnames(df) <- unname(new_names)
  df
}

##############################################################################################################
# GENERATION AUTOMATIQUE DE LA LISTE D'ANALYSE (LOA)
##############################################################################################################
# Construit la LOA directement depuis l'outil kobo (survey/choices) plutot que depuis un fichier DAP
# maintenu a la main (qui, comme le reste des scripts d'analyse decouverts ce mois-ci, referencait des
# variables qui n'existent plus) - chaque question select_one/select_multiple pertinente de l'outil
# devient une ligne de la LOA, plus une ligne "median" pour chaque variable de `price_vars` (prix des
# articles - absents de l'outil kobo lui-meme, calcules par le nettoyage, voir PRICE_ITEM_CATALOG dans
# 3_analyse_mensuelle.R). Voir analysistools::create_analysis().
# noms des questions telles que nommees dans l'outil kobo (kobo_survey$name) - le pipeline de nettoyage
# les renomme en admin1_code/admin2_code/admin3_code dans clean_data, mais la LOA doit utiliser les noms
# D'ORIGINE puisqu'elle est generee depuis kobo_survey
LOA_EXCLUDE_VARS <- c(
  "admin1", "admin2", "admin3",  # deja representes par admin*_label (le group_var)
  "consent",                      # filtre de nettoyage, pas un indicateur de marche
  "shop_category_other", "infrastructure_shop_other",  # texte libre "autre" - pas de choices a analyser
  "MLI_enumerator_base_so", "MLI_enumerator_id_so"     # Mali : base et numero de l'enqueteur (pas des indicateurs)
)
# Mali : questions techniques des blocs prix (unite standard oui/non, autre unite, tas pese ou non, source de la
# conversion) - servent au calcul du prix normalise, pas a l'analyse ; les exclure allege nettement l'analyse
# descriptive (28 articles x 2 a 4 questions).
LOA_EXCLUDE_PATTERN <- "_std_unit_item$|_other_unit_item$|_tas_weight_known_yn$|_conversion_source_so$"

# chaque variable est desagregee a DEUX niveaux dans la MEME loa (comme dans RCA_JMMI_loa.xlsx, qui
# melange des lignes group_var=NA - passe nationale - et group_var=<niveau choisi> - voir son contenu :
# 124 lignes group_var=NA suivies de 124 lignes group_var="Quelle est la commune?") : la passe nationale
# est placee EN PREMIER pour chaque variable, ce qui fait apparaitre le niveau national en premiere ligne
# du tableau pivote (create_table_group_x_variable() respecte l'ordre des lignes de la loa pour ordonner
# les groupes - constate empiriquement, aucun parametre de tri explicite disponible).
build_loa <- function(kobo_survey, group_var = "admin2_label", level = 0.95, exclude_vars = LOA_EXCLUDE_VARS,
                      price_vars = character(0)) {
  eligible <- kobo_survey %>%
    filter(q_type %in% c("select_one", "select_multiple")) %>%
    filter(!name %in% exclude_vars) %>%
    filter(!str_detect(name, LOA_EXCLUDE_PATTERN)) %>%
    filter(!str_detect(name, "_other(_tx)?$")) %>%  # champs texte libre "si autre, precisez" (type="text" de toute facon, garde-fou)
    distinct(name, .keep_all = TRUE)

  all_vars <- bind_rows(
    tibble(
      analysis_type = if_else(eligible$q_type == "select_one", "prop_select_one", "prop_select_multiple"),
      analysis_var = eligible$name
    ),
    tibble(analysis_type = "median", analysis_var = price_vars)
  )

  grp <- group_var  # copie locale - evite toute ambiguite entre le parametre et la colonne du meme nom cree ci-dessous
  bind_rows(
    all_vars %>% mutate(group_var = NA_character_, level = level),
    all_vars %>% mutate(group_var = grp, level = level)
  )
}

##############################################################################################################
# PANIER DU MEB : voir scripts/meb_mli.R (Mali - panier alimentaire par zone du CWG). Les constantes et fonctions
# du PMAS de la RCA (MEB_*_WEIGHTS, calculate_pmas_by_level()...) ont ete retirees : un seul panier national,
# coute par commune, sans rapport avec le MEB du CWG Mali.
##############################################################################################################

##############################################################################################################
# HAUTEUR DE LIGNE DEPENDANTE DU CONTENU (feuille READ_ME)
##############################################################################################################
# meme logique que estimate_wrapped_row_height() dans scripts/fonctions_nettoyage.R (NETTOYAGE - remplit
# la feuille READ_ME initialement) - dupliquee ici cote ANALYSE (pas de sibling fonctions_nettoyage.R a
# sourcer specifiquement pour cette seule fonction) pour que les lignes ajoutees a la feuille READ_ME
# depuis 3_analyse_mensuelle.R (description des feuilles d'analyse) aient la meme hauteur dependante du
# contenu que les lignes deja remplies par le nettoyage, plutot qu'une hauteur fixe qui detonnerait dans
# le meme tableau.
estimate_wrapped_row_height <- function(text, col_width_chars, line_height = 15, min_height = 15, padding = 6) {
  if (is.na(text) || !nzchar(text)) return(min_height)
  chars_per_line <- max(1, floor(col_width_chars))
  # chaque ligne explicite (\n) est renvoyee a la ligne separement
  n_lines <- sum(pmax(1, ceiling(nchar(strsplit(text, "\n", fixed = TRUE)[[1]]) / chars_per_line)))
  max(min_height, n_lines * line_height + padding)
}
