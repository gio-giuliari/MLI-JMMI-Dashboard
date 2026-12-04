################################################################################
# ICSM MALI - FEUILLES DU PANIER ALIMENTAIRE DU MEB (sourcees par 3_analyse_mensuelle.R)
################################################################################
# Remplace les feuilles PMAS de la RCA (un panier national unique, coute par commune) :
#   "Coût médian du MEB alimentaire"  : cercles, regions, zones du CWG, national ; XOF / EUR / USD ;
#                                        par personne et pour un menage de 5 ; regles de calcul sous le tableau
#   "MEB alimentaire par groupe"      : meme lignes, cout par groupe d'aliments (XOF par personne)
#   "Détail du MEB alimentaire"       : par cercle et par article : quantite, prix, source du prix, cout
#   "Evolution du MEB alimentaire"    : comparaison avec le classeur d'analyse du mois precedent (facultatif)
# Calcul : scripts/meb_mli.R ; parametres : ressources/MLI_parametres_meb.xlsx.
# Objets attendus de 3_analyse_mensuelle.R : clean_data, wb_final, ANNEE, MOIS, EUR_XRATE, USD_XRATE,
# PREVIOUS_INPUT_PATH, PREVIOUS_MOIS.
################################################################################
cat("\n- CALCUL du panier alimentaire du MEB (par zone du CWG) ...\n")
meb_params <- read_meb_params(FICHIER_PARAMETRES_MEB)
price_vars_all <- intersect(meb_params$articles$variable, colnames(clean_data))
clean_meb <- clean_data %>% mutate(across(all_of(price_vars_all), ~ suppressWarnings(as.numeric(.))))
validate_meb_params(meb_params, price_vars_all, unique(clean_meb$admin1_code))
meb_res <- calculate_meb_alimentaire(clean_meb, meb_params, price_vars_all)
art_lbl <- setNames(meb_params$articles$libelle, sub("_price_item$", "", meb_params$articles$variable))
lbl_item <- function(x) ifelse(is.na(x), NA_character_, unname(art_lbl[x]))
TAILLE <- meb_params$taille_menage
cat("  ..", nrow(meb_res$cercles), " cercles, ", nrow(meb_res$regions), " régions, ", nrow(meb_res$zones),
    " zones du CWG ; national : ", format(round(meb_res$national$meb_food_personne), big.mark = " "), " XOF par personne et par mois\n", sep = "")

# garde-fous : cout d'un cercle tres eloigne des autres (prix aberrant laisse au nettoyage, unite mal
# saisie, cercle avec presque tous ses prix empruntes) ou cercle sans cout
med_cercles <- median(meb_res$cercles$meb_food_personne, na.rm = TRUE)
if (is.finite(med_cercles) && med_cercles > 0) {
  ecart <- meb_res$cercles %>% filter(!is.na(meb_food_personne),
                                      meb_food_personne > FACTEUR_ECART_MEB * med_cercles | meb_food_personne < med_cercles / FACTEUR_ECART_MEB)
  if (nrow(ecart)) {
    avertir("Coût du panier très éloigné de la médiane des cercles (", fmt_nombre(round(med_cercles)), " XOF par personne et par mois) : ",
            paste0(ecart$admin2_label, " ", fmt_nombre(round(ecart$meb_food_personne)), " XOF", collapse = " ; "),
            ". Vérifiez les prix de ces cercles dans « Détail du MEB alimentaire » avant de publier.")
  }
}
insuff <- meb_res$cercles %>% filter(statut == "insuffisant")
if (nrow(insuff)) avertir("MEB alimentaire non calculé, données insuffisantes (moins de ", meb_params$min_articles, " articles du panier avec au moins ",
                          meb_params$min_prix, " prix dans le cercle) : ", paste0(insuff$admin2_label, " (", insuff$n_articles_locaux, "/", insuff$n_articles_panier, ")", collapse = ", "), ".")
sans_cout <- meb_res$cercles$admin2_label[meb_res$cercles$statut == "non_calcule"]
if (length(sans_cout)) avertir("Panier non calculé (article sans aucun prix, même de secours) pour : ", paste(sans_cout, collapse = ", "), ".")

BODY_GREY <- "FF262626"
style_header <- function(wb, sh, ncol, height = 46) {
  d <- wb_dims(rows = 1, cols = 1:ncol)
  wb <- wb_add_fill(wb, sh, dims = d, color = wb_color(hex = "FFEE5958"))
  wb <- wb_add_font(wb, sh, dims = d, name = "Roboto Condensed", size = 14, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
  wb <- wb_add_cell_style(wb, sh, dims = d, horizontal = "center", vertical = "center", wrap_text = "1")
  wb_set_row_heights(wb, sh, rows = 1, heights = height)
}
# hauteur de ligne (points) pour qu'un texte renvoye a la ligne soit lu en entier : environ 0,95 caractere par
# unite de largeur de colonne en Segoe UI 11 (mesure sur les captures Excel), 15,5 points par ligne
hauteur_texte <- function(txt, largeur, taille = 11, min_h = 20) {
  cpl <- pmax(8, floor(0.95 * largeur * 11 / taille))
  n <- nchar(ifelse(is.na(txt), "", as.character(txt)))
  pmax(min_h, ceiling(pmax(1, ceiling(n / cpl)) * 15.5 * taille / 11 + 4))
}
NUMFMT_XOF <- "#,##0\\ [$XOF];[Red]#,##0\\ [$XOF]"
NUMFMT_EUR <- "#,##0.00\\ \"€\";[Red]#,##0.00\\ \"€\""
NUMFMT_USD <- "#,##0.00\\ \"$\";[Red]#,##0.00\\ \"$\""

#-------------------------------------------------------------------------------
# "Coût médian du MEB alimentaire"
#-------------------------------------------------------------------------------
MEB_SHEET <- "Coût médian du MEB alimentaire"
meb_rows <- function(df, niveau) {
  out <- tibble(`Année` = ANNEE_NUM, Mois = MOIS_AFFICHE, Pays = PAYS, Niveau = niveau,
         `Région` = df$admin1_label, Cercle = df$admin2_label, `Zone du CWG` = df$zone_cwg,
         `Céréale` = lbl_item(df$cereale), Tubercule = lbl_item(df$tubercule),
         `Coût par personne (XOF)` = df$meb_food_personne, men_xof = df$meb_food_menage,
         `Coût par personne (EUR)` = df$meb_food_personne / EUR_XRATE, men_eur = df$meb_food_menage / EUR_XRATE,
         `Coût par personne (USD)` = df$meb_food_personne / USD_XRATE, men_usd = df$meb_food_menage / USD_XRATE,
         art_loc = ifelse(is.na(df$n_articles_locaux), NA_character_, paste0(df$n_articles_locaux, "/", df$n_articles_panier)),
         Note = df$note)
  # en-tetes « Coût ménage de <taille> » : taille lue dans le fichier de parametres (feuille parametres)
  names(out)[match(c("men_xof", "men_eur", "men_usd"), names(out))] <- paste0("Coût ménage de ", TAILLE, " (", c("XOF", "EUR", "USD"), ")")
  names(out)[names(out) == "art_loc"] <- COL_ART_LOC
  out
}
COL_ART_LOC <- paste0("Articles avec au moins ", meb_params$min_prix, " prix")
meb_statuts <- c(meb_res$cercles$statut, meb_res$regions$statut, meb_res$zones$statut)   # meme ordre que les lignes du corps
nat_df <- meb_rows(meb_res$national, "National"); nat_df$`Région` <- LIBELLE_ENSEMBLE
meb_blocks <- list(meb_rows(meb_res$cercles, "Cercle"), meb_rows(meb_res$regions, "Région"), meb_rows(meb_res$zones, "Zone du CWG"), nat_df)
names(meb_blocks) <- c("CERCLES (marchés évalués)", "RÉGIONS (médiane des médianes des cercles)", "ZONES DU CWG (anciennes régions)", "NATIONAL")
NC_MEB <- ncol(nat_df)
meb_table_all <- bind_rows(meb_blocks)   # reutilise par "meb_analysis" et "Evolution"

wb_final <- wb_add_worksheet(wb_final, MEB_SHEET)
wb_final <- wb_add_data(wb_final, MEB_SHEET, t(colnames(nat_df)), start_row = 1, col_names = FALSE, na = "")
wb_final <- style_header(wb_final, MEB_SHEET, NC_MEB)
r <- 2; banner_rows <- integer(0); body_rows <- integer(0); national_row_r <- NA; body_notes <- character(0)
for (bn in names(meb_blocks)) {
  b <- meb_blocks[[bn]]
  wb_final <- wb_add_data(wb_final, MEB_SHEET, data.frame(bn), start_row = r, start_col = 1, col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, MEB_SHEET, dims = wb_dims(rows = r, cols = 1:NC_MEB)); banner_rows <- c(banner_rows, r); r <- r + 1
  wb_final <- wb_add_data(wb_final, MEB_SHEET, b, start_row = r, col_names = FALSE, na = "")
  if (bn == "NATIONAL") { national_row_r <- r; national_note <- b$Note[1]; wb_final <- wb_merge_cells(wb_final, MEB_SHEET, dims = wb_dims(rows = r, cols = 5:9)) } else { body_rows <- c(body_rows, r:(r + nrow(b) - 1)); body_notes <- c(body_notes, b$Note) }
  r <- r + nrow(b)
}
last_row <- r - 1
wb_final <- wb_add_border(wb_final, MEB_SHEET, dims = wb_dims(rows = 1:last_row, cols = 1:NC_MEB), inner_hgrid = "thin", inner_vgrid = "thin")
wb_final <- wb_add_fill(wb_final, MEB_SHEET, dims = paste(vapply(banner_rows, function(x) wb_dims(rows = x, cols = 1:NC_MEB), ""), collapse = ","), color = wb_color(hex = "FF818183"))
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = paste(vapply(banner_rows, function(x) wb_dims(rows = x, cols = 1), ""), collapse = ","), name = "Roboto Condensed", size = 12, bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
bd <- function(cols) paste(vapply(body_rows, function(x) wb_dims(rows = x, cols = cols), ""), collapse = ",")
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = bd(1:NC_MEB), name = "Segoe UI", size = 11, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = bd(c(10, 11)), name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = bd(c(1:4, 8:16)), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = bd(5:7), horizontal = "left", vertical = "center", indent = 1)
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = bd(17), horizontal = "left", vertical = "center", wrap_text = "1")
# colonne « Articles avec au moins 3 prix » : rouge = MEB non calcule (donnees insuffisantes), ambre = a interpreter avec prudence
for (st in list(list(c("insuffisant", "non_calcule"), "FFFFC7CE", "FF9C0006"), list("prudence", "FFFFEB9C", "FF9C5700"))) {
  rr <- body_rows[meb_statuts %in% st[[1]]]
  if (length(rr)) {
    dd <- paste(vapply(rr, function(x) wb_dims(rows = x, cols = 16), ""), collapse = ",")
    wb_final <- wb_add_fill(wb_final, MEB_SHEET, dims = dd, color = wb_color(hex = st[[2]]))
    wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = dd, name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = st[[3]]))
  }
}
for (k in 0:1) {
  wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = bd(10 + k), numfmt = NUMFMT_XOF)
  wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = bd(12 + k), numfmt = NUMFMT_EUR)
  wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = bd(14 + k), numfmt = NUMFMT_USD)
}
nd <- function(cols) wb_dims(rows = national_row_r, cols = cols)
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = nd(1:NC_MEB), name = "Roboto Condensed", size = 16, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = nd(1:16), horizontal = "center", vertical = "center")
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = nd(17), horizontal = "left", vertical = "center", wrap_text = "1")
# Note de la ligne nationale en texte courant (et non en Roboto 16 gras comme les montants) : lisible en entier
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = nd(17), name = "Segoe UI", size = 10, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = nd(10:11), numfmt = NUMFMT_XOF)
wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = nd(12:13), numfmt = NUMFMT_EUR)
wb_final <- wb_add_numfmt(wb_final, MEB_SHEET, dims = nd(14:15), numfmt = NUMFMT_USD)
wb_final <- wb_add_border(wb_final, MEB_SHEET, dims = nd(1:NC_MEB), top_border = "thick", bottom_border = "thick", left_border = "none", right_border = "none")
LARGEURS_MEB <- c(8, 12, 8, 12, 18, 24, 15, 30, 17, 17, 17, 15, 15, 15, 15, 14, 100)
wb_final <- wb_set_col_widths(wb_final, MEB_SHEET, cols = 1:NC_MEB, widths = LARGEURS_MEB)
wb_final <- wb_set_row_heights(wb_final, MEB_SHEET, rows = 1, heights = 62)   # en-tetes sur 3 lignes
# hauteur de chaque ligne selon la longueur de sa Note (prix de secours, donnees insuffisantes)
wb_final <- wb_set_row_heights(wb_final, MEB_SHEET, rows = body_rows, heights = hauteur_texte(body_notes, LARGEURS_MEB[17]))
wb_final <- wb_set_row_heights(wb_final, MEB_SHEET, rows = national_row_r, heights = max(28, hauteur_texte(national_note, LARGEURS_MEB[17], taille = 10)))
wb_final <- wb_freeze_pane(wb_final, MEB_SHEET, first_active_row = 2)

# regles de calcul, ecrites sous le tableau (chiffres tires du fichier de parametres)
zones_txt <- meb_params$zones %>% distinct(zone_cwg, cereale, tubercule) %>% arrange(zone_cwg) %>%
  mutate(t = paste0(zone_cwg, " : ", lbl_item(cereale), ", ", tolower(lbl_item(tubercule)))) %>% pull(t)
comp_food <- meb_params$composantes %>% filter(secteur == "alimentaire")
fmt_q <- function(v) trimws(formatC(v, format = "f", digits = 2, decimal.mark = ","))
q_viande <- comp_food$quantite_par_personne_mois[comp_food$variable == "beef_meat_price_item"][1]
q_poisson <- comp_food$quantite_par_personne_mois[comp_food$variable == "fish_smoked_price_item"][1]
MEB_EXPLANATION <- c(
  paste0("PROVISOIRE : quantités du panier en cours de validation par le CWG (notamment ", fmt_q(q_viande), " kg de viande et ",
         fmt_q(q_poisson), " kg de poisson par personne et par mois). Les coûts sont nettement plus élevés que le MEB alimentaire du CWG de 2023 (quantités consommées d'une cohorte de l'ENSAN) : ne pas les publier comme MEB avant validation."),
  paste0("1. Panier alimentaire du MEB par zone du CWG : le CWG Mali fixe le panier par ancienne région (9 zones) ; seules la céréale et le tubercule de référence changent d'une zone à l'autre (", paste(zones_txt, collapse = " ; "), "). Chaque région de l'outil est rattachée à sa région d'origine (feuille « zones_cwg » du fichier de paramètres)."),
  paste0("2. Quantités par personne et par mois (2 142 kcal par jour, panier minimal v2, quantité achetée, déchets compris) : ", paste(paste0(lbl_item(sub("_price_item$", "", comp_food$variable)), " ", trimws(formatC(comp_food$quantite_par_personne_mois, format = "fg", digits = 3, decimal.mark = ",")), " ", ifelse(comp_food$unite == "pièce", "pièces", comp_food$unite)), collapse = " ; "), ". Viande et poisson : quantités fixes, issues d'une répartition 60:40 en valeur au prix implicite du poisson (soit ", formatC(q_viande / q_poisson, format = "f", digits = 0), ":1 en poids), les mêmes en ville et en milieu rural ; la part réelle de chacun dans le coût varie donc d'un cercle à l'autre avec les prix. Céréale et tubercule : seule la ligne de la zone entre dans le panier."),
  paste0("3. Marché = cercle : le prix de chaque article est la médiane des prix relevés dans le cercle. Comme dans le tableau de bord de la RCA, un article est « mesuré localement » dans un cercle s'il y a au moins ",
         meb_params$min_prix, " prix (les TdR demandent d'en chercher ", meb_params$objectif_prix, " par article et par marché : c'est l'objectif de collecte suivi chaque jour)."),
  paste0("4. Article avec moins de ", meb_params$min_prix, " prix dans un cercle : prix de secours, dans cet ordre : médiane des médianes des cercles de la région où l'article est mesuré localement, puis de la zone du CWG, puis de l'ensemble des marchés. La source est indiquée dans la colonne Note et dans la feuille « Détail du MEB alimentaire » (avec la médiane locale non utilisée)."),
  paste0("5. Suffisance des données (règle de la RCA : 6 articles sur 9, rapportée aux ", nrow(basket_lines(meb_params, meb_params$zones$cereale[1], meb_params$zones$tubercule[1])),
         " articles du panier) : le MEB alimentaire d'un cercle n'est calculé que si au moins ", meb_params$min_articles, " articles de son panier y sont mesurés localement ; sinon le coût reste vide (« données insuffisantes », en rouge dans la colonne « ", COL_ART_LOC, " »). Avec ",
         meb_params$min_articles, " ou ", meb_params$max_prudence, " articles mesurés localement, ou plus de ", round(100 * meb_params$seuil_emprunt), " % de la valeur en prix de secours : « à interpréter avec prudence » (en ambre)."),
  paste0("6. Coût du panier d'un cercle = somme (quantité × prix) pour une personne et par mois ; ménage = coût par personne × ", TAILLE, " (taille de référence, médiane MSNA 2026). Régions et zones du CWG : même panier, avec la médiane des médianes des cercles où l'article est mesuré localement, et la même règle de suffisance (le CWG coûte lui aussi chaque région avec un prix régional). National : médiane des coûts des cercles calculés, car les paniers diffèrent d'une zone à l'autre."),
  paste0("7. Conversion : coûts en euros et en dollars US aux taux du nettoyage (", fmt_nombre(EUR_XRATE), " XOF pour 1 EUR, parité fixe ; ", fmt_nombre(USD_XRATE), " XOF pour 1 USD, cours de référence de la BCEAO)."),
  "8. Panier non alimentaire : pas encore calculé (quantités et sources en cours d'analyse avec le CWG). Les prix des articles non alimentaires sont dans « Prix médian par article »."
)
if (!is.null(meb_params$reference)) {
  ref <- meb_params$reference
  MEB_EXPLANATION <- c(MEB_EXPLANATION, paste0("9. Pour ordre de grandeur seulement (panier différent) : MEB alimentaire du CWG en 2023, par personne et par mois, prix de septembre 2023 : ",
                                               paste(paste0(ref$zone_cwg, " ", format(as.numeric(ref$meb_alimentaire), big.mark = " "), " XOF"), collapse = " ; "), "."))
}
explain_title_row <- last_row + 3; explain_rows <- explain_title_row + seq_along(MEB_EXPLANATION)
wb_final <- wb_add_data(wb_final, MEB_SHEET, data.frame("Comment le panier alimentaire du MEB est calculé"), start_row = explain_title_row, start_col = 1, col_names = FALSE)
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_title_row, cols = 1), name = "Roboto Condensed", size = 13, bold = TRUE)
for (k in seq_along(MEB_EXPLANATION)) {
  wb_final <- wb_add_data(wb_final, MEB_SHEET, data.frame(MEB_EXPLANATION[k]), start_row = explain_rows[k], start_col = 1, col_names = FALSE)
  wb_final <- wb_merge_cells(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_rows[k], cols = 1:NC_MEB))
}
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_rows, cols = 1), name = "Segoe UI", size = 11)
wb_final <- wb_add_cell_style(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_rows, cols = 1), horizontal = "left", vertical = "center", wrap_text = "1")
wb_final <- wb_set_row_heights(wb_final, MEB_SHEET, rows = explain_rows, heights = hauteur_texte(MEB_EXPLANATION, sum(LARGEURS_MEB), min_h = 22))
wb_final <- wb_add_font(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_rows[1], cols = 1), name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = "FFC00000"))
wb_final <- wb_add_fill(wb_final, MEB_SHEET, dims = wb_dims(rows = explain_rows[1], cols = 1:NC_MEB), color = wb_color(hex = "FFFFF2CC"))
cat("  ..OK (", MEB_SHEET, ")\n", sep = "")

#-------------------------------------------------------------------------------
# "MEB alimentaire par groupe" (XOF par personne et par mois)
#-------------------------------------------------------------------------------
GRP_SHEET <- "MEB alimentaire par groupe"
grp_order <- c("Céréales", "Tubercules", "Légumineuses", "Viande", "Poisson", "Œufs", "Lait", "Légumes", "Fruits", "Huile", "Sucre")
grp_table <- function(df, niveau) {
  out <- tibble(Niveau = niveau, `Région` = df$admin1_label, Cercle = df$admin2_label, `Zone du CWG` = df$zone_cwg)
  for (g in grp_order) out[[g]] <- if (paste0("groupe__", g) %in% names(df)) df[[paste0("groupe__", g)]] else NA_real_
  out[["Total (XOF par personne)"]] <- df$meb_food_personne
  out
}
grp_nat <- grp_table(meb_res$national, "National"); grp_nat$`Région` <- LIBELLE_ENSEMBLE
grp_all <- bind_rows(grp_table(meb_res$cercles, "Cercle"), grp_table(meb_res$regions, "Région"), grp_table(meb_res$zones, "Zone du CWG"), grp_nat)
wb_final <- wb_add_worksheet(wb_final, GRP_SHEET)
wb_final <- wb_add_data(wb_final, GRP_SHEET, grp_all, start_row = 1, na = "")
wb_final <- style_header(wb_final, GRP_SHEET, ncol(grp_all), height = 44)
wb_final <- wb_add_border(wb_final, GRP_SHEET, dims = wb_dims(rows = 1:(nrow(grp_all) + 1), cols = 1:ncol(grp_all)), inner_hgrid = "thin", inner_vgrid = "thin")
wb_final <- wb_add_font(wb_final, GRP_SHEET, dims = wb_dims(rows = 2:(nrow(grp_all) + 1), cols = 1:ncol(grp_all)), name = "Segoe UI", size = 11, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_numfmt(wb_final, GRP_SHEET, dims = wb_dims(rows = 2:(nrow(grp_all) + 1), cols = 5:ncol(grp_all)), numfmt = "#,##0")
wb_final <- wb_add_font(wb_final, GRP_SHEET, dims = wb_dims(rows = nrow(grp_all) + 1, cols = 1:ncol(grp_all)), name = "Roboto Condensed", size = 13, bold = TRUE, color = wb_color(hex = BODY_GREY))
wb_final <- wb_set_col_widths(wb_final, GRP_SHEET, cols = 1:ncol(grp_all), widths = c(12, 28, 24, 15, ifelse(grp_order == "Légumineuses", 15, 12), 20))
wb_final <- wb_freeze_pane(wb_final, GRP_SHEET, first_active_row = 2, first_active_col = 5)
grp_note_r <- nrow(grp_all) + 3
wb_final <- wb_add_data(wb_final, GRP_SHEET, data.frame("Ligne nationale : médiane de chaque groupe sur les cercles, calculée séparément ; la somme des groupes n'est donc pas exactement égale au total national (médiane des coûts totaux des cercles)."), start_row = grp_note_r, start_col = 1, col_names = FALSE)
wb_final <- wb_add_font(wb_final, GRP_SHEET, dims = wb_dims(rows = grp_note_r, cols = 1), name = "Segoe UI", size = 10, italic = TRUE)

#-------------------------------------------------------------------------------
# "Détail du MEB alimentaire" (par cercle et par article)
#-------------------------------------------------------------------------------
DET_SHEET <- "Détail du MEB alimentaire"
det <- meb_res$detail %>%
  left_join(distinct(clean_meb, admin1_code, admin1_label), by = "admin1_code") %>%
  transmute(`Région` = admin1_label, Cercle = admin2_label, `Zone du CWG` = unname(setNames(meb_params$zones$zone_cwg, meb_params$zones$admin1)[admin1_code]),
            Groupe = groupe, Article = lbl_item(sub("_price_item$", "", variable)), Variable = variable,
            `Quantité par personne et par mois` = quantite, `Unité` = meb_params$articles$unite_prix[match(variable, meb_params$articles$variable)],
            `Nombre de prix dans le cercle` = ifelse(is.na(n_prix), 0L, n_prix), `Médiane des prix du cercle (XOF)` = mediane_cercle,
            `Prix utilisé (XOF)` = prix, `Source du prix` = recode(source, local = "cercle"), `Coût par personne (XOF)` = cout) %>%
  arrange(`Région`, Cercle)
wb_final <- wb_add_worksheet(wb_final, DET_SHEET)
wb_final <- wb_add_data(wb_final, DET_SHEET, det, start_row = 1, na = "")
wb_final <- style_header(wb_final, DET_SHEET, ncol(det), height = 62)
wb_final <- wb_add_font(wb_final, DET_SHEET, dims = wb_dims(rows = 2:(nrow(det) + 1), cols = 1:ncol(det)), name = "Segoe UI", size = 10, color = wb_color(hex = BODY_GREY))
wb_final <- wb_add_numfmt(wb_final, DET_SHEET, dims = wb_dims(rows = 2:(nrow(det) + 1), cols = 7), numfmt = "0.000")
wb_final <- wb_add_numfmt(wb_final, DET_SHEET, dims = wb_dims(rows = 2:(nrow(det) + 1), cols = c(10, 11, 13)), numfmt = "#,##0")
# prix de secours (moins de min_prix prix dans le cercle) : nombre de prix, mediane locale non utilisee, prix et source en rose
borrowed_rows <- which(det$`Source du prix` != "cercle") + 1
if (length(borrowed_rows)) wb_final <- wb_add_fill(wb_final, DET_SHEET, dims = paste(vapply(borrowed_rows, function(x) wb_dims(rows = x, cols = 9:12), ""), collapse = ","), color = wb_color(hex = "FFFFC7CE"))
wb_final <- wb_set_col_widths(wb_final, DET_SHEET, cols = 1:ncol(det), widths = c(18, 24, 15, 13, 30, 30, 15, 18, 13, 14, 13, 15, 15))
wb_final <- wb_freeze_pane(wb_final, DET_SHEET, first_active_row = 2)

#-------------------------------------------------------------------------------
# "Evolution du MEB alimentaire" : classeur d'ANALYSE du mois precedent (facultatif)
#-------------------------------------------------------------------------------
EVO_SHEET <- "Evolution du MEB alimentaire"
wb_final <- wb_add_worksheet(wb_final, EVO_SHEET)
evo_done <- FALSE
evo_msg <- "Pas de classeur d'analyse du mois précédent importé : comparaison non calculée."
# garde-fous : mois du classeur precedent lu dans le fichier lui-meme (colonnes Mois/Année), pas dans le
# nom saisi - un classeur du meme mois (fichier reimporte) donnait 0 % partout sans alerte
norm_mois <- function(m) chartr("éèêëàâäîïôöûüùç", "eeeeaaaiioouuuc", tolower(trimws(as.character(m))))
num_mois <- function(m) match(norm_mois(m), norm_mois(MOIS_FR))
if (nzchar(PREVIOUS_INPUT_PATH) && file.exists(PREVIOUS_INPUT_PATH)) {
  raison_prev <- ""
  prev <- tryCatch({
    if (!MEB_SHEET %in% readxl::excel_sheets(PREVIOUS_INPUT_PATH)) stop("pas de feuille « ", MEB_SHEET, " » : ce n'est pas un classeur d'analyse ICSM")
    p <- readxl::read_excel(PREVIOUS_INPUT_PATH, sheet = MEB_SHEET, col_types = "text")
    if (!all(c("Niveau", "Coût par personne (XOF)") %in% names(p))) stop("colonnes de la feuille « ", MEB_SHEET, " » modifiées")
    p <- p %>% filter(!is.na(Niveau), Niveau %in% c("Cercle", "Région", "Zone du CWG", "National"))
    if (!nrow(p)) stop("feuille « ", MEB_SHEET, " » vide")
    p
  }, error = function(e) { raison_prev <<- conditionMessage(e); NULL })
  if (is.null(prev)) {
    evo_msg <- paste0("Classeur du mois précédent importé mais inutilisable (", raison_prev, ") : comparaison non calculée.")
    avertir(evo_msg)
  } else {
    prev_mois <- if ("Mois" %in% names(prev)) na.omit(prev$Mois)[1] else NA
    prev_annee <- if ("Année" %in% names(prev)) suppressWarnings(as.integer(na.omit(prev$`Année`)[1])) else NA
    i_prev <- num_mois(prev_mois); i_cur <- num_mois(MOIS)
    rang_prev <- if (!is.na(i_prev) && !is.na(prev_annee)) prev_annee * 12L + i_prev else NA
    rang_cur <- if (!is.na(i_cur) && !is.na(ANNEE_NUM)) ANNEE_NUM * 12L + i_cur else NA
    lab_prev <- if (!is.na(rang_prev)) paste(MOIS_FR_AFFICHE[i_prev], prev_annee) else if (nzchar(PREVIOUS_MOIS)) PREVIOUS_MOIS else "Mois précédent"
    if (!is.na(rang_prev) && !is.na(rang_cur) && rang_prev >= rang_cur) {
      evo_msg <- paste0("Le classeur importé comme « mois précédent » porte sur ", lab_prev, ", ",
                        if (rang_prev == rang_cur) "le même mois que" else "un mois postérieur à", " ces données (", MOIS_AFFICHE, " ", ANNEE,
                        ") : comparaison non calculée. Importez le classeur d'analyse du mois précédent.")
      avertir(evo_msg)
      prev <- NULL
    } else if (!is.na(rang_prev)) {
      if (nzchar(PREVIOUS_MOIS) && !grepl(norm_mois(MOIS_FR[i_prev]), norm_mois(PREVIOUS_MOIS), fixed = TRUE)) {
        avertir("Mois précédent saisi (« ", PREVIOUS_MOIS, ") différent de celui du classeur importé (", lab_prev, ") : la feuille « ", EVO_SHEET, " » utilise ", lab_prev, ".")
      }
      if (!is.na(rang_cur) && rang_cur - rang_prev > 1) {
        avertir("Comparaison avec ", lab_prev, ", soit ", rang_cur - rang_prev, " mois avant ces données (pas le mois immédiatement précédent).")
      }
    }
  }
  if (!is.null(prev)) {
    key <- function(d) paste(d$Niveau, coalesce(d$`Région`, ""), coalesce(d$Cercle, ""), coalesce(d$`Zone du CWG`, ""), sep = "|")
    cur <- meb_table_all; cur$k <- key(cur); prev$k <- key(prev)
    evo <- cur %>% select(k, Niveau, `Région`, Cercle, `Zone du CWG`, cur_pp = `Coût par personne (XOF)`) %>%
      left_join(prev %>% transmute(k, prev_pp = suppressWarnings(as.numeric(`Coût par personne (XOF)`))), by = "k") %>%
      transmute(Niveau, `Région`, Cercle, `Zone du CWG`,
                !!paste0(lab_prev, " (XOF par personne)") := prev_pp,
                !!paste0(MOIS_AFFICHE, " ", ANNEE, " (XOF par personne)") := cur_pp,
                # arrondi a 0,1 % (precision affichee) : evite « -0,0 % » pour une baisse de quelques francs
                `Évolution` = ifelse(is.na(prev_pp) | prev_pp == 0, NA_real_, round(cur_pp / prev_pp - 1, 3)))
    wb_final <- wb_add_data(wb_final, EVO_SHEET, evo, start_row = 1, na = "")
    wb_final <- style_header(wb_final, EVO_SHEET, ncol(evo), height = 44)
    # corps du tableau dans le style des autres feuilles du MEB (bordures fines, Segoe UI)
    wb_final <- wb_add_border(wb_final, EVO_SHEET, dims = wb_dims(rows = 1:(nrow(evo) + 1), cols = 1:ncol(evo)), inner_hgrid = "thin", inner_vgrid = "thin")
    wb_final <- wb_add_font(wb_final, EVO_SHEET, dims = wb_dims(rows = 2:(nrow(evo) + 1), cols = 1:ncol(evo)), name = "Segoe UI", size = 11, color = wb_color(hex = BODY_GREY))
    wb_final <- wb_add_numfmt(wb_final, EVO_SHEET, dims = wb_dims(rows = 2:(nrow(evo) + 1), cols = 5:6), numfmt = "#,##0")
    wb_final <- wb_add_numfmt(wb_final, EVO_SHEET, dims = wb_dims(rows = 2:(nrow(evo) + 1), cols = 7), numfmt = "+0.0%;-0.0%;0.0%")
    wb_final <- wb_set_col_widths(wb_final, EVO_SHEET, cols = 1:ncol(evo), widths = c(12, 28, 24, 15, 24, 24, 13))
    wb_final <- wb_freeze_pane(wb_final, EVO_SHEET, first_active_row = 2)
    cat("  ..OK (Evolution : ", sum(!is.na(evo$`Évolution`)), " ligne(s) comparees avec ", lab_prev, ")\n", sep = "")
    evo_done <- TRUE
  }
}
if (!evo_done) {
  wb_final <- wb_add_data(wb_final, EVO_SHEET, data.frame(evo_msg), start_row = 1, col_names = FALSE)
  wb_final <- wb_add_font(wb_final, EVO_SHEET, dims = "A1", name = "Segoe UI", size = 11, bold = TRUE, color = wb_color(hex = "FFC00000"))
  wb_final <- wb_add_cell_style(wb_final, EVO_SHEET, dims = "A1", vertical = "center", wrap_text = "1")
  wb_final <- wb_set_col_widths(wb_final, EVO_SHEET, cols = 1, widths = 120)
  wb_final <- wb_set_row_heights(wb_final, EVO_SHEET, rows = 1, heights = hauteur_texte(evo_msg, 120))
  cat("  (feuille '", EVO_SHEET, "' sans comparaison)\n", sep = "")
}
