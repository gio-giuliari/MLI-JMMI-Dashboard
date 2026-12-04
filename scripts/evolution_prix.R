################################################################################
# ICSM MALI - FEUILLES « prix_cercles » ET « Evolution des prix » (sourcees par 3_analyse_mensuelle.R)
################################################################################
# « prix_cercles » (toujours) : feuille technique, une ligne par cercle et par article (et la ligne nationale) : nombre
#   de prix, mediane du cercle, prix affiche dans « Prix médian par article » et sa source (cercle, ou prix de secours :
#   région, zone du CWG, national ; n.c. = non collecte). Relue le mois suivant.
# « Evolution des prix » (seulement si le classeur d'analyse du mois precedent a ete importe ET accepte - memes controles
#   que « Evolution du MEB alimentaire » : mois lu dans le classeur, refuse s'il est identique ou posterieur) :
#   evolution du prix median de chaque article, pour l'ensemble des marches et pour chaque cercle.
#   Prix du mois precedent : sa feuille « prix_cercles » (sources connues) ; a defaut (classeur du premier cycle), sa
#   feuille « Prix médian par article » (sources inconnues pour le mois precedent).
# Objets attendus : wb_final, prix_cercles_df, meb_params, PRICE_ITEM_CATALOG, PRIX_ITEM_MIN_OBS, evo_done, lab_prev,
# PREVIOUS_INPUT_PATH, MOIS_AFFICHE, ANNEE.
################################################################################

LIBELLE_ENSEMBLE_PRIX <- "Ensemble des marchés évalués"   # libelle de la ligne nationale de « Prix médian par article »

# --- prix_cercles (feuille technique) ---
wb_final <- wb_add_worksheet(wb_final, "prix_cercles")
wb_final <- wb_add_data(wb_final, "prix_cercles", prix_cercles_df, na = "")
wb_final <- wb_add_font(wb_final, "prix_cercles", dims = wb_dims(rows = 1, cols = seq_len(ncol(prix_cercles_df))), bold = TRUE)
wb_final <- wb_add_fill(wb_final, "prix_cercles", dims = wb_dims(rows = 1, cols = seq_len(ncol(prix_cercles_df))), color = wb_color(hex = "FFD9D9D9"))
wb_final <- wb_add_numfmt(wb_final, "prix_cercles", dims = wb_dims(rows = seq_len(nrow(prix_cercles_df)) + 1, cols = match(c("mediane_cercle", "prix"), names(prix_cercles_df))), numfmt = "#,##0.##")
wb_final <- wb_set_col_widths(wb_final, "prix_cercles", cols = seq_len(ncol(prix_cercles_df)), widths = c(9, 11, 14, 11, 20, 26, 28, 18, 8, 14, 12, 30))
wb_final <- wb_freeze_pane(wb_final, "prix_cercles", first_active_row = 2)

# --- Evolution des prix (avec le mois precedent seulement) ---
EVO_PRIX_SHEET <- "Evolution des prix"
evo_prix_done <- FALSE; evo_prix_nat <- NULL
if (isTRUE(evo_done) && nzchar(PREVIOUS_INPUT_PATH) && file.exists(PREVIOUS_INPUT_PATH)) {
  sh_prev <- readxl::excel_sheets(PREVIOUS_INPUT_PATH)
  prev_prix <- NULL; sources_prev_connues <- TRUE
  if ("prix_cercles" %in% sh_prev) {
    prev_prix <- suppressMessages(readxl::read_excel(PREVIOUS_INPUT_PATH, sheet = "prix_cercles", col_types = "text")) %>%
      mutate(prix = suppressWarnings(as.numeric(prix)))
  } else if ("Prix médian par article" %in% sh_prev) {
    sources_prev_connues <- FALSE
    pm <- suppressMessages(readxl::read_excel(PREVIOUS_INPUT_PATH, sheet = "Prix médian par article", col_names = FALSE, col_types = "text"))
    hr <- which(apply(pm, 1, function(r) any(r %in% "Cercle")))[1]
    if (!is.na(hr)) {
      hdr <- as.character(unlist(pm[hr, ])); body <- pm[(hr + 1):nrow(pm), , drop = FALSE]
      lab_col <- paste0(PRICE_ITEM_CATALOG$label_fr, " (", meb_params$articles$unite_prix[match(PRICE_ITEM_CATALOG$item_var, meb_params$articles$variable)], ")")
      var_col <- PRICE_ITEM_CATALOG$item_var[match(hdr, lab_col)]
      c_reg <- which(hdr == "Région")[1]; c_cer <- which(hdr == "Cercle")[1]
      r_cer <- which(!is.na(body[[c_cer]]) & nzchar(body[[c_cer]])); r_nat <- which(body[[1]] %in% LIBELLE_ENSEMBLE_PRIX)[1]
      prev_prix <- bind_rows(lapply(which(!is.na(var_col)), function(j) bind_rows(
        tibble(niveau = "cercle", admin1_label = body[[c_reg]][r_cer], admin2_label = body[[c_cer]][r_cer], variable = var_col[j], prix = suppressWarnings(as.numeric(body[[j]][r_cer]))),
        if (!is.na(r_nat)) tibble(niveau = "national", admin1_label = NA_character_, admin2_label = NA_character_, variable = var_col[j], prix = suppressWarnings(as.numeric(body[[j]][r_nat]))))))
      prev_prix$source <- NA_character_; prev_prix$admin2_code <- NA_character_
    }
  }
  if (is.null(prev_prix) || !nrow(prev_prix)) {
    avertir("Classeur du mois précédent sans prix par article (feuilles « prix_cercles » ou « Prix médian par article ») : « ", EVO_PRIX_SHEET, " » non calculée.")
  } else {
    # jointure : sur le code du cercle quand les deux mois l'ont, sinon sur les libelles region + cercle
    cle <- function(d) ifelse(d$niveau == "national", paste0("NATIONAL|", d$variable),
                              ifelse(!is.na(d$admin2_code) & sources_prev_connues, paste0(d$admin2_code, "|", d$variable), paste0(d$admin1_label, "|", d$admin2_label, "|", d$variable)))
    cur <- prix_cercles_df %>% mutate(.k = cle(.)); prv <- prev_prix %>% mutate(.k = cle(.)) %>% distinct(.k, .keep_all = TRUE)
    ev <- cur %>% left_join(prv %>% select(.k, prix_prec = prix, source_prec = source), by = ".k") %>%
      mutate(evolution = ifelse(!is.na(prix_prec) & prix_prec > 0 & !is.na(prix) & source != "n.c.", round(prix / prix_prec - 1, 3), NA_real_),
             secours = niveau == "cercle" & (source %in% c("région", "zone du CWG", "national") | (!is.na(source_prec) & source_prec %in% c("région", "zone du CWG", "national"))))
    lab_cur <- paste(MOIS_AFFICHE, ANNEE)
    ordre_art <- match(PRICE_ITEM_CATALOG$item_var, price_items); ordre_art <- PRICE_ITEM_CATALOG$item_var[!is.na(ordre_art)]
    evo_prix_nat <- ev %>% filter(niveau == "national") %>% mutate(.o = match(variable, ordre_art)) %>% arrange(.o) %>%
      transmute(Article = article, `Unité` = unite, !!paste0(lab_prev, " (XOF)") := prix_prec, !!paste0(lab_cur, " (XOF)") := prix, `Évolution` = evolution)
    grille <- ev %>% filter(niveau == "cercle") %>% select(admin1_label, admin2_label, variable, evolution, secours, source)
    cer_ord <- grille %>% distinct(admin1_label, admin2_label) %>% arrange(admin1_label, admin2_label)
    vars_g <- intersect(ordre_art, unique(grille$variable))
    mat_ev <- sapply(vars_g, function(v) { g <- grille[grille$variable == v, ]; g$evolution[match(paste(cer_ord$admin1_label, cer_ord$admin2_label), paste(g$admin1_label, g$admin2_label))] })
    mat_sec <- sapply(vars_g, function(v) { g <- grille[grille$variable == v, ]; g$secours[match(paste(cer_ord$admin1_label, cer_ord$admin2_label), paste(g$admin1_label, g$admin2_label))] })
    mat_nc <- sapply(vars_g, function(v) { g <- grille[grille$variable == v, ]; g$source[match(paste(cer_ord$admin1_label, cer_ord$admin2_label), paste(g$admin1_label, g$admin2_label))] %in% "n.c." })
    if (!is.matrix(mat_ev)) { mat_ev <- matrix(mat_ev, nrow = nrow(cer_ord)); mat_sec <- matrix(mat_sec, nrow = nrow(cer_ord)); mat_nc <- matrix(mat_nc, nrow = nrow(cer_ord)) }
    lbl_v <- meb_params$articles$libelle[match(vars_g, meb_params$articles$variable)]

    S <- EVO_PRIX_SHEET
    wb_final <- wb_add_worksheet(wb_final, S)
    wb_final <- wb_add_data(wb_final, S, paste0("Évolution des prix médians entre ", lab_prev, " et ", lab_cur), start_row = 1, col_names = FALSE)
    wb_final <- wb_add_font(wb_final, S, dims = "A1", name = "Roboto Condensed", size = 15, bold = TRUE, color = wb_color(hex = "FFEE5958"))
    note <- paste0("Prix médian de l'ensemble des marchés (médiane des cercles avec au moins ", PRIX_ITEM_MIN_OBS, " prix) puis de chaque cercle, en XOF par unité standard. ",
                   "Couleurs : rouge = hausse de plus de 10 % ; orange = hausse de 5 à 10 % ; bleu = baisse de 5 % ou plus ; gris = prix de secours (moins de ",
                   PRIX_ITEM_MIN_OBS, " prix dans le cercle) dans l'un des deux mois, évolution peu fiable ; n.c. = article non collecté dans la région.",
                   if (!sources_prev_connues) paste0(" Le classeur de ", lab_prev, " n'a pas la feuille « prix_cercles » : ses prix de secours ne sont pas repérables (seuls ceux de ", lab_cur, " sont en gris).") else "")
    wb_final <- wb_add_data(wb_final, S, note, start_row = 2, col_names = FALSE)
    wb_final <- wb_merge_cells(wb_final, S, dims = wb_dims(rows = 2, cols = 1:12))
    wb_final <- wb_add_cell_style(wb_final, S, dims = "A2", wrap_text = "1", vertical = "top")
    wb_final <- wb_add_font(wb_final, S, dims = "A2", name = "Segoe UI", size = 10, italic = TRUE)
    wb_final <- wb_set_row_heights(wb_final, S, rows = 2, heights = 58)
    # tableau national
    r0 <- 4
    wb_final <- wb_add_data(wb_final, S, evo_prix_nat, start_row = r0, na = "")
    nr <- nrow(evo_prix_nat); rows_nat <- r0 + seq_len(nr)
    wb_final <- wb_add_fill(wb_final, S, dims = wb_dims(rows = r0, cols = 1:5), color = wb_color(hex = "FFEE5958"))
    wb_final <- wb_add_font(wb_final, S, dims = wb_dims(rows = r0, cols = 1:5), bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
    wb_final <- wb_add_numfmt(wb_final, S, dims = wb_dims(rows = rows_nat, cols = 3:4), numfmt = "#,##0")
    wb_final <- wb_add_numfmt(wb_final, S, dims = wb_dims(rows = rows_nat, cols = 5), numfmt = "+0.0%;-0.0%;0.0%")
    wb_final <- wb_add_border(wb_final, S, dims = wb_dims(rows = c(r0, rows_nat), cols = 1:5), inner_hgrid = "thin", inner_vgrid = "thin")
    COUL_EVO <- c(hausse_forte = "FFF4B6B6", hausse = "FFFBD3A5", baisse = "FFBDD7EE", secours = "FFD9D9D9")
    classe <- function(e) ifelse(is.na(e), NA, ifelse(e > 0.10, "hausse_forte", ifelse(e >= 0.05, "hausse", ifelse(e <= -0.05, "baisse", NA))))
    remplir <- function(wb, cells, cl) { if (length(cells)) wb_add_fill(wb, S, dims = paste(cells, collapse = ","), color = wb_color(hex = COUL_EVO[[cl]])) else wb }
    cl_nat <- classe(evo_prix_nat$`Évolution`)
    for (cl in c("hausse_forte", "hausse", "baisse")) wb_final <- remplir(wb_final, vapply(rows_nat[cl_nat %in% cl], function(x) wb_dims(rows = x, cols = 5), ""), cl)
    # grille par cercle
    r1 <- r0 + nr + 3
    wb_final <- wb_add_data(wb_final, S, "Évolution par cercle", start_row = r1 - 1, col_names = FALSE)
    wb_final <- wb_add_font(wb_final, S, dims = wb_dims(rows = r1 - 1, cols = 1), name = "Roboto Condensed", size = 13, bold = TRUE)
    grille_df <- bind_cols(tibble(`Région` = cer_ord$admin1_label, Cercle = cer_ord$admin2_label), as_tibble(setNames(as.data.frame(mat_ev), lbl_v)))
    wb_final <- wb_add_data(wb_final, S, grille_df, start_row = r1, na = "")
    rows_g <- r1 + seq_len(nrow(grille_df)); cols_g <- 2 + seq_along(vars_g)
    wb_final <- wb_add_fill(wb_final, S, dims = wb_dims(rows = r1, cols = 1:(2 + length(vars_g))), color = wb_color(hex = "FFEE5958"))
    wb_final <- wb_add_font(wb_final, S, dims = wb_dims(rows = r1, cols = 1:(2 + length(vars_g))), bold = TRUE, color = wb_color(hex = "FFFFFFFF"))
    wb_final <- wb_add_cell_style(wb_final, S, dims = wb_dims(rows = r1, cols = 1:(2 + length(vars_g))), wrap_text = "1", vertical = "center", horizontal = "center")
    wb_final <- wb_set_row_heights(wb_final, S, rows = r1, heights = 46)
    wb_final <- wb_add_numfmt(wb_final, S, dims = wb_dims(rows = rows_g, cols = cols_g), numfmt = "+0.0%;-0.0%;0.0%")
    wb_final <- wb_add_border(wb_final, S, dims = wb_dims(rows = c(r1, rows_g), cols = 1:(2 + length(vars_g))), inner_hgrid = "thin", inner_vgrid = "thin")
    cellule <- function(i, j) wb_dims(rows = rows_g[i], cols = cols_g[j])
    idx <- which(!is.na(mat_ev) | mat_nc, arr.ind = TRUE)
    if (nrow(idx)) {
      cls <- ifelse(mat_sec[idx], "secours", classe(mat_ev[idx]))
      for (cl in names(COUL_EVO)) wb_final <- remplir(wb_final, vapply(which(cls %in% cl), function(k) cellule(idx[k, 1], idx[k, 2]), ""), cl)
    }
    nc_idx <- which(mat_nc, arr.ind = TRUE)
    for (k in seq_len(nrow(nc_idx))) wb_final <- wb_add_data(wb_final, S, "n.c.", dims = cellule(nc_idx[k, 1], nc_idx[k, 2]), col_names = FALSE)
    if (nrow(nc_idx)) wb_final <- wb_add_font(wb_final, S, dims = paste(vapply(seq_len(nrow(nc_idx)), function(k) cellule(nc_idx[k, 1], nc_idx[k, 2]), ""), collapse = ","),
                                              name = "Segoe UI", size = 10, italic = TRUE, color = wb_color(hex = "FF808080"))
    wb_final <- wb_set_col_widths(wb_final, S, cols = 1:(2 + length(vars_g)), widths = c(30, 22, rep(13, length(vars_g))))
    wb_final <- wb_freeze_pane(wb_final, S, first_active_row = r1 + 1, first_active_col = 3)
    evo_prix_done <- TRUE
    cat("  ..OK (", EVO_PRIX_SHEET, " : ", sum(!is.na(evo_prix_nat$`Évolution`)), " articles comparés avec ", lab_prev, ")\n", sep = "")
  }
}
