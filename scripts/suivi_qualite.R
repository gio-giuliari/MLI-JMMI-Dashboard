################################################################################
# ICSM MALI - SUIVI QUOTIDIEN : MANQUES A COMBLER ET QUALITE PAR ENQUETEUR (source par 1_suivi_quotidien.R)
################################################################################
# Deux feuilles pour piloter la collecte au jour le jour :
#   "Manques_a_combler" : une ligne par cercle evalue (feuille cercles_evalues du fichier de parametres) : entretiens,
#     articles sous l'objectif de 4 prix des TdR et prix encore a relever, et si le MEB alimentaire du cercle serait
#     calculable avec les prix deja releves (regle de la RCA : 3 prix par article, 9 articles du panier sur 13).
#   "Enqueteurs" : par enqueteur, quelques indicateurs de qualite (duree des entretiens, « ne sait pas », reponses
#     « autre », prix hors des bornes plausibles, refus), avec les points a verifier, pour rappeler un enqueteur
#     pendant la collecte plutot qu'au nettoyage.
# Seuils : scripts/parametres_mli.R (OBJECTIF_PRIX_MARCHE, SEUILS_ENQUETEUR) et fichier de parametres (min_prix_marche,
# min_articles_locaux, max_articles_prudence).
################################################################################

# couleurs des niveaux (teintes differentes, pas des nuances d'une meme couleur)
COULEURS_NIVEAUX <- c(rouge = "#F4B6B6", orange = "#FBD3A5", jaune = "#FFF2A8", vert = "#CDEBC9")

# --- Manques a combler --------------------------------------------------------------------------------------
# data : donnees brutes du suivi (consentement oui, -999 deja vides) ; items : variables <article>_price_item
construire_manques <- function(data, items, p, cercles, regions_collecte = list()) {
  art <- p$articles
  lib <- setNames(art$libelle, art$variable)
  cnt <- data %>% select(admin2_code, all_of(items)) %>%
    pivot_longer(-admin2_code, names_to = "variable", values_to = "v") %>%
    mutate(v = suppressWarnings(as.numeric(v))) %>% filter(!is.na(v), v > 0) %>% count(admin2_code, variable)
  ent <- data %>% group_by(admin2_code) %>%
    summarise(entretiens = n(), partenaires = paste(sort(unique(na.omit(organisation_name_label))), collapse = ", "), .groups = "drop")
  # cercles a suivre : la liste du CWG, plus les cercles des donnees hors liste (signales)
  liste <- if (!is.null(cercles) && nrow(cercles)) cercles[, c("admin2", "cercle", "admin1", "region")] else data.frame(admin2 = character(0), cercle = character(0), admin1 = character(0), region = character(0))
  hors <- data %>% filter(!admin2_code %in% liste$admin2, !is.na(admin2_code)) %>% distinct(admin2 = admin2_code, cercle = admin2_label, admin1 = admin1_code, region = admin1_label)
  tous <- bind_rows(liste %>% mutate(dans_liste = TRUE), hors %>% mutate(dans_liste = FALSE))
  bind_rows(lapply(seq_len(nrow(tous)), function(k) {
    a <- tous[k, ]
    its <- items[vapply(items, function(it) is.null(regions_collecte[[it]]) || a$admin1 %in% regions_collecte[[it]], logical(1))]
    n <- setNames(cnt$n[cnt$admin2_code == a$admin2][match(its, cnt$variable[cnt$admin2_code == a$admin2])], its); n[is.na(n)] <- 0L
    sous <- its[n < p$objectif_prix]
    # panier alimentaire de la zone du CWG du cercle (meme regle que scripts/meb_mli.R)
    z <- p$zones[match(a$admin1, p$zones$admin1), ]
    o <- p$zones_admin2[p$zones_admin2$admin2 %in% a$admin2, ]
    cer <- if (nrow(o) && !is.na(o$cereale[1]) && nzchar(o$cereale[1])) o$cereale[1] else z$cereale
    tub <- if (nrow(o) && !is.na(o$tubercule[1]) && nzchar(o$tubercule[1])) o$tubercule[1] else z$tubercule
    panier <- if (nrow(z)) basket_lines(p, cer, tub)$variable else character(0)
    np <- n[panier]; np[is.na(np)] <- 0L
    n_loc <- sum(np >= seuil_local(p, panier))
    n_ent <- ent$entretiens[match(a$admin2, ent$admin2_code)]; n_ent <- ifelse(is.na(n_ent), 0L, n_ent)
    meb <- if (!length(panier)) "?" else if (n_loc < p$min_articles) "non" else if (n_loc <= p$max_prudence) "prudence" else "oui"
    niveau <- if (n_ent == 0) "Aucun entretien" else if (meb == "non") "MEB non calculable" else if (meb == "prudence") "MEB à interpréter avec prudence" else if (length(sous)) "Sous l'objectif de 4 prix" else "Complet"
    ordre_sous <- sous[order(n[sous], match(sous, items))]
    tibble(`Région` = a$region, Cercle = a$cercle, `Code` = a$admin2, `Partenaire(s)` = coalesce(ent$partenaires[match(a$admin2, ent$admin2_code)], ""),
           Entretiens = n_ent, `État` = niveau,
           # « 7 sur 13 » plutot que « 7/13 » : Excel prenait « 7/13 » pour une date ou une fraction ecrite en texte (triangle vert)
           `MEB calculable ?` = meb, `Articles du panier avec au moins 3 prix` = paste0(n_loc, " sur ", length(panier)),
           `Articles sous l'objectif` = paste0(length(sous), " sur ", length(its)),
           `Prix à relever pour l'objectif` = as.integer(sum(pmax(0, p$objectif_prix - n[its]))),
           `Détail (prix relevés / objectif)` = if (length(ordre_sous)) paste0(unname(lib[ordre_sous]), " ", n[ordre_sous], "/", p$objectif_prix, collapse = " ; ") else "",
           `Dans la liste du CWG` = if (a$dans_liste) "oui" else "non")
  })) %>%
    mutate(.rang = match(`État`, c("Aucun entretien", "MEB non calculable", "MEB à interpréter avec prudence", "Sous l'objectif de 4 prix", "Complet"))) %>%
    arrange(.rang, desc(`Prix à relever pour l'objectif`), `Région`, Cercle) %>% select(-.rang)
}

ecrire_manques <- function(wb, df, sheet = "Manques_a_combler") {
  addWorksheet(wb, sheet, tabColour = "#EE5859")
  intro <- paste0("Où relever encore des prix ? Une ligne par cercle évalué. Objectif des TdR : ", OBJECTIF_PRIX_MARCHE,
                  " prix par article et par cercle. « MEB calculable ? » : d'après les prix déjà relevés (au moins ", MIN_PRIX_MARCHE,
                  " prix pour au moins ", MIN_ARTICLES_LOCAUX_MEB, " des 13 articles du panier). Rouge : aucun entretien ou MEB non calculable ; orange : MEB à interpréter avec prudence ; jaune : sous l'objectif de 4 prix ; vert : complet.")
  writeData(wb, sheet, intro, startRow = 1, startCol = 1)
  mergeCells(wb, sheet, cols = 1:ncol(df), rows = 1)
  addStyle(wb, sheet, createStyle(wrapText = TRUE, valign = "top", fontSize = 11, textDecoration = "italic"), rows = 1, cols = 1)
  setRowHeights(wb, sheet, rows = 1, heights = 48)
  hs <- createStyle(fontSize = 12, fontColour = "#FFFFFF", fgFill = "#EE5859", textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE)
  writeData(wb, sheet, df, startRow = 2, headerStyle = hs)
  setRowHeights(wb, sheet, rows = 2, heights = 50)
  if (nrow(df)) {
    # hauteur de ligne selon la longueur du detail (colonne de largeur 80 : environ 95 caracteres par ligne)
    n_lignes <- pmax(1, ceiling(nchar(df$`Détail (prix relevés / objectif)`) / 95))
    setRowHeights(wb, sheet, rows = seq_len(nrow(df)) + 2, heights = 15 * n_lignes + 3)
    teinte <- c("Aucun entretien" = "rouge", "MEB non calculable" = "rouge", "MEB à interpréter avec prudence" = "orange",
                "Sous l'objectif de 4 prix" = "jaune", "Complet" = "vert")
    for (lv in unique(df$`État`)) {
      rr <- which(df$`État` == lv) + 2
      addStyle(wb, sheet, createStyle(fgFill = COULEURS_NIVEAUX[[teinte[[lv]]]]), rows = rr, cols = 1:ncol(df), gridExpand = TRUE, stack = TRUE)
    }
    addStyle(wb, sheet, createStyle(textDecoration = "bold"), rows = seq_len(nrow(df)) + 2, cols = match("État", names(df)), stack = TRUE)
    addStyle(wb, sheet, createStyle(wrapText = TRUE, valign = "top"), rows = seq_len(nrow(df)) + 2, cols = match("Détail (prix relevés / objectif)", names(df)), stack = TRUE)
  }
  setColWidths(wb, sheet, cols = seq_along(df), widths = c(14, 20, 9, 16, 11, 33, 11, 15, 13, 14, 80, 12))
  freezePane(wb, sheet, firstActiveRow = 3, firstActiveCol = 3)
}

# --- Qualite par enqueteur ------------------------------------------------------------------------------------
# brut : donnees du suivi avant exclusion des refus et avant la mise a vide des -999 (doublons deja retires)
construire_enqueteurs <- function(brut, items, p, cols_num, cols_autre) {
  s <- SEUILS_ENQUETEUR
  col_enq <- intersect(c("enum_id", "MLI_enumerator_id_so"), names(brut))[1]
  if (is.na(col_enq)) return(NULL)
  b <- brut %>% mutate(.enq = coalesce(as.character(.data[[col_enq]]), "(non renseigné)"))
  ok <- !is.na(b$consent) & !(b$consent %in% CONSENT_NO)
  dur <- if (all(c("start", "end") %in% names(b))) as.numeric(difftime(b$end, b$start, units = "mins")) else rep(NA_real_, nrow(b))
  dur[!is.na(dur) & (dur <= 0 | dur > 24 * 60)] <- NA
  num <- function(x) suppressWarnings(as.numeric(x))
  # matrice entretiens x colonnes (toujours une matrice, meme pour 1 entretien ou 1 colonne)
  mat <- function(cols, f = num) if (!length(cols)) matrix(numeric(0), nrow(b), 0) else matrix(unlist(lapply(b[cols], f)), nrow = nrow(b))
  mn <- mat(intersect(cols_num, names(b)))
  rep_num <- rowSums(!is.na(mn)); nsp <- rowSums(!is.na(mn) & mn == NSP_NUMERIQUE)
  n_art <- rowSums(!is.na(mat(intersect(sub("_price_item$", "_price_input_item", items), names(b)))))
  n_autre <- rowSums(mat(intersect(cols_autre, names(b)), function(x) !is.na(x) & nzchar(trimws(x))))
  it <- intersect(items, names(b)); bmin <- num(p$articles$prix_min[match(it, p$articles$variable)]); bmax <- num(p$articles$prix_max[match(it, p$articles$variable)])
  pm <- mat(it)
  pm[!is.na(pm) & pm == NSP_NUMERIQUE] <- NA
  n_prix <- rowSums(!is.na(pm)); hors <- rowSums(sweep(pm, 2, bmax, ">") | sweep(pm, 2, bmin, "<"), na.rm = TRUE)
  d <- tibble(enq = b$.enq, partenaire = b$organisation_name_label, cercle = b$admin2_label, region = b$admin1_label, date = as.Date(b$date),
              ok = ok, dur = dur, rep_num = rep_num, nsp = nsp, n_art = n_art, n_autre = n_autre, n_prix = n_prix, hors = hors)
  t <- d %>% group_by(enq) %>% summarise(
    `Partenaire` = paste(sort(unique(na.omit(partenaire))), collapse = ", "),
    `Cercle(s)` = paste(names(sort(table(cercle), decreasing = TRUE)), collapse = ", "),
    `Entretiens` = n(), `Sans consentement` = sum(!ok),
    `Jours de collecte` = n_distinct(date[ok], na.rm = TRUE),
    `Entretiens par jour` = round(sum(ok) / pmax(1, n_distinct(date[ok], na.rm = TRUE)), 1),
    `Durée médiane (min)` = round(median(dur[ok], na.rm = TRUE)),
    `Entretiens courts` = sum(ok & !is.na(dur) & dur < s$duree_courte_min),
    `Entretiens longs` = sum(ok & !is.na(dur) & dur > s$duree_longue_min),
    `Articles relevés par entretien` = round(mean(n_art[ok]), 1),
    `Part de « ne sait pas » (-999)` = sum(nsp[ok]) / pmax(1, sum(rep_num[ok])),
    `Réponses « autre » par entretien` = round(mean(n_autre[ok]), 2),
    `Prix hors des bornes plausibles` = sum(hors[ok]), .n_prix = sum(n_prix[ok]), .groups = "drop") %>%
    mutate(across(c(`Durée médiane (min)`, `Articles relevés par entretien`, `Réponses « autre » par entretien`), ~ ifelse(is.nan(.), NA, .)))
  # points a verifier (rouge = a verifier en priorite, orange = a surveiller)
  # parts jugees seulement a partir de min_entretiens entretiens (1 refus sur 2 entretiens ne dit rien) ; un prix hors des
  # bornes est signale quel que soit le nombre d'entretiens
  assez <- t$Entretiens >= s$min_entretiens
  t$.rouge_court <- assez & t$`Entretiens courts` > 0 & t$`Entretiens courts` / pmax(1, t$Entretiens - t$`Sans consentement`) >= s$part_entretiens_courts
  t$.rouge_hors <- t$`Prix hors des bornes plausibles` > 0 & t$`Prix hors des bornes plausibles` / pmax(1, t$.n_prix) >= s$part_prix_hors_bornes
  t$.orange_nsp <- assez & t$`Part de « ne sait pas » (-999)` >= s$part_nsp
  t$.orange_autre <- assez & !is.na(t$`Réponses « autre » par entretien`) & t$`Réponses « autre » par entretien` >= s$autres_par_entretien
  t$.orange_jour <- t$`Entretiens par jour` > s$entretiens_par_jour
  t$.orange_refus <- assez & t$`Sans consentement` / pmax(1, t$Entretiens) >= s$part_sans_consentement
  lib <- c(.rouge_court = "entretiens très courts", .rouge_hors = "prix hors des bornes", .orange_nsp = "beaucoup de « ne sait pas »",
           .orange_autre = "beaucoup de réponses « autre »", .orange_jour = "trop d'entretiens par jour", .orange_refus = "refus fréquents")
  fl <- as.matrix(t[names(lib)])
  t$`Points à vérifier` <- apply(fl, 1, function(r) paste(lib[names(lib)[r]], collapse = " ; "))
  t$.n_points <- rowSums(fl) + rowSums(fl[, grepl("rouge", colnames(fl)), drop = FALSE])   # rouge compte double pour le tri
  t %>% arrange(desc(.n_points), Partenaire, enq) %>% rename(`Enquêteur` = enq) %>%
    relocate(`Points à vérifier`, .after = `Cercle(s)`)
}

ecrire_enqueteurs <- function(wb, t, sheet = "Enqueteurs") {
  if (is.null(t)) return(invisible(NULL))
  s <- SEUILS_ENQUETEUR
  aff <- t %>% select(-starts_with("."))
  addWorksheet(wb, sheet, tabColour = "#F69E61")
  intro <- paste0("Qualité des entretiens par enquêteur (tous les entretiens importés, refus compris ; les parts ne sont jugées qu'à partir de ",
                  s$min_entretiens, " entretiens). Rouge : à vérifier en priorité (entretiens de moins de ",
                  s$duree_courte_min, " min pour au moins ", round(100 * s$part_entretiens_courts), " % des entretiens ; prix hors des bornes plausibles pour au moins ",
                  round(100 * s$part_prix_hors_bornes), " % des prix). Orange : à surveiller (au moins ", round(100 * s$part_nsp), " % de « ne sait pas » ; au moins ",
                  s$autres_par_entretien, " réponse « autre » par entretien ; plus de ", s$entretiens_par_jour, " entretiens par jour ; au moins ",
                  round(100 * s$part_sans_consentement), " % de refus). Seuils : SEUILS_ENQUETEUR dans scripts/parametres_mli.R.")
  writeData(wb, sheet, intro, startRow = 1, startCol = 1)
  mergeCells(wb, sheet, cols = 1:ncol(aff), rows = 1)
  addStyle(wb, sheet, createStyle(wrapText = TRUE, valign = "top", fontSize = 11, textDecoration = "italic"), rows = 1, cols = 1)
  setRowHeights(wb, sheet, rows = 1, heights = 62)
  hs <- createStyle(fontSize = 12, fontColour = "#FFFFFF", fgFill = "#EE5859", textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE)
  writeData(wb, sheet, aff, startRow = 2, headerStyle = hs)
  setRowHeights(wb, sheet, rows = 2, heights = 48)
  if (nrow(aff)) {
    rows <- seq_len(nrow(aff)) + 2
    addStyle(wb, sheet, createStyle(numFmt = "0%"), rows = rows, cols = match("Part de « ne sait pas » (-999)", names(aff)), stack = TRUE)
    marque <- function(flag, col, teinte) {
      rr <- which(t[[flag]]) + 2
      if (length(rr)) addStyle(wb, sheet, createStyle(fgFill = COULEURS_NIVEAUX[[teinte]], textDecoration = "bold"), rows = rr, cols = match(col, names(aff)), stack = TRUE)
    }
    marque(".rouge_court", "Entretiens courts", "rouge"); marque(".rouge_hors", "Prix hors des bornes plausibles", "rouge")
    marque(".orange_nsp", "Part de « ne sait pas » (-999)", "orange"); marque(".orange_autre", "Réponses « autre » par entretien", "orange")
    marque(".orange_jour", "Entretiens par jour", "orange"); marque(".orange_refus", "Sans consentement", "orange")
    rr <- which(nzchar(aff$`Points à vérifier`)) + 2
    if (length(rr)) addStyle(wb, sheet, createStyle(fontColour = "#9C0006", textDecoration = "bold", wrapText = TRUE), rows = rr, cols = match("Points à vérifier", names(aff)), stack = TRUE)
  }
  setColWidths(wb, sheet, cols = seq_along(aff), widths = c(18, 12, 22, 34, 11, 14, 11, 11, 11, 11, 11, 12, 13, 13, 13))
  freezePane(wb, sheet, firstActiveRow = 3, firstActiveCol = 2)
}
