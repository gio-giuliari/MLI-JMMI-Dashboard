################################################################################
# ICSM MALI - PANIER ALIMENTAIRE DU MEB PAR ZONE DU CWG
################################################################################
# Le MEB du CWG Mali varie selon l'ancienne region (9 zones du CWG) : seule la composition du panier
# alimentaire change (cereale de reference ; tubercule a Sikasso). Le panier non alimentaire n'est pas
# encore calcule (analyse complementaire en cours).
# Methode (regles de suffisance du tableau de bord de la RCA, calculate_pmas_by_level() ; voir aussi
# scripts/methodology.R) :
#   1. Marche = cercle (admin2) : prix median de chaque article dans le cercle, avec le nombre de prix. Un article
#      est « mesure localement » s'il a au moins min_prix_marche (3) prix dans le cercle (RCA : 3 ; colonne
#      facultative min_prix de la feuille articles pour un seuil propre a un article). Les TdR demandent d'en
#      chercher 4 : c'est l'objectif de collecte du suivi quotidien, pas le seuil d'analyse.
#   2. Article non mesure localement (0 a 2 prix) : prix de secours, dans l'ordre, mediane des medianes des
#      cercles de la region ou il est mesure localement, puis de la zone du CWG, puis de l'ensemble des marches
#      (RCA : mediane nationale des medianes de marche). Dernier recours : mediane de toutes les medianes de cercle.
#   3. Suffisance (RCA : panier alimentaire calcule si au moins 6 des 9 articles sont mesures localement) : le
#      panier d'un cercle n'est calcule que si au moins min_articles_locaux (9) des 13 articles de son panier y
#      sont mesures localement ; sinon cout vide, « donnees insuffisantes ». Calcule avec peu de marge (jusqu'a
#      max_articles_prudence = 10 articles locaux) ou avec plus de seuil_part_prix_empruntes (25 %) de la valeur
#      en prix de secours : « a interpreter avec prudence ».
#   4. Cout du panier d'un cercle = somme(quantite par personne x prix), avec la cereale et le tubercule de la
#      zone du CWG du cercle ; menage = par personne x taille du menage (5).
#   5. Region et zone du CWG : meme panier, prix = mediane des medianes des cercles ou l'article est mesure
#      localement (comme le CWG, qui coutait chaque region avec un prix regional) ; meme regle de suffisance
#      (article mesure au niveau si au moins un cercle le mesure localement).
#   6. National : mediane des couts des cercles calcules (les paniers different d'une zone a l'autre) - RCA :
#      mediane des paniers communaux.
# Parametres : ressources/MLI_parametres_meb.xlsx (articles, zones_cwg, zones_cwg_admin2, composantes,
# parametres, reference_cwg_2023).
################################################################################

read_meb_params <- function(path = FICHIER_PARAMETRES_MEB) {
  rd <- function(sh) as.data.frame(readxl::read_excel(path, sheet = sh, col_types = "text"), stringsAsFactors = FALSE)
  sheets <- readxl::excel_sheets(path)
  need <- c("articles", "zones_cwg", "composantes", "parametres")
  if (length(setdiff(need, sheets))) stop("Fichier de parametres du MEB incomplet : feuille(s) ", paste(setdiff(need, sheets), collapse = ", "), " absente(s) de ", path)
  p <- list(articles = rd("articles"), zones = rd("zones_cwg"), composantes = rd("composantes"), parametres = rd("parametres"))
  p$zones_admin2 <- if ("zones_cwg_admin2" %in% sheets) rd("zones_cwg_admin2") else data.frame(admin2 = character(0), cereale = character(0), tubercule = character(0))
  p$reference <- if ("reference_cwg_2023" %in% sheets) rd("reference_cwg_2023") else NULL
  p$composantes$quantite_par_personne_mois <- as.numeric(p$composantes$quantite_par_personne_mois)
  pv <- setNames(p$parametres$valeur, p$parametres$cle)
  val <- function(cle, defaut) if (cle %in% names(pv) && !is.na(suppressWarnings(as.numeric(pv[[cle]])))) as.numeric(pv[[cle]]) else defaut
  p$taille_menage <- as.numeric(pv[["taille_menage"]])
  p$min_prix <- val("min_prix_marche", MIN_PRIX_MARCHE)
  p$objectif_prix <- val("objectif_prix_marche", OBJECTIF_PRIX_MARCHE)
  p$min_articles <- val("min_articles_locaux", MIN_ARTICLES_LOCAUX_MEB)
  p$max_prudence <- val("max_articles_prudence", MAX_ARTICLES_PRUDENCE_MEB)
  p$seuil_emprunt <- val("seuil_part_prix_empruntes", SEUIL_PART_PRIX_EMPRUNTES)
  p
}

# seuil de prix « mesure localement » de chaque article : colonne facultative min_prix de la feuille articles
# (ex. un article rare, comme la viande en RCA), sinon min_prix_marche
seuil_local <- function(p, variables) {
  o <- if ("min_prix" %in% names(p$articles)) suppressWarnings(as.numeric(p$articles$min_prix[match(variables, p$articles$variable)])) else rep(NA_real_, length(variables))
  ifelse(is.na(o), p$min_prix, o)
}

# controles bloquants (stop) et avertissements (renvoyes) - appeles une fois au debut de l'analyse
validate_meb_params <- function(p, price_vars, admin1_in_data) {
  comp <- p$composantes %>% filter(secteur == "alimentaire")
  pb <- character(0)
  miss <- setdiff(comp$variable, price_vars)
  # article du panier absent des donnees (ex. version de l'outil sans cet article) : avertissement seulement -
  # le panier des cercles concernes est alors « non calcule » (note dans la feuille), le reste de l'analyse
  # (prix, SFM, analyse descriptive) est produit normalement
  if (length(miss)) cat("  ATTENTION (MEB) : article(s) du panier absent(s) des donnees : ", paste(miss, collapse = ", "),
                        " - panier non calcule la ou il entre (voir colonne Note)\n", sep = "")
  if (anyNA(comp$quantite_par_personne_mois)) pb <- c(pb, "quantite manquante ou non numerique dans la feuille composantes")
  z_miss <- setdiff(admin1_in_data, p$zones$admin1)
  if (length(z_miss)) pb <- c(pb, paste0("region(s) des donnees absente(s) de la feuille zones_cwg : ", paste(z_miss, collapse = ", ")))
  cer_ok <- comp$variable[comp$regle == "cereale_zone"]; tub_ok <- comp$variable[comp$regle == "tubercule_zone"]
  bad_c <- setdiff(paste0(unique(c(p$zones$cereale, p$zones_admin2$cereale[!is.na(p$zones_admin2$cereale)])), "_price_item"), cer_ok)
  bad_t <- setdiff(paste0(unique(c(p$zones$tubercule, p$zones_admin2$tubercule[!is.na(p$zones_admin2$tubercule)])), "_price_item"), tub_ok)
  if (length(bad_c)) pb <- c(pb, paste0("cereale(s) de zone sans ligne « cereale_zone » dans composantes : ", paste(bad_c, collapse = ", ")))
  if (length(bad_t)) pb <- c(pb, paste0("tubercule(s) de zone sans ligne « tubercule_zone » dans composantes : ", paste(bad_t, collapse = ", ")))
  if (!(p$min_prix >= 1)) pb <- c(pb, "min_prix_marche doit etre au moins 1")
  if (!(p$min_articles >= 1 && p$max_prudence >= p$min_articles)) pb <- c(pb, "min_articles_locaux doit etre au moins 1 et max_articles_prudence au moins egal a min_articles_locaux")
  if (length(pb)) stop("Fichier de parametres du MEB (", FICHIER_PARAMETRES_MEB, ") : ", paste(pb, collapse = " ; "))
  invisible(TRUE)
}

# lignes du panier d'une zone : articles « toutes » + la cereale et le tubercule de la zone (ou du cercle)
basket_lines <- function(p, cereale, tubercule) {
  p$composantes %>%
    filter(secteur == "alimentaire",
           regle == "toutes" |
             (regle == "cereale_zone" & variable == paste0(cereale, "_price_item")) |
             (regle == "tubercule_zone" & variable == paste0(tubercule, "_price_item")))
}

# 1. medianes par cercle (format long) : admin1_code, admin2_code, variable, n, mediane
market_price_medians <- function(clean_data, price_vars) {
  clean_data %>%
    select(admin1_code, admin2_code, all_of(price_vars)) %>%
    pivot_longer(all_of(price_vars), names_to = "variable", values_to = "prix") %>%
    mutate(prix = suppressWarnings(as.numeric(prix))) %>%
    filter(!is.na(prix), prix > 0) %>%
    group_by(admin1_code, admin2_code, variable) %>%
    summarise(n = n(), mediane = median(prix), .groups = "drop")
}

# medianes des medianes des cercles a un niveau superieur (region, zone, national)
level_medians <- function(cm, group_cols) {
  cm %>% group_by(across(all_of(group_cols)), variable) %>%
    summarise(n_cercles = n(), mediane = median(mediane), .groups = "drop")
}

# cout d'un panier : lines (variable, quantite...) + vecteur de prix nomme + sources ("local" = mesure au niveau
# lui-meme) + nombre de prix locaux (cercles) -> liste. Regles de suffisance : voir l'en-tete.
cost_basket <- function(lines, prices, sources, p, n_obs = NULL, niveau_lbl = "le cercle") {
  pr <- unname(prices[lines$variable]); src <- unname(sources[lines$variable])
  cost <- lines$quantite_par_personne_mois * pr
  lbl <- p$articles$libelle[match(lines$variable, p$articles$variable)]
  lbl[is.na(lbl)] <- lines$variable[is.na(lbl)]
  n_art <- nrow(lines); n_loc <- sum(src %in% "local")
  borrowed <- !is.na(src) & src != "local"
  nn <- if (!is.null(n_obs)) { z <- unname(n_obs[lines$variable]); ifelse(is.na(z), 0L, z) } else NULL
  seuil_txt <- paste0("au moins ", p$min_prix, " prix")
  notes <- character(0); statut <- "calcule"
  if (anyNA(pr)) {
    statut <- "non_calcule"
    notes <- c(notes, paste0("MEB non calculé : aucun prix, même de secours, pour ", paste(lbl[is.na(pr)], collapse = ", ")))
  } else if (n_loc < p$min_articles) {
    statut <- "insuffisant"
    notes <- c(notes, paste0("MEB non calculé : données insuffisantes (", n_loc, "/", n_art, " articles avec ", seuil_txt, " dans ", niveau_lbl, ", ",
                             p$min_articles, " requis)"))
  } else if (n_loc <= p$max_prudence) {
    statut <- "prudence"
    notes <- c(notes, paste0("À interpréter avec prudence : seulement ", n_loc, "/", n_art, " articles avec ", seuil_txt, " dans ", niveau_lbl))
  }
  total <- if (statut %in% c("calcule", "prudence")) sum(cost) else NA_real_
  share_b <- if (!anyNA(pr) && sum(cost) > 0) sum(cost[borrowed]) / sum(cost) else NA_real_
  if (statut %in% c("calcule", "prudence") && !is.na(share_b) && share_b > p$seuil_emprunt) {
    statut <- "prudence"
    notes <- c(notes, paste0("À interpréter avec prudence : ", round(100 * share_b), " % de la valeur vient de prix de secours"))
  }
  if (any(borrowed)) {
    det <- if (!is.null(nn)) paste0(lbl[borrowed], " (", nn[borrowed], " prix ; ", src[borrowed], ")") else paste0(lbl[borrowed], " (", src[borrowed], ")")
    notes <- c(notes, paste0("Prix de secours (moins de ", p$min_prix, " prix", if (!is.null(nn)) " dans le cercle" else "", ") : ", paste(det, collapse = ", ")))
  }
  groups <- tapply(cost, lines$groupe, function(z) if (anyNA(z)) NA_real_ else sum(z))
  if (is.na(total)) groups[] <- NA_real_
  list(total = total, menage = total * p$taille_menage, groupes = groups, part_empruntee = share_b,
       n_locaux = n_loc, n_articles = n_art, statut = statut,
       note = if (length(notes)) paste(notes, collapse = " | ") else NA_character_,
       detail = tibble(variable = lines$variable, groupe = lines$groupe, quantite = lines$quantite_par_personne_mois,
                       prix = pr, source = src, cout = cost))
}

# calcul complet : renvoie list(cercles, regions, zones, national, detail, medianes_*)
calculate_meb_alimentaire <- function(clean_data, p, price_vars) {
  zones <- p$zones
  cm <- market_price_medians(clean_data, price_vars) %>%
    left_join(select(zones, admin1_code = admin1, zone_cwg), by = "admin1_code") %>%
    mutate(local = n >= seuil_local(p, variable))
  cm_loc <- cm %>% filter(local)
  # medianes des niveaux superieurs : cercles ou l'article est mesure localement seulement
  reg_med <- level_medians(cm_loc, "admin1_code"); zon_med <- level_medians(cm_loc, "zone_cwg"); nat_med <- level_medians(cm_loc, character(0))
  nat_tous <- level_medians(cm, character(0))   # dernier recours : aucun cercle ne mesure l'article localement
  nat_vec <- setNames(nat_med$mediane, nat_med$variable); nat_tous_vec <- setNames(nat_tous$mediane, nat_tous$variable)
  lookup_vec <- function(df, key_col, key) { d <- df[df[[key_col]] == key, ]; setNames(d$mediane, d$variable) }

  # prix d'un niveau avec secours en cascade : sources = "local" (niveau lui-meme) puis les niveaux superieurs
  resolve <- function(vars, levels) {   # levels = list(nom = vecteur nomme de prix), dans l'ordre
    pr <- setNames(rep(NA_real_, length(vars)), vars); src <- setNames(rep(NA_character_, length(vars)), vars)
    for (nm in names(levels)) {
      v <- levels[[nm]]; take <- is.na(pr) & vars %in% names(v)
      pr[take] <- v[vars[take]]; src[take] <- nm
    }
    list(prix = pr, source = src)
  }
  secours <- function(a1, zone) list("région" = lookup_vec(reg_med, "admin1_code", a1), "zone du CWG" = lookup_vec(zon_med, "zone_cwg", zone),
                                     national = nat_vec, "national (tous les cercles)" = nat_tous_vec)
  admin_lbl <- clean_data %>% distinct(admin1_code, admin1_label, admin2_code, admin2_label)
  zone_of <- function(a1) zones$zone_cwg[match(a1, zones$admin1)]
  cer_tub <- function(a1, a2 = NA) {
    z <- zones[match(a1, zones$admin1), ]
    cer <- z$cereale; tub <- z$tubercule
    o <- p$zones_admin2[p$zones_admin2$admin2 %in% a2, ]
    if (nrow(o)) { if (!is.na(o$cereale[1]) && nzchar(o$cereale[1])) cer <- o$cereale[1]; if (!is.na(o$tubercule[1]) && nzchar(o$tubercule[1])) tub <- o$tubercule[1] }
    c(cereale = cer, tubercule = tub)
  }
  row_out <- function(level, a1, a1l, a2, a2l, zone, ct, b, n_unit) {
    g <- b$groupes
    tibble(niveau = level, admin1_code = a1, admin1_label = a1l, admin2_code = a2, admin2_label = a2l, zone_cwg = zone,
           cereale = ct[["cereale"]], tubercule = ct[["tubercule"]], n_unites = n_unit,
           meb_food_personne = b$total, meb_food_menage = b$menage, part_prix_empruntes = b$part_empruntee,
           n_articles_locaux = b$n_locaux, n_articles_panier = b$n_articles, statut = b$statut, note = b$note) %>%
      bind_cols(as_tibble(as.list(setNames(as.numeric(g), paste0("groupe__", names(g))))))
  }

  # --- cercles
  cercles <- list(); detail <- list()
  for (k in seq_len(nrow(admin_lbl))) {
    a <- admin_lbl[k, ]; zone <- zone_of(a$admin1_code); ct <- cer_tub(a$admin1_code, a$admin2_code)
    lines <- basket_lines(p, ct[["cereale"]], ct[["tubercule"]])
    tous <- cm[cm$admin2_code == a$admin2_code, ]; loc <- tous[tous$local, ]
    rs <- resolve(lines$variable, c(list(local = setNames(loc$mediane, loc$variable)), secours(a$admin1_code, zone)))
    n_obs <- setNames(tous$n, tous$variable)
    b <- cost_basket(lines, rs$prix, rs$source, p, n_obs, "le cercle")
    cercles[[k]] <- row_out("cercle", a$admin1_code, a$admin1_label, a$admin2_code, a$admin2_label, zone, ct, b, 1L)
    detail[[k]] <- b$detail %>% mutate(admin1_code = a$admin1_code, admin2_code = a$admin2_code, admin2_label = a$admin2_label,
                                       n_prix = unname(n_obs[variable]), mediane_cercle = unname(setNames(tous$mediane, tous$variable)[variable]),
                                       .before = 1)
  }
  cercles <- bind_rows(cercles) %>% arrange(admin1_label, admin2_label); detail <- bind_rows(detail)

  # --- regions
  regs <- admin_lbl %>% distinct(admin1_code, admin1_label)
  regions <- bind_rows(lapply(seq_len(nrow(regs)), function(k) {
    a <- regs[k, ]; zone <- zone_of(a$admin1_code); ct <- cer_tub(a$admin1_code)
    lines <- basket_lines(p, ct[["cereale"]], ct[["tubercule"]])
    s <- secours(a$admin1_code, zone); names(s)[1] <- "local"
    rs <- resolve(lines$variable, s)
    b <- cost_basket(lines, rs$prix, rs$source, p, NULL, "les cercles de la région")
    row_out("region", a$admin1_code, a$admin1_label, NA_character_, NA_character_, zone, ct, b, sum(admin_lbl$admin1_code == a$admin1_code))
  })) %>% arrange(admin1_label)

  # --- zones du CWG
  zlist <- sort(unique(zone_of(regs$admin1_code)))
  zones_out <- bind_rows(lapply(zlist, function(zn) {
    a1 <- zones$admin1[zones$zone_cwg == zn][1]; ct <- cer_tub(a1)
    lines <- basket_lines(p, ct[["cereale"]], ct[["tubercule"]])
    rs <- resolve(lines$variable, list(local = lookup_vec(zon_med, "zone_cwg", zn), national = nat_vec, "national (tous les cercles)" = nat_tous_vec))
    b <- cost_basket(lines, rs$prix, rs$source, p, NULL, "les cercles de la zone")
    row_out("zone", NA_character_, NA_character_, NA_character_, NA_character_, zn, ct, b, sum(zone_of(admin_lbl$admin1_code) == zn))
  }))

  # --- national : mediane des cercles calcules
  gcols <- grep("^groupe__", names(cercles), value = TRUE)
  ok <- !is.na(cercles$meb_food_personne)
  nat_note <- paste0("Médiane des coûts de ", sum(ok), " cercle(s) sur ", nrow(cercles),
                     if (sum(!ok)) paste0(" (sans les cercles aux données insuffisantes : ", paste(cercles$admin2_label[!ok], collapse = ", "), ")") else "",
                     " ; paniers différents selon la zone du CWG")
  national <- tibble(niveau = "national", admin1_code = NA_character_, admin1_label = NA_character_, admin2_code = NA_character_, admin2_label = NA_character_,
                     zone_cwg = NA_character_, cereale = NA_character_, tubercule = NA_character_, n_unites = sum(ok),
                     meb_food_personne = median(cercles$meb_food_personne, na.rm = TRUE),
                     meb_food_menage = median(cercles$meb_food_menage, na.rm = TRUE),
                     part_prix_empruntes = NA_real_, n_articles_locaux = NA_integer_, n_articles_panier = NA_integer_,
                     statut = if (any(ok)) "calcule" else "insuffisant", note = nat_note) %>%
    bind_cols(as_tibble(as.list(vapply(gcols, function(g) median(cercles[[g]], na.rm = TRUE), numeric(1)))))
  list(cercles = cercles, regions = regions, zones = zones_out, national = national, detail = detail,
       medianes_cercle = cm, medianes_region = reg_med, medianes_zone = zon_med, medianes_national = nat_med, medianes_national_tous = nat_tous)
}
