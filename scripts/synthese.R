################################################################################
# ICSM MALI - PAGE DE SYNTHESE MENSUELLE (HTML autonome, sourcee par 3_analyse_mensuelle.R)
################################################################################
# build_synthese_html(d) : une page en francais, a partager en interne, avec les chiffres du mois utiles a la fiche
# d'information (meme structure que la fiche ICSM de decembre 2025) :
#   chiffres cles ; carte des cercles (cout du MEB alimentaire sur une echelle d'intensite) ; evolution des prix (si le
#   mois precedent a ete importe) ; cercles a surveiller ; fonctionnalite des marches (score par cercle et par
#   dimension, carte, points d'attention, puis acces, disponibilite, stocks, approvisionnement, clients et vendeurs) ;
#   nettoyage des donnees. Pas de niveau « région » ni « zone du CWG » (retires du classeur, 04 et 05/12/2026).
# Graphiques en SVG integre (aucune bibliotheque a l'execution). Cartes : contours des regions
# (ressources/MLI_regions_svg.csv) et chefs-lieux des cercles (ressources/MLI_cercles_svg.csv), construits par
# 06.scripts/MLI_dashboard_carte_regions.R. Couleurs : rampe bleue sequentielle pour le MEB (clair = moins cher) ;
# classes du SFM avec les couleurs de la feuille « Score de Fonctionnalité » ; parts de commercants en bleu ;
# rouge / bleu pour les hausses / baisses de prix ; aqua / orange pour les hausses / baisses de clients et vendeurs.
# Chaque barre / point / bloc a une infobulle (survol) et chaque graphique a son tableau ou sa liste.
################################################################################

SYN_COUL <- list(serie = "#257de0", hausse = "#ec4647", baisse = "#257de0", neutre = "#e3e3e3", encre = "#191919",
                 encre2 = "#666666", grille = "#e7e7e7", axe = "#c2c2c2", fond_page = "#f9f9f9",
                 plus = "#00b894", moins = "#f47230", nsp = "#c2c2c2")
SYN_MIN_REP <- 5   # nombre minimum de commercants pour classer un cercle (« cercles les plus concernés »)

syn_esc <- function(x) { x <- gsub("&", "&amp;", as.character(x), fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); x <- gsub(">", "&gt;", x, fixed = TRUE); gsub("\"", "&quot;", x, fixed = TRUE) }
syn_n <- function(x, d = 0) ifelse(is.na(x), "–", gsub(" ", " ", formatC(round(x, d), format = "f", digits = d, big.mark = " ", decimal.mark = ","), fixed = TRUE))   # milliers : espace insecable (« 70 382 » jamais coupe)
syn_pct <- function(x, d = 1) ifelse(is.na(x), "–", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), formatC(abs(100 * x), format = "f", digits = d, decimal.mark = ","), " %"))
syn_pc <- function(p) ifelse(is.na(p), "–", paste0(formatC(100 * p, format = "f", digits = 0), " %"))   # part, sans signe

# barre horizontale : extremite arrondie de 4 px cote donnee, carree cote ligne de base (x0)
syn_barre <- function(x0, y, w, h, coul, titre) {
  if (is.na(w) || w <= 0) return("")
  r <- min(4, w, h / 2)
  sprintf("<path d='M%.1f %.1f h%.1f a%.1f %.1f 0 0 1 %.1f %.1f v%.1f a%.1f %.1f 0 0 1 %.1f %.1f h%.1f Z' fill='%s'><title>%s</title></path>",
          x0, y, w - r, r, r, r, r, h - 2 * r, r, r, -r, r, -(w - r), coul, syn_esc(titre))
}
# barre horizontale vers la gauche (valeurs negatives) : arrondi cote donnee (a gauche)
syn_barre_g <- function(x0, y, w, h, coul, titre) {
  if (is.na(w) || w <= 0) return("")
  r <- min(4, w, h / 2)
  sprintf("<path d='M%.1f %.1f h%.1f a%.1f %.1f 0 0 0 %.1f %.1f v%.1f a%.1f %.1f 0 0 0 %.1f %.1f h%.1f Z' fill='%s'><title>%s</title></path>",
          x0, y, -(w - r), r, r, -r, r, h - 2 * r, r, r, r, r, w - r, coul, syn_esc(titre))
}

#-------------------------------------------------------------------------------
# Cartes de points (un point par cercle evalue, au chef-lieu du cercle)
#-------------------------------------------------------------------------------
# Rampe sequentielle bleue de la reference dataviz (pas 100, 250, 400, 550, 700) pour le cout du MEB : 5 classes
# (quintiles des cercles calcules, bornes arrondies). Hachures : cercle evalue sans MEB calcule.
SYN_RAMPE <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")
SYN_FOND_REG <- "#ebebeb"   # fond des regions : gris clair neutre, sous les points
SYN_CONTOUR_PT <- "#4d4d4d" # contour fin des points : les points clairs restent visibles sur le fond gris
SYN_DEFS_HACH <- paste0("<defs><pattern id='hachures' width='5' height='5' patternUnits='userSpaceOnUse' patternTransform='rotate(45)'>",
                        "<rect width='5' height='5' fill='#ffffff'/><line x1='0' y1='0' x2='0' y2='5' stroke='#7a7a7a' stroke-width='1.6'/></pattern></defs>")

syn_bornes <- function(v, n = length(SYN_RAMPE)) {
  v <- v[!is.na(v)]
  if (length(v) < 2 || diff(range(v)) == 0) return(numeric(0))
  unite <- 10^max(0, floor(log10(stats::median(v))) - 1)                     # ex. 50 000 -> arrondi au millier
  b <- unique(round(stats::quantile(v, probs = seq_len(n - 1) / n, names = FALSE) / unite) * unite)
  b[b > min(v) & b <= max(v)]
}
syn_classe <- function(x, b) ifelse(is.na(x), NA_integer_, findInterval(x, b) + 1L)

# carte : contours des regions ; pts : positions des chefs-lieux (admin2, x, y) ; v : un point par cercle
# (admin2_code, fill, titre, etiquette = NA si pas d'etiquette). Etiquettes selectives (quelques cercles seulement,
# jamais une valeur sur chaque point), placees a droite, a gauche, au-dessus ou au-dessous du point : la premiere
# position qui ne chevauche ni une autre etiquette ni un point est retenue.
syn_carte_points <- function(carte, pts, v, aria, r = 7) {
  if (is.null(carte) || !nrow(carte) || is.null(pts) || !nrow(pts)) return("")
  vb <- carte$viewbox[1]; dims <- as.numeric(strsplit(vb, " ")[[1]]); W <- dims[3]; H <- dims[4]
  s <- paste0("<svg viewBox='", vb, "' class='carte' role='img' aria-label='", syn_esc(aria), "'>", SYN_DEFS_HACH)
  for (k in seq_len(nrow(carte))) s <- paste0(s, sprintf("<path d='%s' fill='%s' stroke='#ffffff' stroke-width='1.5' stroke-linejoin='round'><title>%s</title></path>",
                                                     carte$chemin[k], SYN_FOND_REG, syn_esc(carte$nom[k])))
  v$x <- pts$x[match(v$admin2_code, pts$admin2)]; v$y <- pts$y[match(v$admin2_code, pts$admin2)]
  v <- v[!is.na(v$x), , drop = FALSE]
  v <- v[order(!is.na(v$etiquette)), , drop = FALSE]   # points etiquetes dessines en dernier (au-dessus)
  for (i in seq_len(nrow(v))) s <- paste0(s, sprintf("<circle cx='%.1f' cy='%.1f' r='%g' fill='%s' stroke='%s' stroke-width='1.2'><title>%s</title></circle>",
                                                   v$x[i], v$y[i], r, v$fill[i], SYN_CONTOUR_PT, syn_esc(v$titre[i])))
  lab <- v[!is.na(v$etiquette), , drop = FALSE]
  # obstacles : les points (boite un peu reduite : une etiquette peut effleurer un point, jamais une autre etiquette)
  occupe <- lapply(seq_len(nrow(v)), function(i) c(v$x[i] - r + 1.5, v$y[i] - r + 1.5, 2 * r - 3, 2 * r - 3))
  recouvre <- function(b) sum(vapply(occupe, function(o) max(0, min(b[1] + b[3], o[1] + o[3]) - max(b[1], o[1])) * max(0, min(b[2] + b[4], o[2] + o[4]) - max(b[2], o[2])), 0))
  # 8 positions autour du point : droite, gauche, puis les diagonales, puis dessus / dessous (ligne de base du texte)
  pos <- list(c(r + 4, 4, 1), c(-(r + 4), 4, -1), c(r - 1, -(r + 2), 1), c(r - 1, r + 12, 1), c(-(r - 1), -(r + 2), -1), c(-(r - 1), r + 12, -1),
              c(0, -(r + 5), 0), c(0, r + 15, 0))
  for (i in seq_len(nrow(lab))) {
    w <- nchar(lab$etiquette[i]) * 6.8 + 2; x <- lab$x[i]; y <- lab$y[i]
    cand <- lapply(pos, function(p) {
      tx <- x + p[1]; ty <- y + p[2]
      x0 <- if (p[3] > 0) tx - 1 else if (p[3] < 0) tx - w + 1 else tx - w / 2
      list(b = c(x0, ty - 11, w, 14), tx = tx, ty = ty, a = if (p[3] > 0) "start" else if (p[3] < 0) "end" else "middle")
    })
    dedans <- vapply(cand, function(cc) cc$b[1] >= 0 && cc$b[1] + cc$b[3] <= W && cc$b[2] >= 0 && cc$b[2] + cc$b[4] <= H, TRUE)
    gene <- vapply(cand, function(cc) recouvre(cc$b), 0) + ifelse(dedans, 0, 1e6)
    j <- which.min(gene)   # premiere position sans recouvrement, sinon celle qui recouvre le moins
    occupe[[length(occupe) + 1]] <- cand[[j]]$b
    s <- paste0(s, sprintf("<text x='%.1f' y='%.1f' class='pt-lab' text-anchor='%s'>%s</text>", cand[[j]]$tx, cand[[j]]$ty, cand[[j]]$a, syn_esc(lab$etiquette[i])))
  }
  paste0(s, "</svg>")
}

# carte du MEB alimentaire par cercle (demandes utilisateur des 04 et 05/12/2026 : echelle d'intensite, par cercle)
syn_carte_meb <- function(carte, pts, cer, nat) {
  if (is.null(cer) || !nrow(cer)) return("")
  b <- syn_bornes(cer$cout)
  rampe <- SYN_RAMPE[if (length(b) + 1 < length(SYN_RAMPE)) round(seq(1, length(SYN_RAMPE), length.out = length(b) + 1)) else seq_along(SYN_RAMPE)]
  ok <- !is.na(cer$cout)
  fill <- ifelse(ok, rampe[pmax(1L, syn_classe(cer$cout, b))], "url(#hachures)")
  titre <- ifelse(ok, paste0(cer$cercle, " (", cer$region, ") : ", syn_n(cer$cout), " XOF par personne et par mois (", syn_pct(cer$cout / nat - 1), " par rapport à l'ensemble des marchés)"),
                  paste0(cer$cercle, " (", cer$region, ") : MEB non calculé (", cer$etat, ")"))
  o <- order(cer$cout, decreasing = TRUE, na.last = NA)
  sel <- unique(c(head(o, 3), tail(o, 3)))
  et <- rep(NA_character_, nrow(cer)); et[sel] <- paste0(cer$cercle[sel], " ", syn_n(cer$cout[sel]))
  v <- data.frame(admin2_code = cer$admin2_code, fill = fill, titre = titre, etiquette = et, stringsAsFactors = FALSE)
  paste0(syn_carte_points(carte, pts, v, "Coût du panier alimentaire du MEB par cercle (échelle de couleur)"),
         syn_legende_intensite(b, rampe, cer$cout, nat,
                               paste0("<span class='leg'>XOF par personne et par mois, un point par cercle (marché)</span>",
                                      if (any(!ok)) "<span class='leg'><span class='sw hach'></span>Cercle évalué, MEB non calculé (données insuffisantes)</span>" else "")))
}

# legende d'intensite : barre de couleurs graduee (une case par classe), bornes en XOF sous les jonctions, repere de
# l'ensemble des marches au-dessus, puis les notes (cas sans couleur)
syn_legende_intensite <- function(b, rampe, v, nat, notes = "") {
  v <- v[!is.na(v)]
  if (!length(v)) return("")
  W <- 460; x0 <- 10; hb <- 14; y0 <- 26; nc <- length(rampe); wc <- (W - 2 * x0) / nc
  s <- sprintf("<svg viewBox='0 0 %d 66' class='leg-int' role='img' aria-label='Échelle des coûts'>", W)
  for (i in seq_len(nc)) {
    s <- paste0(s, sprintf("<rect x='%.1f' y='%d' width='%.1f' height='%d' fill='%s'><title>%s</title></rect>", x0 + (i - 1) * wc + if (i > 1) 1 else 0, y0, wc - if (i > 1) 1 else 0, hb, rampe[i],
                                 syn_esc(if (nc == 1) "tous les cercles" else if (i == 1) paste0("moins de ", syn_n(b[1]), " XOF") else if (i == nc) paste0(syn_n(b[nc - 1]), " XOF et plus") else paste0(syn_n(b[i - 1]), " à ", syn_n(b[i]), " XOF"))))
  }
  bords <- c(min(v), b, max(v))
  for (i in seq_along(bords)) s <- paste0(s, sprintf("<text x='%.1f' y='%d' class='val2' text-anchor='%s'>%s</text>", x0 + (i - 1) * wc, y0 + hb + 15,
                                                     if (i == 1) "start" else if (i == length(bords)) "end" else "middle", syn_n(bords[i])))
  if (!is.na(nat)) {
    k <- syn_classe(nat, b); lo <- bords[k]; hi <- bords[k + 1]
    xn <- x0 + (k - 1) * wc + if (is.finite(hi - lo) && hi > lo) wc * min(1, max(0, (nat - lo) / (hi - lo))) else wc / 2
    s <- paste0(s, sprintf("<path d='M%.1f %d l-5 -7 h10 Z' fill='%s'/>", xn, y0 - 1, SYN_COUL$encre),
                sprintf("<text x='%.1f' y='%d' class='val2' text-anchor='%s'>Ensemble des marchés : %s</text>", xn, y0 - 10,
                        if (xn < W * 0.25) "start" else if (xn > W * 0.75) "end" else "middle", syn_n(nat)))
  }
  paste0(s, "</svg><div class='legende'>", notes, "</div>")
}

# carte du score de fonctionnalite par cercle : un point par cercle, couleur de sa classe ; etiquettes : les 3 scores
# les plus bas
syn_carte_sfm <- function(carte, pts, sfm, couleurs) {
  if (is.null(sfm) || !nrow(sfm)) return("")
  fill <- unname(couleurs[sfm$classe]); fill[is.na(fill)] <- "#c2c2c2"
  titre <- paste0(sfm$cercle, " (", sfm$region, ") : ", ifelse(is.na(sfm$total), "score non calculé", paste0(syn_n(sfm$total), " %")), " – ", sfm$classe)
  sel <- head(order(sfm$total, na.last = NA), 3)
  et <- rep(NA_character_, nrow(sfm)); et[sel] <- paste0(sfm$cercle[sel], " ", syn_n(sfm$total[sel]), " %")
  v <- data.frame(admin2_code = sfm$admin2_code, fill = fill, titre = titre, etiquette = et, stringsAsFactors = FALSE)
  syn_carte_points(carte, pts, v, "Score de fonctionnalité des marchés par cercle")
}

#-------------------------------------------------------------------------------
# Graphiques
#-------------------------------------------------------------------------------
# evolution des prix : barres divergentes (hausses en rouge, baisses en bleu), les 5 plus fortes de chaque cote
syn_graph_evolution <- function(ev) {
  ev <- ev[!is.na(ev$evolution), ]
  if (!nrow(ev)) return("")
  h <- head(ev[ev$evolution > 0, ][order(-ev$evolution[ev$evolution > 0]), ], 5); b <- head(ev[ev$evolution < 0, ][order(ev$evolution[ev$evolution < 0]), ], 5)
  sel <- rbind(h, b[rev(seq_len(nrow(b))), , drop = FALSE])
  if (!nrow(sel)) return("<p class='note'>Aucune hausse ni baisse de prix ce mois-ci.</p>")
  W <- 680; g <- 230; dr <- 70; hb <- 18; pas <- 28; H <- 20 + pas * nrow(sel)
  m <- max(abs(sel$evolution)) * 1.1; x0 <- g + (W - g - dr) / 2; sc <- function(v) ((W - g - dr) / 2) * abs(v) / m
  s <- sprintf("<svg viewBox='0 0 %d %d' class='graph' role='img' aria-label='Plus fortes évolutions des prix'>", W, H)
  for (i in seq_len(nrow(sel))) {
    y <- 10 + (i - 1) * pas; e <- sel$evolution[i]
    titre <- paste0(sel$article[i], " : ", syn_pct(e), " (", syn_n(sel$prec[i]), " -> ", syn_n(sel$cur[i]), " XOF par ", sel$unite[i], ")")
    s <- paste0(s, sprintf("<text x='%d' y='%.1f' class='lab' text-anchor='end'>%s</text>", g - 10, y + hb / 2 + 4, syn_esc(sel$article[i])))
    if (e > 0) s <- paste0(s, syn_barre(x0, y, sc(e), hb, SYN_COUL$hausse, titre), sprintf("<text x='%.1f' y='%.1f' class='val'>%s</text>", x0 + sc(e) + 6, y + hb / 2 + 4, syn_pct(e)))
    else s <- paste0(s, syn_barre_g(x0, y, sc(e), hb, SYN_COUL$baisse, titre), sprintf("<text x='%.1f' y='%.1f' class='val' text-anchor='end'>%s</text>", x0 - sc(e) - 6, y + hb / 2 + 4, syn_pct(e)))
  }
  s <- paste0(s, sprintf("<line x1='%.1f' x2='%.1f' y1='4' y2='%d' stroke='%s' stroke-width='1'/>", x0, x0, H - 4, SYN_COUL$axe))
  paste0(s, "</svg>")
}

# Barres en HTML (et non en SVG) pour les parts de commercants : le texte garde sa taille normale quelle que soit la
# largeur de la colonne (un SVG a viewBox fixe reduisait les libelles a 8 px dans une demi-colonne).
# parts (0-1) : une barre par ligne, libelle au-dessus (les libelles des choix sont longs), valeur alignee a droite ;
# une seule serie -> pas de legende, le titre de la sous-partie la nomme
syn_graph_parts <- function(df, aria, coul = SYN_COUL$serie) {
  if (is.null(df) || !nrow(df)) return("")
  lignes <- vapply(seq_len(nrow(df)), function(i) {
    p <- df$pct[i]
    titre <- paste0(df$label[i], " : ", syn_pc(p), if (!is.null(df$n)) paste0(" (", df$n[i], " commerçants)") else "")
    sprintf("<div class='hb' title='%s'><div class='hb-lab'>%s</div><div class='hb-ligne'><div class='hb-piste'><div class='hb-barre' style='width:%.1f%%;background:%s'></div></div><span class='hb-val'>%s</span></div></div>",
            syn_esc(titre), syn_esc(df$label[i]), if (is.na(p)) 0 else 100 * max(0, min(1, p)), coul, syn_pc(p))
  }, "")
  paste0("<div class='hbars' role='group' aria-label='", syn_esc(aria), "'>", paste0(lignes, collapse = ""), "</div>")
}

# segments d'une barre empilee (flex : largeurs proportionnelles, 2 px d'espace entre segments)
syn_segments <- function(parts, coul, encre, titres, txt, min_txt = 0.07, bord = NULL) {
  paste0(vapply(names(parts)[parts > 0], function(k) sprintf("<div class='seg' style='flex:%.4f 1 0;background:%s;color:%s%s' title='%s'>%s</div>",
                                                            parts[[k]], coul[[k]], encre[[k]], if (!is.null(bord) && k %in% bord) ";border:1px solid #c2c2c2" else "",
                                                            syn_esc(titres[[k]]), if (parts[[k]] >= min_txt) txt[[k]] else ""), ""), collapse = "")
}

# reponses « a augmenté / est resté le même / a diminué » : une barre empilee a 100 % par question ; part inscrite dans
# le segment s'il est assez large ; legende commune au-dessus
syn_graph_empile <- function(lignes, aria) {
  lignes <- Filter(Negate(is.null), lignes)
  if (!length(lignes)) return("")
  cats <- c(augmente = "A augmenté", reste_le_meme = "Est resté le même", diminue = "A diminué", nsp = "Ne sait pas / pas de réponse")
  coul <- c(augmente = SYN_COUL$plus, reste_le_meme = SYN_COUL$neutre, diminue = SYN_COUL$moins, nsp = "#ffffff")
  encre <- c(augmente = "#0b0b0b", reste_le_meme = "#0b0b0b", diminue = "#0b0b0b", nsp = "#666666")
  rangs <- vapply(lignes, function(l) paste0("<div class='emp'><div class='emp-lab'>", syn_esc(l$titre), "</div><div class='emp-barre'>",
    syn_segments(l$parts, coul, encre, setNames(paste0(l$titre, " – ", cats, " : ", syn_pc(l$parts[names(cats)]), " (", l$n, " commerçants)"), names(cats)),
                 setNames(syn_pc(l$parts[names(cats)]), names(cats)), bord = "nsp"), "</div></div>"), "")
  paste0("<div class='legende'>", paste0(vapply(names(cats), function(k) sprintf("<span class='leg'><span class='sw' style='background:%s'></span>%s</span>", coul[[k]], cats[[k]]), ""), collapse = ""), "</div>",
         "<div class='hbars' role='group' aria-label='", syn_esc(aria), "'>", paste0(rangs, collapse = ""), "</div>")
}

# classes du SFM : barre segmentee (une partie par classe, nombre de cercles inscrit si la place le permet)
syn_barre_sfm <- function(cl, couleurs, texte) {
  n <- table(factor(cl, levels = names(couleurs))); n <- n[n > 0]
  if (!length(n)) return("")
  parts <- setNames(as.numeric(n) / sum(n), names(n))
  barre <- paste0("<div class='emp-barre sfm' role='img' aria-label='Classification des cercles'>",
                  syn_segments(parts, couleurs, texte, setNames(paste0(names(n), " : ", as.integer(n), " cercle(s)"), names(n)), setNames(as.character(as.integer(n)), names(n)),
                               min_txt = 0.05, bord = names(n)), "</div>")
  leg <- paste0("<div class='legende'>", paste0(vapply(names(n), function(k) sprintf("<span class='leg'><span class='sw' style='background:%s'></span>%s (%d)</span>",
                couleurs[[k]], syn_esc(k), n[[k]]), ""), collapse = ""), "</div>")
  paste0(barre, leg)
}

syn_table <- function(df, num = character(0)) {
  h <- paste0("<tr>", paste0("<th>", syn_esc(names(df)), "</th>", collapse = ""), "</tr>")
  b <- vapply(seq_len(nrow(df)), function(i) paste0("<tr>", paste0(vapply(names(df), function(n) {
    v <- df[[n]][i]; paste0("<td", if (n %in% num) " class='num'" else "", ">", if (is.na(v)) "–" else syn_esc(v), "</td>")
  }, ""), collapse = ""), "</tr>"), "")
  paste0("<table>", h, paste0(b, collapse = ""), "</table>")
}

# tableau du SFM par cercle (comme la fiche d'information) : region affichee une seule fois par groupe, dimensions sous
# la moitie de leur maximum surlignees, classe dans une pastille de sa couleur ; ligne « Ensemble des marches » en tete
syn_table_sfm <- function(sfm, nat, couleurs, texte, maxima) {
  dims <- names(maxima)
  ent <- c("Région", "Cercle", paste0(c("Accessibilité", "Disponibilité", "Abordabilité", "Résilience de l'approvisionnement", "Infrastructures"), " (", maxima, ")"), "Score total", "Classification")
  h <- paste0("<tr>", paste0("<th>", syn_esc(ent), "</th>", collapse = ""), "</tr>")
  cellules <- function(r) paste0(vapply(dims, function(k) {
    v <- r[[k]]; bas <- !is.na(v) && v < maxima[[k]] / 2
    paste0("<td class='num", if (bas) " bas" else "", "'", if (bas) " title='sous la moitié du maximum'" else "", ">", syn_n(v), "</td>")
  }, ""), collapse = "")
  pastille <- function(cl) if (is.na(cl)) "–" else sprintf("<span class='pastille' style='background:%s;color:%s'>%s</span>",
                                                            if (cl %in% names(couleurs)) couleurs[[cl]] else "#c2c2c2", if (cl %in% names(texte)) texte[[cl]] else "#0b0b0b", syn_esc(cl))
  lignes <- paste0("<tr class='nat'><td colspan='2'>Ensemble des marchés (médiane des cercles)</td>", cellules(nat), "<td class='num'>", syn_n(nat$total), " %</td><td>", pastille(nat$classe), "</td></tr>")
  sfm <- sfm[order(sfm$region, sfm$cercle), , drop = FALSE]
  for (i in seq_len(nrow(sfm))) {
    r <- sfm[i, ]; prem <- i == 1 || sfm$region[i] != sfm$region[i - 1]
    lignes <- paste0(lignes, "<tr", if (prem && i > 1) " class='grp'" else "", "><td>", if (prem) syn_esc(r$region) else "", "</td><td>", syn_esc(r$cercle), "</td>", cellules(r),
                     "<td class='num'><b>", ifelse(is.na(r$total), "–", paste0(syn_n(r$total), " %")), "</b></td><td>", pastille(r$classe), "</td></tr>")
  }
  paste0("<table class='sfm'>", h, lignes, "</table>")
}

#-------------------------------------------------------------------------------
# Indicateurs de fonctionnalite tires du questionnaire (pour la fiche d'information)
#-------------------------------------------------------------------------------
# Parts calculees sur les commercants qui ont repondu a la question (« ne sait pas » compris), comme dans la feuille
# « Analyse » du classeur : les chiffres se retrouvent donc dans le classeur. Chaque bloc est omis sans erreur si sa
# question n'existe pas dans les donnees (changement d'outil).
syn_libs <- function(q, survey, choices) {
  if (is.null(survey) || is.null(choices) || !q %in% survey$name) return(character(0))
  l <- sub("^select_(one|multiple)\\s+", "", trimws(survey$type[match(q, survey$name)]))
  ch <- choices[choices$list_name %in% l, , drop = FALSE]
  setNames(as.character(ch$label), ch$name)
}
syn_codes <- function(cd, q) {
  if (!q %in% names(cd)) return(NULL)
  x <- trimws(as.character(cd[[q]])); x[x %in% ""] <- NA
  lapply(strsplit(x, " +"), function(z) z[!is.na(z) & nzchar(z)])
}
# flag : TRUE / FALSE par commercant, NA si pas de reponse -> part nationale et par cercle
syn_agrege <- function(flag, cd) {
  par <- tibble::tibble(admin2_code = cd$admin2_code, cercle = cd$admin2_label, region = cd$admin1_label, f = flag) %>%
    dplyr::filter(!is.na(f)) %>% dplyr::group_by(admin2_code, cercle, region) %>% dplyr::summarise(n = dplyr::n(), pct = mean(f), .groups = "drop")
  n <- sum(!is.na(flag))
  list(n = n, pct = if (n) mean(flag, na.rm = TRUE) else NA_real_, cercles = par)
}
syn_top <- function(par, k = 3, min_n = SYN_MIN_REP, desc = TRUE) {
  if (is.null(par) || !nrow(par)) return(par)
  par <- par[par$n >= min_n & !is.na(par$pct), , drop = FALSE]
  head(par[order(if (desc) -par$pct else par$pct, -par$n), , drop = FALSE], k)
}
syn_txt_cercles <- function(top, unite = "commerçants") if (is.null(top) || !nrow(top)) "–" else
  paste0(top$cercle, " (", top$region, ") ", syn_pc(top$pct), " des ", top$n, " ", unite, collapse = " ; ")
# raisons citees : part des repondants a la question qui citent chaque choix (hors exclure)
syn_raisons <- function(lst, exclure, libs, k = 6) {
  rep <- vapply(lst, length, 1L) > 0
  if (!any(rep)) return(NULL)
  codes <- unlist(lapply(lst[rep], unique)); codes <- codes[!codes %in% exclure]
  if (!length(codes)) return(NULL)
  t <- sort(table(codes), decreasing = TRUE)
  lab <- unname(libs[names(t)]); lab[is.na(lab)] <- names(t)[is.na(lab)]
  head(data.frame(code = names(t), label = lab, n = as.integer(t), pct = as.integer(t) / sum(rep), stringsAsFactors = FALSE), k)
}
syn_flag_sm <- function(lst, exclure) vapply(lst, function(z) if (!length(z)) NA else any(!z %in% exclure), NA)

SYN_CATEGORIES_APPRO <- c(grain = "Céréales", fresh_produce = "Fruits et légumes", animal_product = "Viandes, poissons et œufs",
                          nuts_legumes = "Légumineuses (niébé)", refined_food_and_drink = "Lait en poudre", condiment = "Huile et sucre",
                          household_nfi = "Moustiquaires", personal_hygiene = "Produits d'hygiène", water = "Eau en sachet",
                          energy = "Produits énergétiques")

# cd : entretiens avec consentement (clean_data) ; lib_article(<article>) -> libelle ; survey / choices : outil Kobo
syn_indicateurs_fonct <- function(cd, survey, choices, lib_article) {
  out <- list(); nsp <- c("nsp", "nspr")
  lib_q <- function(q) syn_libs(q, survey, choices)
  # --- acces au marche : problemes physiques (AC.1) et difficultes financieres des clients (AF.2)
  q <- "mfs_ac1_physical_access_mkt_issues_sm"; l <- syn_codes(cd, q)
  if (!is.null(l)) { ex <- c("aucun", nsp); out$acces_phys <- c(syn_agrege(syn_flag_sm(l, ex), cd), list(raisons = syn_raisons(l, ex, lib_q(q)))) }
  q <- "mfs_af2_financial_challenges_customers_sm"; l <- syn_codes(cd, q)
  if (!is.null(l)) { ex <- c("clients_aucun_probleme_financier", nsp); out$acces_fin <- c(syn_agrege(syn_flag_sm(l, ex), cd), list(raisons = syn_raisons(l, ex, lib_q(q)))) }
  # --- transport des marchandises (routes)
  q <- "MLI_road_transport_difficulty_sm"; l <- syn_codes(cd, q)
  if (!is.null(l)) {
    ex <- c("non_aucune", nsp); out$transport <- c(syn_agrege(syn_flag_sm(l, ex), cd), list(raisons = syn_raisons(l, ex, lib_q(q))))
    if (!is.null(out$transport$raisons)) out$transport$raisons$label <- sub("^Oui, à cause", "À cause", out$transport$raisons$label)   # « Oui, à cause de la saison » -> « À cause de la saison »
  }
  # --- disponibilite : part des commercants qui jugent l'article peu (« disponibilité limitée ») ou pas disponible
  av <- grep("_availability_market_item$", names(cd), value = TRUE)
  if (length(av)) {
    art <- do.call(rbind, lapply(av, function(v) {
      x <- as.character(cd[[v]]); rep <- !is.na(x) & nzchar(x)
      if (!any(rep)) return(NULL)
      data.frame(variable = v, article = lib_article(sub("_availability_market_item$", "", v)), n = sum(rep),
                 pct = mean(x[rep] %in% c("disponibilite_limitee", "totalement_indisponible")), pct_indisp = mean(x[rep] %in% "totalement_indisponible"), stringsAsFactors = FALSE)
    }))
    cas <- do.call(rbind, lapply(av, function(v) {
      x <- as.character(cd[[v]]); f <- ifelse(!is.na(x) & nzchar(x), x %in% c("disponibilite_limitee", "totalement_indisponible"), NA)
      p <- syn_agrege(f, cd)$cercles; if (!nrow(p)) return(NULL)
      p$article <- lib_article(sub("_availability_market_item$", "", v)); p
    }))
    if (!is.null(art)) out$dispo <- list(articles = art[order(-art$pct), , drop = FALSE],
                                         cas = if (!is.null(cas)) head(cas[cas$n >= 3, , drop = FALSE][order(-cas$pct[cas$n >= 3], -cas$n[cas$n >= 3]), , drop = FALSE], 6) else NULL)
  }
  # --- stocks : duree du stock - delai de reapprovisionnement (jours), par commercant, puis mediane par cercle (RE.1)
  sd <- grep("_stock_duration_days_item$", names(cd), value = TRUE)
  if (length(sd)) {
    al <- do.call(rbind, lapply(sd, function(v) {
      rw <- sub("_stock_duration_days_item$", "_restock_wait_days_item", v); if (!rw %in% names(cd)) return(NULL)
      a <- suppressWarnings(as.numeric(cd[[v]])); b <- suppressWarnings(as.numeric(cd[[rw]])); ok <- !is.na(a) & !is.na(b)
      if (!any(ok)) return(NULL)
      tibble::tibble(admin2_code = cd$admin2_code[ok], cercle = cd$admin2_label[ok], region = cd$admin1_label[ok], a = a[ok], b = b[ok]) %>%
        dplyr::group_by(admin2_code, cercle, region) %>% dplyr::summarise(n = dplyr::n(), stock = stats::median(a), delai = stats::median(b), ecart = stats::median(a - b), .groups = "drop") %>%
        dplyr::mutate(article = lib_article(sub("_stock_duration_days_item$", "", v)))
    }))
    if (!is.null(al) && nrow(al)) {
      al <- al[al$n >= 3, , drop = FALSE]
      out$stocks <- list(negatifs = al[al$ecart < 0, , drop = FALSE][order(al$ecart[al$ecart < 0], -al$n[al$ecart < 0]), , drop = FALSE], n_paires = nrow(al))
    }
  }
  q <- "MLI_cfa_stock_level_so"
  if (q %in% names(cd)) { x <- as.character(cd[[q]]); out$stock_bas <- syn_agrege(ifelse(!is.na(x) & nzchar(x), x %in% c("p25_49", "p1_24", "aucun"), NA), cd) }
  # --- approvisionnement : difficultes du mois dernier par categorie de produits, puis raisons (toutes categories)
  cats <- names(SYN_CATEGORIES_APPRO)[paste0(names(SYN_CATEGORIES_APPRO), "_restocking_difficulty_ctgy") %in% names(cd)]
  if (length(cats)) {
    parcat <- do.call(rbind, lapply(cats, function(k) {
      x <- as.character(cd[[paste0(k, "_restocking_difficulty_ctgy")]]); rep <- !is.na(x) & nzchar(x)
      if (!any(rep)) return(NULL)
      data.frame(cat = k, label = SYN_CATEGORIES_APPRO[[k]], n = sum(rep), pct = mean(x[rep] == "oui"), stringsAsFactors = FALSE)
    }))
    diff_oui <- Reduce(`|`, lapply(cats, function(k) as.character(cd[[paste0(k, "_restocking_difficulty_ctgy")]]) %in% "oui"))
    rs <- intersect(paste0(cats, "_restocking_difficulty_reasons_ctgy"), names(cd))
    raisons <- NULL
    if (length(rs) && any(diff_oui)) {
      codes <- lapply(seq_len(nrow(cd)), function(i) if (!diff_oui[i]) character(0) else unique(unlist(lapply(rs, function(q) { z <- trimws(as.character(cd[[q]][i])); if (is.na(z) || !nzchar(z)) character(0) else strsplit(z, " +")[[1]] }))))
      libs <- unlist(lapply(rs, lib_q)); libs <- libs[!duplicated(names(libs))]
      raisons <- syn_raisons(codes[diff_oui], nsp, libs)
    }
    grain <- if ("grain" %in% cats) { x <- as.character(cd$grain_restocking_difficulty_ctgy); syn_agrege(ifelse(!is.na(x) & nzchar(x), x == "oui", NA), cd) } else NULL
    out$appro <- list(categories = if (!is.null(parcat)) parcat[order(-parcat$pct), , drop = FALSE] else NULL, raisons = raisons, n_diff = sum(diff_oui), grain = grain)
  }
  # --- clients et vendeurs : evolution par rapport au mois dernier
  repart <- function(q, titre) {
    if (!q %in% names(cd)) return(NULL)
    x <- as.character(cd[[q]]); x <- x[!is.na(x) & nzchar(x)]
    if (!length(x)) return(NULL)
    x[x %in% nsp] <- "nsp"
    list(titre = titre, n = length(x), parts = vapply(c("augmente", "reste_le_meme", "diminue", "nsp"), function(k) mean(x == k), 0))
  }
  flag_q <- function(q, k) { x <- as.character(cd[[q]]); ifelse(!is.na(x) & nzchar(x), x == k, NA) }
  out$clients <- repart("MLI_customer_number_change_so", "Clients du commerçant")
  out$vendeurs <- repart("MLI_shop_number_change_so", "Vendeurs sur le marché")
  if (!is.null(out$clients)) out$clients_baisse <- syn_agrege(flag_q("MLI_customer_number_change_so", "diminue"), cd)
  if (!is.null(out$vendeurs)) out$vendeurs_hausse <- syn_agrege(flag_q("MLI_shop_number_change_so", "augmente"), cd)
  out
}

# rendu HTML des indicateurs (sous-parties de la section « Fonctionnalité des marchés »)
syn_html_indicateurs <- function(f, L = list()) {
  if (is.null(f) || !length(f)) return("")
  chiffre <- function(p, texte) paste0("<div class='chiffre'><div class='pc'>", syn_pc(p), "</div><div class='txt'>", texte, "</div></div>")
  conc <- function(lib, ag, k = 3) if (is.null(ag)) "" else paste0("<p class='note'><b>", lib, "</b> ", syn_esc(syn_txt_cercles(syn_top(ag$cercles, k))), ".</p>")
  s <- ""
  if (!is.null(f$acces_phys) || !is.null(f$acces_fin)) {
    s <- paste0(s, "<h3>Accessibilité des marchés</h3>", syn_lecture(L$acces), "<div class='chiffres'>",
                if (!is.null(f$acces_phys)) chiffre(f$acces_phys$pct, paste0("des commerçants signalent des <b>problèmes physiques</b> qui ont empêché des clients d'accéder au marché le mois dernier (", f$acces_phys$n, " répondants)")) else "",
                if (!is.null(f$acces_fin)) chiffre(f$acces_fin$pct, paste0("des commerçants estiment que leurs clients font face à des <b>difficultés financières</b> pour acheter au marché (", f$acces_fin$n, " répondants)")) else "",
                "</div><div class='duo'>",
                if (!is.null(f$acces_phys$raisons)) paste0("<div><div class='st'>Problèmes d'accès physique cités</div>", syn_graph_parts(f$acces_phys$raisons, "Problèmes d'accès physique cités"), "</div>") else "",
                if (!is.null(f$acces_fin$raisons)) paste0("<div><div class='st'>Difficultés financières des clients citées</div>", syn_graph_parts(f$acces_fin$raisons, "Difficultés financières des clients citées"), "</div>") else "",
                "</div>", conc("Cercles où les problèmes d'accès physique sont le plus cités :", f$acces_phys),
                conc("Cercles où les difficultés financières des clients sont le plus citées :", f$acces_fin))
  }
  if (!is.null(f$dispo)) {
    cas <- f$dispo$cas
    s <- paste0(s, "<h3>Disponibilité des produits</h3>", syn_lecture(L$dispo),
                "<p class='note'>Part des commerçants qui jugent l'article peu disponible sur le marché (« disponibilité limitée ») ou totalement indisponible : les huit articles les plus touchés, tous marchés confondus.</p>",
                syn_graph_parts(head(transform(f$dispo$articles, label = article), 8), "Articles peu ou pas disponibles"),
                if (!is.null(cas) && nrow(cas)) paste0("<p class='note'><b>Cas les plus marqués (article dans un cercle, au moins 3 commerçants) :</b> ",
                                                       syn_esc(paste0(cas$article, " à ", cas$cercle, " (", syn_pc(cas$pct), " des ", cas$n, " commerçants)", collapse = " ; ")), ".</p>") else "")
  }
  if (!is.null(f$stocks) || !is.null(f$stock_bas)) {
    neg <- f$stocks$negatifs
    s <- paste0(s, "<h3>Signaux d'alerte : stocks</h3>", syn_lecture(L$stocks),
                if (!is.null(f$stock_bas)) paste0("<div class='chiffres'>", chiffre(f$stock_bas$pct, paste0("des commerçants ont <b>moins de la moitié de leur stock habituel</b> (", f$stock_bas$n, " répondants)")), "</div>",
                                                  conc("Cercles les plus concernés :", f$stock_bas)) else "",
                if (!is.null(f$stocks)) paste0("<p class='note'>Pour chaque commerçant : durée estimée de son stock moins le délai de réapprovisionnement (en jours), puis médiane par article et par cercle (au moins 3 commerçants). Un écart négatif signale un risque de rupture : le stock serait épuisé avant l'arrivée de la commande. ",
                                               if (is.null(neg) || !nrow(neg)) "Aucun écart négatif ce mois-ci.</p>" else paste0(nrow(neg), " cas sur ", f$stocks$n_paires, " (article × cercle), les plus marqués :</p>",
                                               syn_table(head(neg, 10) %>% dplyr::transmute(Cercle = paste0(cercle, " (", region, ")"), Article = article, `Stock (jours)` = syn_n(stock, 1), `Réapprovisionnement (jours)` = syn_n(delai, 1),
                                                                                       `Écart (jours)` = syn_n(ecart, 1), `Commerçants` = as.character(n)),
                                                         num = c("Stock (jours)", "Réapprovisionnement (jours)", "Écart (jours)", "Commerçants")))) else "")
  }
  if (!is.null(f$appro) || !is.null(f$transport)) {
    a <- f$appro
    s <- paste0(s, "<h3>Difficultés d'approvisionnement</h3>", syn_lecture(L$appro),
                if (!is.null(a$categories)) paste0("<div class='st'>Commerçants ayant eu des difficultés à se procurer leurs produits le mois dernier, par catégorie</div>",
                                                   syn_graph_parts(transform(a$categories, label = paste0(label, " (", n, " commerçants)")), "Difficultés d'approvisionnement par catégorie")) else "",
                if (!is.null(a$raisons)) paste0("<div class='st'>Raisons citées par les ", a$n_diff, " commerçants en difficulté (toutes catégories)</div>", syn_graph_parts(a$raisons, "Raisons des difficultés d'approvisionnement")) else "",
                conc("Céréales, cercles les plus touchés :", a$grain),
                if (!is.null(f$transport)) paste0("<div class='chiffres'>", chiffre(f$transport$pct, paste0("des commerçants signalent des <b>difficultés actuelles pour transporter les marchandises</b> (", f$transport$n, " répondants)")), "</div>",
                                                  if (!is.null(f$transport$raisons)) paste0("<div class='st'>Causes citées</div>", syn_graph_parts(f$transport$raisons, "Causes des difficultés de transport")) else "",
                                                  conc("Cercles les plus concernés :", f$transport)) else "")
  }
  if (!is.null(f$clients) || !is.null(f$vendeurs)) {
    s <- paste0(s, "<h3>Évolution du nombre de clients et de vendeurs (par rapport au mois dernier)</h3>", syn_lecture(L$clients),
                syn_graph_empile(list(f$clients, f$vendeurs), "Évolution du nombre de clients et de vendeurs"),
                conc("Baisse de la clientèle, cercles les plus concernés :", f$clients_baisse),
                conc("Hausse du nombre de vendeurs, cercles les plus concernés :", f$vendeurs_hausse))
  }
  s
}

#-------------------------------------------------------------------------------
# Textes d'interpretation (demande utilisateur, 05/12/2026) : « Messages clés » en tete de page et un paragraphe
# « Lecture » par section, sur le modele de la fiche d'information (messages cles, tendances generales).
# Regles fixes : les memes donnees donnent toujours le meme texte ; formulations prudentes (« selon les commerçants ») ;
# aucun contexte exterieur (securite, saison, carburant...) : c'est a l'equipe de l'ajouter. Projet de texte a verifier,
# contextualiser et reformuler avant publication.
#-------------------------------------------------------------------------------
SYN_SEUILS_TXT <- list(
  ecart_prix = 1.5,      # prix d'un article dans un cercle >= 1,5 fois la mediane de l'ensemble des marches : ecart signale
  variation = 0.05,      # hausse / baisse de prix retenue : 5 % ou plus
  n_hausses = 5,         # cercle ou au moins 5 articles ont augmente de 5 % ou plus
  part_message = 0.25,   # part de commercants a partir de laquelle un probleme devient un message cle
  part_majorite = 0.5,   # « plus de la moitié des commerçants »
  ecart_parts = 0.10,    # ecart entre baisses et hausses de clientele pour parler d'une tendance
  min_prix = 3)          # ecarts de prix : seulement les medianes de cercle d'au moins 3 prix

syn_et <- function(x) { x <- x[!is.na(x) & nzchar(x)]; n <- length(x); if (!n) "" else if (n == 1) x else paste0(paste(x[-n], collapse = ", "), " et ", x[n]) }
syn_q <- function(s) { s <- sub("[.]\\s*$", "", s); s <- ifelse(nchar(s) > 70, sub("\\s*\\([^)]*\\)", "", s), s); paste0("«\u00a0", s, "\u00a0»") }   # libelle long : sans sa parenthese
syn_art <- function(x) syn_min1(sub("\\s*\\([^)]*\\)\\s*$", "", x))   # article dans une phrase : « sorgho » et non « sorgho (gros mil) »
syn_jours <- function(j) paste0(ifelse(abs(j - round(j)) < 1e-9, syn_n(j), syn_n(j, 1)), ifelse(j >= 2, " jours", " jour"))
syn_lieu <- function(cercle, region) ifelse(cercle == region, cercle, paste0(cercle, " (", region, ")"))
syn_fois <- function(r) paste0(formatC(r, format = "f", digits = 1, decimal.mark = ","), " fois")
syn_pa <- function(x) paste0(formatC(100 * abs(x), format = "f", digits = 1, decimal.mark = ","), " %")   # variation sans signe
syn_min1 <- function(s) paste0(tolower(substr(s, 1, 1)), substr(s, 2, nchar(s)))
syn_maj1 <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
syn_mot <- function(n) c("Aucun", "Un", "Deux", "Trois", "Quatre", "Cinq")[n + 1]
syn_si <- function(txt, avant, apres = "") if (is.null(txt) || !length(txt) || !nzchar(txt)) "" else paste0(avant, txt, apres)   # fragment omis si vide
syn_de <- function(x) ifelse(grepl("^[aeiouyhàâéèêëîïôœùûAEIOUYHÀÂÉÈÊËÎÏÔŒÙÛ]", x), paste0("d'", x), paste0("de ", x))      # elision : « d'huile »
syn_raisons_txt <- function(r, k = 2) if (is.null(r) || !nrow(r)) "" else syn_et(paste0(syn_q(head(r$label, k)), " (", syn_pc(head(r$pct, k)), ")"))
syn_cercles_txt <- function(top) if (is.null(top) || !nrow(top)) "" else syn_et(paste0(top$cercle, " (", syn_pc(top$pct), ")"))
syn_sens <- function(x) if (is.na(x)) "n'a pas pu être comparé" else if (abs(x) < 0.01) paste0("peu varié (", syn_pct(x), ")") else paste0(if (x > 0) "augmenté de " else "baissé de ", syn_pa(x))

# plus forts ecarts de prix entre marches : mediane d'un cercle (au moins 3 prix) rapportee a la mediane de l'ensemble
syn_ecarts_prix <- function(pc, seuil = SYN_SEUILS_TXT$ecart_prix) {
  if (is.null(pc) || !nrow(pc)) return(NULL)
  natp <- pc[pc$niveau == "national" & !is.na(pc$prix) & pc$prix > 0, c("variable", "prix")]; names(natp)[2] <- "nat"
  loc <- pc[pc$niveau == "cercle" & pc$source %in% "cercle" & !is.na(pc$mediane_cercle) & coalesce_num(pc$n_prix) >= SYN_SEUILS_TXT$min_prix, , drop = FALSE]
  loc <- merge(loc, natp, by = "variable")
  if (!nrow(loc)) return(NULL)
  loc$ratio <- loc$mediane_cercle / loc$nat
  disp <- do.call(rbind, lapply(split(loc, loc$variable), function(g) data.frame(variable = g$variable[1], article = g$article[1], alimentaire = isTRUE(g$alimentaire[1]),
                                                                             n = nrow(g), eiq = if (nrow(g) >= 4) diff(stats::quantile(g$ratio, c(.25, .75), names = FALSE)) else NA_real_)))
  list(hauts = loc[loc$ratio >= seuil, , drop = FALSE][order(-loc$ratio[loc$ratio >= seuil]), , drop = FALSE], disp = disp, n_cases = nrow(loc))
}
coalesce_num <- function(x) ifelse(is.na(x), 0, x)

syn_textes <- function(d) {
  S <- SYN_SEUILS_TXT; L <- list(); M <- list()
  msg <- function(titre, suite) list(titre = titre, suite = suite)
  nat <- d$meb_nat; cer <- d$cercles
  # --- MEB
  ok <- if (!is.null(cer)) cer[!is.na(cer$cout), , drop = FALSE] else NULL
  if (!is.null(ok) && nrow(ok) >= 2 && !is.na(nat)) {
    mx <- ok[which.max(ok$cout), ]; mn <- ok[which.min(ok$cout), ]
    top5 <- head(ok[order(-ok$cout), , drop = FALSE], 5); rt <- sort(table(top5$region), decreasing = TRUE)
    conc <- if (rt[[1]] >= 3) paste0(" ", if (rt[[1]] == 5) "Les cinq cercles les plus chers sont" else paste0(syn_mot(rt[[1]]), " des cinq cercles les plus chers sont"), " dans la région de ", names(rt)[1], ".") else ""
    g <- d$groupes; g <- g[!is.na(g) & g > 0]
    grp <- if (length(g) >= 3) { p <- sort(g / sum(g), decreasing = TRUE)[1:3]; paste0(" Les groupes d'aliments qui pèsent le plus dans le coût de l'ensemble des marchés sont : ", syn_et(paste0(syn_min1(names(p)), " (", syn_pc(p), ")")), ".") } else ""
    insuff <- cer$cercle[is.na(cer$cout)]; prud <- cer$cercle[cer$etat %in% "à interpréter avec prudence"]
    res <- paste0(if (length(insuff)) paste0(" Le MEB n'est pas calculé à ", syn_et(insuff), " (données insuffisantes)") else "",
                  if (length(prud)) paste0(if (length(insuff)) " ; il est" else " Le MEB est", " à interpréter avec prudence à ", syn_et(prud)) else "", if (length(insuff) || length(prud)) "." else "")
    L$meb <- paste0("Le panier coûte en médiane ", syn_n(nat), " XOF par personne et par mois dans l'ensemble des marchés (", syn_n(nat * d$taille), " XOF pour un ménage de ", d$taille,
                    "). Il va de ", syn_n(mn$cout), " XOF à ", syn_lieu(mn$cercle, mn$region), " à ", syn_n(mx$cout), " XOF à ", syn_lieu(mx$cercle, mx$region), ", soit ",
                    syn_fois(mx$cout / mn$cout), " plus dans le cercle le plus cher que dans le moins cher.", conc, grp, res)
    M$meb <- msg(paste0("Le panier alimentaire du MEB coûte ", syn_n(nat), " XOF par personne et par mois"),
                 paste0(" (médiane des cercles), de ", syn_n(mn$cout), " XOF à ", mn$cercle, " à ", syn_n(mx$cout), " XOF à ", mx$cercle, ". Valeurs provisoires : quantités en cours de validation par le CWG."))
  }
  # --- ecarts de prix entre marches
  ep <- syn_ecarts_prix(d$prix_cercles)
  if (!is.null(ep)) {
    h <- ep$hauts; ds <- ep$disp[!is.na(ep$disp$eiq), , drop = FALSE]
    t1 <- if (nrow(h)) paste0(nrow(h), " cas sur ", ep$n_cases, " (article × cercle, au moins ", S$min_prix, " prix) dépassent ", syn_fois(S$ecart_prix),
                              " la médiane de l'ensemble des marchés ; les plus marqués : ", syn_et(paste0(syn_art(head(h$article, 3)), " à ", head(h$cercle, 3), " (", syn_fois(head(h$ratio, 3)), " la médiane)")), ".")
          else paste0("Aucun prix de cercle ne dépasse ", syn_fois(S$ecart_prix), " la médiane de l'ensemble des marchés.")
    t2 <- if (nrow(ds) >= 3) paste0(" Les articles dont le prix varie le plus d'un cercle à l'autre sont ", syn_et(syn_art(head(ds$article[order(-ds$eiq)], 3))), ".") else ""
    ma <- stats::median(ds$eiq[ds$alimentaire]); mna <- stats::median(ds$eiq[!ds$alimentaire])
    t3 <- if (sum(ds$alimentaire) >= 3 && sum(!ds$alimentaire) >= 3 && is.finite(ma) && is.finite(mna)) {
      if (ma > 1.3 * mna) " Les prix des denrées alimentaires sont plus dispersés entre marchés que ceux des articles non alimentaires."
      else if (mna > 1.3 * ma) " Les prix des articles non alimentaires sont plus dispersés entre marchés que ceux des denrées alimentaires."
      else " Les prix des denrées alimentaires et des articles non alimentaires sont dispersés de façon comparable entre marchés."
    } else ""
    L$prix <- paste0(t1, t2, t3)
    if (nrow(h)) M$prix <- msg("Fortes disparités de prix entre marchés", paste0(" : ", syn_et(paste0(syn_art(head(h$article, 2)), " à ", head(h$cercle, 2), " (", syn_fois(head(h$ratio, 2)), " la médiane de l'ensemble des marchés)")), "."))
  }
  # --- evolution depuis le mois precedent
  if (!is.null(d$evo)) {
    ev <- d$evo[!is.na(d$evo$evolution), , drop = FALSE]
    nh <- sum(ev$evolution >= S$variation); nb <- sum(ev$evolution <= -S$variation)
    hh <- ev[ev$evolution >= S$variation, , drop = FALSE]; hh <- head(hh[order(-hh$evolution), , drop = FALSE], 3)
    bb <- ev[ev$evolution <= -S$variation, , drop = FALSE]; bb <- head(bb[order(bb$evolution), , drop = FALSE], 3)
    me <- d$meb_evo; e_nat <- if (!is.null(me)) me$evolution[me$niveau %in% "National"][1] else NA
    mc <- if (!is.null(me)) me[me$niveau %in% "Cercle" & !is.na(me$evolution), , drop = FALSE] else NULL
    ec <- d$evo_cercles
    nh_c <- if (!is.null(ec) && nrow(ec)) { a <- ec[!ec$secours & !is.na(ec$evolution), , drop = FALSE]; t <- tapply(a$evolution >= S$variation, a$cercle, sum); sort(t[t >= S$n_hausses], decreasing = TRUE) } else integer(0)
    L$evo <- paste0(if (!is.na(e_nat)) paste0("Depuis ", syn_min1(d$lab_prev), ", le coût du panier alimentaire du MEB de l'ensemble des marchés a ", syn_sens(e_nat), ". ") else "",
                    "Prix médians de l'ensemble des marchés : ", nh, " article", if (nh > 1) "s" else "", " sur ", nrow(ev), " en hausse de ", syn_pc(S$variation), " ou plus, ",
                    nb, " en baisse de ", syn_pc(S$variation), " ou plus",
                    if (nrow(hh)) paste0(" ; plus fortes hausses : ", syn_et(paste0(syn_art(hh$article), " (", syn_pct(hh$evolution), ")"))) else "",
                    if (nrow(bb)) paste0(" ; plus fortes baisses : ", syn_et(paste0(syn_art(bb$article), " (", syn_pct(bb$evolution), ")"))) else "", ".",
                    if (length(nh_c)) paste0(" Dans ", length(nh_c), " cercle", if (length(nh_c) > 1) "s" else "", ", au moins ", S$n_hausses, " articles ont augmenté de ", syn_pc(S$variation), " ou plus : ",
                                             if (length(nh_c) > 5) "notamment " else "", syn_et(paste0(names(nh_c), " (", nh_c, ")")[seq_len(min(5, length(nh_c)))]), ".") else "",
                    if (!is.null(mc) && nrow(mc)) { m2 <- head(mc[order(-mc$evolution), , drop = FALSE], 3); m2 <- m2[m2$evolution >= (if (!is.na(e_nat)) e_nat else 0) + S$variation, , drop = FALSE]   # seulement les cercles qui se detachent de l'ensemble
                      if (nrow(m2)) paste0(" Le MEB a le plus augmenté à ", syn_et(paste0(m2$cercle, " (", syn_pct(m2$evolution), ")")), ".") else "" } else "",
                    " Les évolutions qui reposent sur un prix de secours sont exclues du décompte par cercle.")
    if (!is.na(e_nat) && abs(e_nat) >= 0.01)
      M$evo <- msg(paste0("Le MEB alimentaire a ", syn_sens(e_nat), " depuis ", syn_min1(d$lab_prev)),
                   if (nrow(hh)) paste0(" ; plus fortes hausses de prix : ", syn_et(paste0(syn_art(head(hh$article, 2)), " (", syn_pct(head(hh$evolution, 2)), ")")), ".") else ".")
  }
  # --- fonctionnalite des marches
  sfm <- d$sfm
  if (!is.null(sfm) && nrow(sfm)) {
    sk <- sfm[!is.na(sfm$total), , drop = FALSE]
    maxima <- c(acc = 25, dis = 30, abo = 15, res = 20, inf = 10)
    noms <- c(acc = "l'accessibilité", dis = "la disponibilité des produits", abo = "l'abordabilité", res = "la résilience de l'approvisionnement", inf = "les infrastructures")
    faibles <- sort(vapply(names(maxima), function(k) sum(sfm[[k]] < maxima[[k]] / 2, na.rm = TRUE), 0), decreasing = TRUE)
    cl <- table(factor(sfm$classe, levels = names(d$sfm_couleurs))); cl <- cl[cl > 0]
    bas <- head(sk[order(sk$total), , drop = FALSE], 3)
    n_mauv <- sum(sfm$classe %in% c(d$sfm_niveaux$grave, d$sfm_niveaux$mauvaise))
    L$sfm <- paste0("Le score médian des cercles est de ", syn_n(d$sfm_nat_score), " % (", syn_min1(d$sfm_nat), "). Sur ", nrow(sfm), " cercles : ",
                    syn_et(paste0(as.integer(cl), " en ", syn_q(syn_min1(names(cl))))), ".",
                    if (faibles[1] > 0) paste0(" La dimension la plus souvent sous la moitié de son maximum est ", noms[[names(faibles)[1]]], " (", faibles[1], " cercles)",
                                               if (faibles[2] > 0) paste0(", puis ", noms[[names(faibles)[2]]], " (", faibles[2], ")") else "", ".") else " Aucune dimension n'est sous la moitié de son maximum.",
                    if (nrow(bas)) paste0(" Scores les plus bas : ", syn_et(paste0(bas$cercle, " (", syn_n(bas$total), " %)")), ".") else "")
    M$sfm <- if (n_mauv > 0) msg(paste0(n_mauv, " cercle", if (n_mauv > 1) "s" else "", " sur ", nrow(sfm), " en mauvaise fonctionnalité ou en problèmes graves"),
                                 paste0(" (score de fonctionnalité des marchés, provisoire) ; scores les plus bas à ", syn_et(paste0(bas$cercle, " (", syn_n(bas$total), " %)")),
                                        if (faibles[1] > 0) paste0(" ; dimension la plus souvent faible : ", noms[[names(faibles)[1]]]) else "", "."))
             else msg(paste0("Marchés globalement fonctionnels : score médian de ", syn_n(d$sfm_nat_score), " %"), paste0(" ; le plus bas à ", bas$cercle[1], " (", syn_n(bas$total[1]), " %)."))
  }
  f <- d$fonct
  # --- acces
  if (!is.null(f$acces_phys) || !is.null(f$acces_fin)) {
    a <- f$acces_phys; b <- f$acces_fin
    L$acces <- paste0(if (!is.null(a)) paste0(syn_maj1(syn_pc(a$pct)), " des commerçants signalent que des problèmes physiques ont empêché des clients d'accéder au marché le mois dernier",
                                               syn_si(syn_raisons_txt(a$raisons), ", surtout "), ".", syn_si(syn_cercles_txt(syn_top(a$cercles)), " Ces problèmes sont le plus cités à ", "."), " ") else "",
                      if (!is.null(b)) paste0(syn_maj1(syn_pc(b$pct)), " estiment que leurs clients ont des difficultés financières pour acheter au marché",
                                              syn_si(syn_raisons_txt(b$raisons), ", le plus souvent "), syn_si(syn_cercles_txt(syn_top(b$cercles)), " ; c'est le plus cité à "), ".") else "")
    cand <- Filter(Negate(is.null), list(if (!is.null(a)) list(p = a$pct, t = "des commerçants signalent des problèmes d'accès physique au marché pour leurs clients", x = a),
                                         if (!is.null(b)) list(p = b$pct, t = "des commerçants signalent des difficultés financières de leurs clients", x = b)))
    if (length(cand)) { k <- cand[[which.max(vapply(cand, function(z) coalesce_num(z$p), 0))]]
      if (isTRUE(k$p >= S$part_message)) M$acces <- msg(paste0(syn_pc(k$p), " ", k$t), paste0(syn_si(syn_raisons_txt(k$x$raisons, 1), ", surtout "),
                                                                                            syn_si(syn_cercles_txt(syn_top(k$x$cercles, 2)), " ; le plus à "), ".")) }
  }
  # --- disponibilite
  if (!is.null(f$dispo)) {
    art <- f$dispo$articles; cas <- f$dispo$cas
    indisp <- art[art$pct_indisp >= S$part_message, , drop = FALSE]; indisp <- head(indisp[order(-indisp$pct_indisp), , drop = FALSE], 2)
    L$dispo <- paste0("Selon les commerçants, les articles le plus souvent peu ou pas disponibles sont ", syn_et(paste0(syn_art(head(art$article, 3)), " (", syn_pc(head(art$pct, 3)), ")")), ".",
                      if (nrow(indisp)) paste0(" ", syn_et(paste0(syn_maj1(syn_pc(indisp$pct_indisp)), " des commerçants jugent l'article ", syn_q(syn_art(indisp$article)), " totalement indisponible")), ".") else "",
                      if (!is.null(cas) && nrow(cas)) paste0(" Cas le plus marqué : ", syn_art(cas$article[1]), " à ", cas$cercle[1], " (", syn_pc(cas$pct[1]), " des ", cas$n[1], " commerçants).") else "")
    if (!is.null(cas) && nrow(cas) && cas$pct[1] >= 0.75)
      M$dispo <- msg(paste0("Disponibilité limitée : ", syn_art(cas$article[1]), " à ", cas$cercle[1]), paste0(" (", syn_pc(cas$pct[1]), " des ", cas$n[1], " commerçants jugent cet article peu ou pas disponible)."))
  }
  # --- stocks
  if (!is.null(f$stocks) || !is.null(f$stock_bas)) {
    neg <- f$stocks$negatifs; sb <- f$stock_bas
    freq <- if (!is.null(neg) && nrow(neg)) head(sort(table(neg$article), decreasing = TRUE), 3) else NULL
    L$stocks <- paste0(if (!is.null(sb)) paste0(syn_maj1(syn_pc(sb$pct)), " des commerçants ont moins de la moitié de leur stock habituel", syn_si(syn_cercles_txt(syn_top(sb$cercles)), ", surtout à "), ". ") else "",
                       if (!is.null(neg) && nrow(neg)) paste0("Pour ", nrow(neg), " couples article × cercle sur ", f$stocks$n_paires, ", le stock médian s'épuiserait avant l'arrivée d'une nouvelle commande, le plus souvent pour : ",
                                                              paste0(syn_art(names(freq)), " (", as.integer(freq), " cercles)", collapse = " ; "), ". Écart le plus marqué : ", syn_art(neg$article[1]), " à ", neg$cercle[1],
                                                              " (stock de ", syn_jours(neg$stock[1]), ", réapprovisionnement en ", syn_jours(neg$delai[1]), ").")
                       else if (!is.null(f$stocks)) "Aucun article ne risque la rupture d'après les durées de stock et de réapprovisionnement déclarées." else "")
    if (!is.null(neg) && nrow(neg))
      M$stocks <- msg("Risques de rupture de stock", paste0(" : à ", neg$cercle[1], ", pour l'article ", syn_q(syn_art(neg$article[1])), ", le stock durerait ", syn_jours(neg$stock[1]), " pour un réapprovisionnement en ",
                                                            syn_jours(neg$delai[1]), " (médianes) ; ", nrow(neg), " cas de ce type au total."))
  }
  # --- approvisionnement et transport
  ap <- f$appro; tr <- f$transport
  if (!is.null(ap) || !is.null(tr)) {
    ct <- if (!is.null(ap$categories)) head(ap$categories, 3) else NULL
    gmaj <- if (!is.null(ap$grain)) { z <- ap$grain$cercles; z <- z[z$n >= SYN_MIN_REP & z$pct > S$part_majorite, , drop = FALSE]; z[order(-z$pct), , drop = FALSE] } else NULL
    L$appro <- paste0(if (!is.null(ct) && nrow(ct)) paste0("Le mois dernier, les commerçants ont le plus souvent eu des difficultés d'approvisionnement pour : ",
                                                           paste0(syn_min1(ct$label), " (", syn_pc(ct$pct), ")", collapse = " ; "), ".",
                                                           syn_si(syn_raisons_txt(ap$raisons), " Raisons les plus citées : ", "."), " ") else "",
                      if (!is.null(gmaj) && nrow(gmaj)) paste0("Plus de la moitié des commerçants de céréales ont eu des difficultés dans ", nrow(gmaj), " cercle", if (nrow(gmaj) > 1) "s" else "",
                                                               ", dont ", syn_cercles_txt(head(gmaj, 3)), ". ") else "",
                      if (!is.null(tr)) paste0(syn_maj1(syn_pc(tr$pct)), " des commerçants signalent des difficultés actuelles pour transporter les marchandises",
                                               if (!is.null(tr$raisons)) paste0(", d'abord ", syn_min1(sub("^À cause", "à cause", tr$raisons$label[1])), " (", syn_pc(tr$raisons$pct[1]), ")") else "", ".") else "")
    p_cat <- if (!is.null(ct) && nrow(ct)) ct$pct[1] else NA
    if (!is.null(tr) && isTRUE(tr$pct >= S$part_message) && (is.na(p_cat) || tr$pct >= p_cat))
      M$appro <- msg(paste0(syn_pc(tr$pct), " des commerçants signalent des difficultés de transport des marchandises"),
                     paste0(if (!is.null(tr$raisons)) paste0(", d'abord ", syn_min1(sub("^À cause", "à cause", tr$raisons$label[1]))) else "", syn_si(syn_cercles_txt(syn_top(tr$cercles, 2)), " ; le plus à "), "."))
    else if (isTRUE(p_cat >= S$part_message))
      M$appro <- msg(paste0(syn_pc(p_cat), " des commerçants ", syn_de(syn_min1(ct$label[1])), " ont eu des difficultés d'approvisionnement le mois dernier"),
                     paste0(syn_si(syn_raisons_txt(ap$raisons, 1), ", surtout "), "."))
  }
  # --- clients et vendeurs
  if (!is.null(f$clients)) {
    pa <- f$clients$parts[["augmente"]]; pd <- f$clients$parts[["diminue"]]
    tend <- if (pd - pa >= S$ecart_parts) "la clientèle recule plus souvent qu'elle ne progresse" else if (pa - pd >= S$ecart_parts) "la clientèle progresse plus souvent qu'elle ne recule" else "hausses et baisses de la clientèle s'équilibrent"
    L$clients <- paste0(syn_maj1(syn_pc(pd)), " des commerçants signalent une baisse de leur clientèle par rapport au mois dernier et ", syn_pc(pa), " une hausse : ", tend, ".",
                        if (!is.null(f$clients_baisse)) syn_si(syn_cercles_txt(syn_top(f$clients_baisse$cercles)), " Baisses le plus citées à ", ".") else "",
                        if (!is.null(f$vendeurs)) paste0(" Sur le marché, ", syn_pc(f$vendeurs$parts[["augmente"]]), " voient plus de vendeurs qu'il y a un mois et ", syn_pc(f$vendeurs$parts[["diminue"]]), " moins.") else "")
    if (pd - pa >= S$ecart_parts) M$clients <- msg("Baisse de la clientèle", paste0(" : ", syn_pc(pd), " des commerçants voient moins de clients qu'il y a un mois (", syn_pc(pa), " plus)",
                                                                             syn_si(syn_cercles_txt(syn_top(f$clients_baisse$cercles, 2)), ", surtout à "), "."))
  }
  # messages cles : au plus 6, dans l'ordre de la fiche (prix et MEB, puis fonctionnalite)
  ordre <- c("meb", "evo", "prix", "sfm", "acces", "appro", "stocks", "dispo", "clients")
  list(lecture = L, messages = head(M[intersect(ordre, names(M))], 6))
}
syn_lecture <- function(txt) if (is.null(txt) || !nzchar(txt)) "" else paste0("<p class='lecture'><span class='lect-tit'>Lecture</span>", syn_esc(txt), "</p>")
syn_messages <- function(m) {
  if (!length(m)) return("")
  paste0("<div class='messages'><h2>Messages clés <span class='projet'>projet de texte</span></h2><ul>",
         paste0(vapply(m, function(z) paste0("<li><b>", syn_esc(z$titre), "</b>", syn_esc(z$suite), "</li>"), ""), collapse = ""), "</ul>",
         "<p class='note'>Texte rédigé automatiquement à partir des données du mois, avec des règles fixes et sans contexte extérieur. À vérifier, à compléter (sécurité, saison, carburant, informations des partenaires) et à reformuler avant toute publication.</p></div>")
}

SYN_CSS <- "
:root{--encre:#191919;--encre2:#666666;--ligne:#e7e7e7;--fond:#f9f9f9;--rouge:#EE5859;}
*{box-sizing:border-box;}
body{margin:0;background:var(--fond);color:var(--encre);font-family:system-ui,-apple-system,'Segoe UI',sans-serif;font-size:14.5px;line-height:1.5;}
.page{max-width:980px;margin:0 auto;padding:28px 28px 40px;}
header{border-bottom:4px solid var(--rouge);padding-bottom:12px;margin-bottom:18px;}
header .surtitre{color:var(--rouge);font-weight:700;letter-spacing:.04em;text-transform:uppercase;font-size:12px;}
h1{font-size:26px;margin:4px 0 2px;} header .sous{color:var(--encre2);}
h2{font-size:18px;margin:30px 0 8px;padding-top:6px;border-top:1px solid var(--ligne);}
h3{font-size:15.5px;margin:22px 0 6px;color:var(--encre);}
.st{font-size:13px;color:var(--encre2);margin:10px 0 4px;font-weight:600;}
.alerte{background:#fff2cc;border-left:4px solid #c00000;padding:10px 14px;border-radius:4px;margin:12px 0 4px;font-size:13.5px;}
.tuiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:12px;margin-top:10px;}
.tuile{background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:12px 14px;}
.tuile .lib{color:var(--encre2);font-size:13px;} .tuile .val{font-size:24px;font-weight:600;margin-top:2px;} .tuile .det{color:var(--encre2);font-size:12.5px;}
.tuile.hero{grid-column:span 2;} .tuile.hero .val{font-size:48px;line-height:1.1;}
.carte-bloc{display:grid;grid-template-columns:minmax(0,3fr) minmax(0,2fr);gap:18px;align-items:start;}
.carte-bloc table{font-size:12px;} .carte-bloc th,.carte-bloc td{padding:4px 6px;} .defile{overflow-x:auto;}
.duo{display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1fr);gap:14px;}
.chiffres{display:grid;grid-template-columns:repeat(auto-fit,minmax(260px,1fr));gap:12px;margin:8px 0;}
.chiffre{display:flex;gap:12px;align-items:center;background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:10px 14px;}
.chiffre .pc{font-size:30px;font-weight:600;min-width:78px;} .chiffre .txt{font-size:13px;color:var(--encre2);}
@media (max-width:760px){.carte-bloc,.duo{grid-template-columns:1fr;} .tuile.hero{grid-column:auto;}}
svg.graph{width:100%;height:auto;background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:8px;}
svg.segm{border:none;padding:0;background:none;}
svg.carte{width:100%;height:auto;background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;}
svg.leg-int{width:100%;max-width:460px;height:auto;display:block;margin-top:6px;}
svg text{font-family:system-ui,-apple-system,'Segoe UI',sans-serif;}
.lab{font-size:12.5px;fill:#666666;} .val,.val2{paint-order:stroke;stroke:#ffffff;stroke-width:3px;} .val{font-size:12.5px;fill:#191919;font-weight:600;} .val2{font-size:12px;fill:#666666;}
.pt-lab{font-size:12px;fill:#191919;font-weight:600;paint-order:stroke;stroke:#ffffff;stroke-width:3.5px;pointer-events:none;}
.segm-lab{font-size:13px;font-weight:700;}
path:hover,rect:hover,circle:hover{opacity:.8;}
.legende{display:flex;flex-wrap:wrap;gap:6px 16px;margin:8px 0 2px;font-size:12.5px;color:var(--encre2);}
.leg{display:inline-flex;align-items:center;gap:6px;} .sw{display:inline-block;width:14px;height:14px;border-radius:3px;border:1px solid rgba(11,11,11,.25);}
.sw.hach{background:repeating-linear-gradient(45deg,#fff,#fff 3px,#7a7a7a 3px,#7a7a7a 4.5px);}
table{border-collapse:collapse;width:100%;background:#fff;font-size:13px;margin:8px 0;}
th{background:var(--rouge);color:#fff;text-align:left;padding:6px 8px;font-weight:600;} td{padding:5px 8px;border-bottom:1px solid var(--ligne);vertical-align:top;}
td.num{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap;}
table.sfm{font-size:12.5px;} table.sfm th{font-size:12px;vertical-align:bottom;} table.sfm td{padding:3px 7px;}
table.sfm tr.nat td{background:#fbe3e3;font-weight:600;} table.sfm tr.grp td{border-top:1px solid #c2c2c2;}
td.bas{font-weight:700;background:#fde0dd;}
.pastille{display:inline-block;padding:1px 8px;border-radius:10px;font-size:12px;font-weight:600;border:1px solid rgba(11,11,11,.25);white-space:nowrap;}
ul.dims{margin:6px 0;padding-left:20px;font-size:13.5px;} ul.dims li{margin:2px 0;}
.hbars{background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:8px 14px;margin:4px 0 8px;}
.hb{margin:5px 0;} .hb-lab{font-size:13px;color:var(--encre2);line-height:1.3;margin-bottom:2px;}
.hb-ligne{display:flex;align-items:center;gap:8px;} .hb-piste{flex:1;background:#f2f2f2;height:12px;border-radius:0 4px 4px 0;}
.hb-barre{height:12px;border-radius:0 4px 4px 0;} .hb:hover .hb-barre{opacity:.8;}
.hb-val{font-size:13px;font-weight:600;min-width:40px;text-align:right;font-variant-numeric:tabular-nums;}
.emp{display:grid;grid-template-columns:180px minmax(0,1fr);gap:10px;align-items:center;margin:6px 0;} .emp-lab{font-size:13px;color:var(--encre2);text-align:right;}
.emp-barre{display:flex;gap:2px;height:26px;} .emp-barre.sfm{margin:4px 0;}
.seg{min-width:0;border-radius:3px;font-size:12.5px;font-weight:600;padding:4px 6px;white-space:nowrap;overflow:hidden;line-height:18px;} .seg:hover{opacity:.85;}
@media (max-width:760px){.emp{grid-template-columns:1fr;} .emp-lab{text-align:left;}}
details{margin:6px 0;} summary{cursor:pointer;color:var(--encre2);font-size:13px;}
.note{color:var(--encre2);font-size:13px;} ul.net{margin:6px 0;padding-left:20px;}
.messages{background:#fff;border:1px solid rgba(11,11,11,.10);border-left:4px solid var(--rouge);border-radius:8px;padding:4px 18px 8px;margin-top:16px;}
.messages h2{border-top:none;margin:10px 0 4px;} .messages ul{margin:6px 0;padding-left:20px;} .messages li{margin:6px 0;}
.projet{font-size:12px;font-weight:600;color:#9c5700;background:#ffeb9c;border-radius:10px;padding:1px 8px;vertical-align:middle;margin-left:6px;}
.lecture{background:#fff;border-left:4px solid #818183;border-radius:4px;padding:8px 14px;margin:8px 0 10px;font-size:14px;}
.lect-tit{display:inline-block;font-size:11.5px;font-weight:700;letter-spacing:.04em;text-transform:uppercase;color:#818183;margin-right:8px;}
footer{margin-top:34px;padding-top:12px;border-top:1px solid var(--ligne);color:var(--encre2);font-size:12.5px;}
@media print{body{background:#fff;} .page{padding:0;} details{display:block;} details>summary{display:none;} h2,h3{break-after:avoid;} svg,table.sfm tr{break-inside:avoid;}}
"

# d : liste construite par 3_analyse_mensuelle.R (voir l'appel)
build_synthese_html <- function(d) {
  tuile <- function(lib, val, det = "", cl = "") paste0("<div class='tuile ", cl, "'><div class='lib'>", syn_esc(lib), "</div><div class='val'>", val, "</div>",
                                                         if (nzchar(det)) paste0("<div class='det'>", det, "</div>") else "", "</div>")
  tx <- tryCatch(syn_textes(d), error = function(e) list(lecture = list(), messages = list()))   # un texte en erreur ne bloque jamais la page
  L <- tx$lecture
  nat <- d$meb_nat
  sfm <- d$sfm; sfm_ok <- if (!is.null(sfm)) sfm[!is.na(sfm$total), , drop = FALSE] else NULL
  bas <- if (!is.null(sfm_ok) && nrow(sfm_ok)) sfm_ok[which.min(sfm_ok$total), ] else NULL
  tuiles <- paste0("<div class='tuiles'>",
    tuile("Panier alimentaire du MEB, ensemble des marchés (XOF par personne et par mois)", syn_n(nat),
          paste0("Ménage de ", d$taille, " : ", syn_n(nat * d$taille), " XOF · ", syn_n(nat * d$taille / d$eur, 2), " EUR · ", syn_n(nat * d$taille / d$usd, 2), " USD"), "hero"),
    tuile("Entretiens retenus", syn_n(d$n_entretiens), paste0(syn_n(d$n_supprimes), " supprimés au nettoyage")),
    tuile("Cercles couverts", paste0(d$n_cercles, if (!is.na(d$n_attendus)) paste0("/", d$n_attendus) else ""), if (!is.na(d$n_attendus)) "cercles de la liste du CWG avec des entretiens" else ""),
    tuile("Cercles avec un MEB calculé", paste0(d$n_meb_ok, "/", d$n_cercles), paste0(d$n_meb_prudence, " à interpréter avec prudence · ", d$n_meb_insuff, " données insuffisantes")),
    tuile("Score de fonctionnalité des marchés (provisoire)", paste0(syn_n(d$sfm_nat_score), " %"),
          paste0("médiane des cercles · ", syn_esc(d$sfm_nat), if (!is.null(bas)) paste0(" · le plus bas : ", syn_esc(bas$cercle), " ", syn_n(bas$total), " %") else "")),
    "</div>")
  # MEB par cercle : 5 plus chers et 5 moins chers a cote de la carte, tous les cercles dans le tableau depliable
  cer <- d$cercles
  cer_ok <- cer[!is.na(cer$cout), , drop = FALSE]; cer_ok <- cer_ok[order(-cer_ok$cout), , drop = FALSE]
  tab_court <- function(x) syn_table(data.frame(Cercle = paste0(x$cercle, " (", x$region, ")"), `XOF par personne` = syn_n(x$cout), `Écart à l'ensemble` = syn_pct(x$cout / nat - 1),
                                                check.names = FALSE, stringsAsFactors = FALSE), num = c("XOF par personne", "Écart à l'ensemble"))
  cer_tab <- cer[order(is.na(cer$cout), -cer$cout, cer$cercle), , drop = FALSE]
  tab_long <- syn_table(data.frame(`Région` = cer_tab$region, Cercle = cer_tab$cercle, `XOF par personne` = syn_n(cer_tab$cout),
                                   `Écart à l'ensemble` = ifelse(is.na(cer_tab$cout), "–", syn_pct(cer_tab$cout / nat - 1)), `État` = cer_tab$etat, check.names = FALSE, stringsAsFactors = FALSE),
                        num = c("XOF par personne", "Écart à l'ensemble"))
  ep <- tryCatch(syn_ecarts_prix(d$prix_cercles), error = function(e) NULL)
  s_ecarts <- if (!is.null(ep)) paste0("<h2>Écarts de prix entre marchés</h2>", syn_lecture(L$prix),
    if (nrow(ep$hauts)) paste0("<details><summary>Tableau : prix de cercle à ", syn_fois(SYN_SEUILS_TXT$ecart_prix), " la médiane de l'ensemble des marchés ou plus (", nrow(ep$hauts), " cas)</summary><div class='defile'>",
      syn_table(data.frame(Cercle = paste0(ep$hauts$cercle, " (", ep$hauts$region, ")"), Article = ep$hauts$article, `Unité` = ep$hauts$unite, `Prix du cercle (XOF)` = syn_n(ep$hauts$mediane_cercle),
                           `Ensemble des marchés (XOF)` = syn_n(ep$hauts$nat), Rapport = gsub(" fois", "", syn_fois(ep$hauts$ratio)), `Prix relevés` = as.character(ep$hauts$n_prix), check.names = FALSE, stringsAsFactors = FALSE),
                num = c("Prix du cercle (XOF)", "Ensemble des marchés (XOF)", "Rapport", "Prix relevés")), "</div></details>") else "") else ""
  s_evo <- if (!is.null(d$evo)) {
    paste0("<h2>Évolution des prix depuis ", syn_esc(syn_min1(d$lab_prev)), "</h2>", syn_lecture(L$evo),
           "<p class='note'>Prix médian de l'ensemble des marchés : les cinq plus fortes hausses (rouge) et baisses (bleu). Toutes les évolutions, par cercle aussi, sont dans la feuille « Evolution des prix » du classeur d'analyse.</p>",
           syn_graph_evolution(d$evo),
           "<details><summary>Tableau : tous les articles</summary>", syn_table(d$evo %>% transmute(Article = article, `Unité` = unite, `Mois précédent (XOF)` = syn_n(prec),
                                                                                               `Ce mois-ci (XOF)` = syn_n(cur), `Évolution` = syn_pct(evolution)),
                                                                                    num = c("Mois précédent (XOF)", "Ce mois-ci (XOF)", "Évolution")), "</details>")
  } else "<h2>Évolution des prix</h2><p class='note'>Pas de comparaison ce mois-ci : importez le classeur d'analyse du mois précédent à l'étape « Analyse mensuelle » pour l'obtenir.</p>"
  s_surv <- if (nrow(d$surveiller)) syn_table(d$surveiller, num = "Articles avec assez de prix") else "<p class='note'>Aucun : le MEB est calculé sans réserve dans tous les cercles.</p>"
  # --- fonctionnalite des marches
  maxima <- c(acc = 25, dis = 30, abo = 15, res = 20, inf = 10)
  noms_dim <- c(acc = "accessibilité", dis = "disponibilité", abo = "abordabilité", res = "résilience de l'approvisionnement", inf = "infrastructures")
  attention <- if (!is.null(sfm_ok) && nrow(sfm_ok)) {
    a <- sfm_ok[order(sfm_ok$total), , drop = FALSE]
    a <- a[seq_len(min(nrow(a), max(3, sum(a$classe %in% c(d$sfm_niveaux$grave, d$sfm_niveaux$mauvaise))), 5)), , drop = FALSE]
    paste0("<ul class='dims'>", paste0(vapply(seq_len(nrow(a)), function(i) {
      r <- a[i, ]; sc <- unlist(r[names(maxima)]); faibles <- names(maxima)[!is.na(sc) & sc < maxima / 2]
      det <- if (length(faibles)) paste0("dimensions sous la moitié de leur maximum : ", paste0(noms_dim[faibles], " (", syn_n(sc[faibles]), "/", maxima[faibles], ")", collapse = ", "))
             else { k <- names(maxima)[which.min(sc / maxima)]; paste0("aucune dimension sous la moitié ; la plus faible : ", noms_dim[[k]], " (", syn_n(sc[[k]]), "/", maxima[[k]], ")") }
      paste0("<li><b>", syn_esc(r$cercle), "</b> (", syn_esc(r$region), ") : ", syn_n(r$total), " %, ", syn_esc(tolower(r$classe)), " – ", syn_esc(det), "</li>")
    }, ""), collapse = ""), "</ul>")
  } else "<p class='note'>Aucun score calculé.</p>"
  s_sfm <- paste0(
    "<h2>Fonctionnalité des marchés (classification provisoire)</h2>",
    "<p class='note'>Le score de fonctionnalité des marchés (SFM, méthode REACH) classe chaque cercle selon le niveau de fonctionnalité de son marché, sur 100 points répartis en cinq dimensions. Classification provisoire, publiée seulement après deux cycles pilotes.</p>",
    syn_lecture(L$sfm),
    "<details><summary>Les cinq dimensions et la classification</summary><ul class='dims'>",
    "<li><b>Accessibilité des marchés (25 points)</b> : difficultés des commerçants et des clients pour accéder au marché (obstacles physiques, routes, discrimination, sécurité).</li>",
    "<li><b>Disponibilité des produits (30 points)</b> : capacité des commerçants à fournir de manière fiable les articles de base que les ménages achètent régulièrement.</li>",
    "<li><b>Abordabilité (15 points)</b> : prix du cercle par rapport à l'ensemble des marchés, difficultés financières des clients, prévisibilité des prix.</li>",
    "<li><b>Résilience des circuits d'approvisionnement (20 points)</b> : durée des stocks par rapport aux délais de réapprovisionnement, dépendance à un seul fournisseur, difficultés d'approvisionnement.</li>",
    "<li><b>Infrastructures du marché (10 points)</b> : état des bâtiments, accès à un stockage sûr, moyens de paiement acceptés.</li></ul>",
    "<p class='note'>Classification : <b>fonctionnalité complète</b> si le score dépasse 80 % et qu'aucune dimension n'est sous la moitié de son maximum ; <b>problèmes graves</b> si le score est sous 25 % ou si au moins trois dimensions sont sous la moitié de leur maximum ; <b>mauvaise fonctionnalité</b> si le score est sous 50 % ou si deux dimensions sont sous la moitié ; <b>fonctionnalité limitée</b> dans les autres cas ; <b>données insuffisantes</b> si une dimension n'a pas pu être calculée. Ensemble des marchés : médiane des scores des cercles.</p></details>",
    "<div class='carte-bloc'><div>", syn_carte_sfm(d$carte, d$points, sfm, d$sfm_couleurs), "</div><div>",
    "<div class='st'>Cercles par classe</div>", syn_barre_sfm(if (!is.null(sfm)) sfm$classe else character(0), d$sfm_couleurs, d$sfm_texte),
    "<div class='st'>Points d'attention : scores les plus bas</div>", attention,
    "<p class='note'>Un point par cercle, à son chef-lieu ; couleur de sa classe. Étiquettes : les trois scores les plus bas ; survolez un point pour les autres.</p></div></div>",
    "<h3>Score par cercle et par dimension</h3>",
    "<p class='note'>Points obtenus dans chaque dimension (maximum entre parenthèses) ; surligné : dimension sous la moitié de son maximum.</p>",
    if (!is.null(sfm)) paste0("<div class='defile'>", syn_table_sfm(sfm, d$sfm_nat_dims, d$sfm_couleurs, d$sfm_texte, setNames(maxima, names(maxima))), "</div>") else "",
    syn_html_indicateurs(d$fonct, L),
    "<p class='note'>Parts calculées sur les commerçants qui ont répondu à chaque question (y compris « ne sait pas »), comme dans la feuille « Analyse » du classeur ; cercles classés seulement à partir de ", SYN_MIN_REP, " répondants.</p>")
  paste0("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>",
    "<title>ICSM Mali – Synthèse ", syn_esc(syn_min1(d$periode)), "</title><style>", SYN_CSS, "</style></head><body><div class='page'>",
    "<header><div class='surtitre'>REACH · Initiative conjointe de suivi des marchés (ICSM)</div><h1>Mali – synthèse de ", syn_esc(syn_min1(d$periode)), "</h1>",
    "<div class='sous'>", syn_n(d$n_entretiens), " entretiens avec des commerçants dans ", d$n_cercles, " cercles, du ", syn_esc(d$date_debut), " au ", syn_esc(d$date_fin), "</div></header>",
    "<div class='alerte'><b>Provisoire.</b> Les quantités du panier alimentaire du MEB sont en cours de validation par le CWG : ne pas publier ces coûts comme MEB avant validation. Résultats indicatifs (échantillonnage raisonné des marchés et des commerçants).</div>",
    "<h2>Chiffres clés</h2>", tuiles, syn_messages(tx$messages),
    "<h2>Coût du panier alimentaire du MEB par cercle</h2>", syn_lecture(L$meb),
    "<div class='carte-bloc'><div>", syn_carte_meb(d$carte, d$points, cer, nat), "</div><div>",
    "<p class='note'>XOF par personne et par mois. Plus le bleu est foncé, plus le panier est cher (cinq classes de cercles, bornes sous la carte ; repère : ensemble des marchés). Un point par cercle, à son chef-lieu ; étiquettes : les trois cercles les plus chers et les trois moins chers. Le panier d'un cercle est celui de sa zone du CWG (céréale et tubercule de référence).</p>",
    "<div class='st'>Les cinq cercles les plus chers</div>", tab_court(head(cer_ok, 5)),
    "<div class='st'>Les cinq cercles les moins chers</div>", tab_court(cer_ok[rev(tail(seq_len(nrow(cer_ok)), 5)), , drop = FALSE]),
    "</div></div>",
    "<details><summary>Tableau : tous les cercles</summary><div class='defile'>", tab_long, "</div></details>",
    s_ecarts,
    s_evo,
    "<h2>Cercles à surveiller</h2>",
    "<p class='note'>Cercles dont le MEB n'est pas calculé (moins de ", d$min_articles, " articles du panier avec au moins ", d$min_prix, " prix) ou est à interpréter avec prudence. À l'avenir, viser ", d$objectif_prix, " prix par article dans ces cercles (feuille « Manques_a_combler » du suivi quotidien).</p>",
    s_surv,
    s_sfm,
    "<h2>Nettoyage des données</h2><ul class='net'>", paste0("<li>", d$nettoyage, "</li>", collapse = ""), "</ul>",
    "<footer>Page produite automatiquement par le tableau de bord ICSM Mali le ", format(Sys.Date(), "%d/%m/%Y"), ", à partir du classeur d'analyse ",
    syn_esc(d$fichier), ". Méthode complète : bouton « Télécharger la méthodologie » du tableau de bord. Taux de change : ", syn_n(d$eur, 3), " XOF pour 1 EUR, ",
    syn_n(d$usd, 2), " XOF pour 1 USD. Cartes : limites administratives et chefs-lieux OCHA.</footer></div></body></html>")
}
