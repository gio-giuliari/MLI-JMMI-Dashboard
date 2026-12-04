################################################################################
# ICSM MALI - PAGE DE SYNTHESE MENSUELLE (HTML autonome, sourcee par 3_analyse_mensuelle.R)
################################################################################
# build_synthese_html(d) : une page en francais, a partager en interne, avec les chiffres cles du mois :
#   chiffres cles (MEB alimentaire national, couverture, cercles calcules), carte des regions (cout du MEB sur une
#   echelle d'intensite) avec son tableau, evolution des prix (si le mois precedent a ete importe), cercles a
#   surveiller, fonctionnalite des marches (provisoire), nettoyage des donnees. Pas de niveau « zone du CWG » (retire
#   du classeur d'analyse le 04/12/2026).
# Graphiques en SVG integre (aucune bibliotheque a l'execution) ; carte : ressources/MLI_regions_svg.csv (construit par
# 06.scripts/MLI_dashboard_carte_regions.R). Couleurs : rampe bleue sequentielle pour la carte (clair = moins cher) ;
# rouge / bleu pour les hausses / baisses de prix ; classes du SFM avec les couleurs de la feuille « Score de Fonctionnalité ».
# Chaque barre / region / bloc a une infobulle (survol) et chaque graphique a son tableau.
################################################################################

SYN_COUL <- list(serie = "#257de0", hausse = "#ec4647", baisse = "#257de0", neutre = "#e3e3e3", encre = "#191919",
                 encre2 = "#666666", grille = "#e7e7e7", axe = "#c2c2c2", fond_page = "#f9f9f9")

syn_esc <- function(x) { x <- gsub("&", "&amp;", as.character(x), fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); x <- gsub(">", "&gt;", x, fixed = TRUE); gsub("\"", "&quot;", x, fixed = TRUE) }
syn_n <- function(x, d = 0) ifelse(is.na(x), "–", formatC(round(x, d), format = "f", digits = d, big.mark = " ", decimal.mark = ","))
syn_pct <- function(x, d = 1) ifelse(is.na(x), "–", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), formatC(abs(100 * x), format = "f", digits = d, decimal.mark = ","), " %"))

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

# Carte des regions : cout du panier alimentaire du MEB par personne sur une ECHELLE D'INTENSITE (demande utilisateur,
# 04/12/2026) - une seule teinte, du bleu clair (moins cher) au bleu fonce (plus cher), en 5 classes (quintiles des
# regions calculees, bornes arrondies). Hachures : region evaluee sans MEB calcule ; blanc a contour gris : region sans
# cercle evalue. Legende = barre de couleurs graduee avec les bornes en XOF et un repere pour l'ensemble des marches.
# Rampe sequentielle bleue de la reference dataviz (pas 100, 250, 400, 550, 700) : pas de nuance proche du gris des
# regions non evaluees ni des hachures.
SYN_RAMPE <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")
SYN_SANS <- "#ffffff"   # region sans cercle evalue : blanche a contour gris (bien distincte du bleu le plus clair)

syn_bornes <- function(v, n = length(SYN_RAMPE)) {
  v <- v[!is.na(v)]
  if (length(v) < 2 || diff(range(v)) == 0) return(numeric(0))
  unite <- 10^max(0, floor(log10(stats::median(v))) - 1)                     # ex. 50 000 -> arrondi au millier
  b <- unique(round(stats::quantile(v, probs = seq_len(n - 1) / n, names = FALSE) / unite) * unite)
  b[b > min(v) & b <= max(v)]
}
syn_classe <- function(x, b) ifelse(is.na(x), NA_integer_, findInterval(x, b) + 1L)

syn_carte <- function(carte, reg, nat) {
  if (is.null(carte) || !nrow(carte)) return("")
  vb <- carte$viewbox[1]
  b <- syn_bornes(reg$cout); rampe <- SYN_RAMPE[if (length(b) + 1 < length(SYN_RAMPE)) round(seq(1, length(SYN_RAMPE), length.out = length(b) + 1)) else seq_along(SYN_RAMPE)]
  s <- paste0("<svg viewBox='", vb, "' class='carte' role='img' aria-label='Coût du panier alimentaire du MEB par région (échelle de couleur)'>",
              "<defs><pattern id='hachures' width='6' height='6' patternUnits='userSpaceOnUse' patternTransform='rotate(45)'>",
              "<rect width='6' height='6' fill='#ffffff'/><line x1='0' y1='0' x2='0' y2='6' stroke='#9c9c9c' stroke-width='1.5'/></pattern></defs>")
  lab <- ""
  for (k in seq_len(nrow(carte))) {
    r <- reg[match(carte$admin1[k], reg$admin1_code), ]
    etat <- if (!nrow(r) || is.na(r$admin1_code)) "ne" else if (is.na(r$cout)) "nc" else "ok"
    fill <- switch(etat, ne = SYN_SANS, nc = "url(#hachures)", ok = rampe[syn_classe(r$cout, b)])
    titre <- switch(etat, ne = paste0(carte$nom[k], " : pas de cercle évalué"), nc = paste0(r$region, " : MEB non calculé (données insuffisantes)"),
                    ok = paste0(r$region, " : ", syn_n(r$cout), " XOF par personne et par mois (", syn_pct(r$cout / nat - 1), " par rapport à l'ensemble des marchés)"))
    s <- paste0(s, sprintf("<path d='%s' fill='%s' stroke='%s' stroke-width='1.5' stroke-linejoin='round'><title>%s</title></path>", carte$chemin[k], fill,
                           if (etat == "ne") "#bdbdbd" else "#ffffff", syn_esc(titre)))
    # district de Bamako : trop petit a cette echelle -> pastille de sa couleur, avec anneau blanc
    if (carte$admin1[k] %in% "ML00") s <- paste0(s, sprintf("<circle cx='%.1f' cy='%.1f' r='9' fill='%s' stroke='#ffffff' stroke-width='2'><title>%s</title></circle>",
                                                          carte$lx[k], carte$ly[k], fill, syn_esc(titre)))
    if (etat != "ne") lab <- paste0(lab, sprintf("<text x='%.1f' y='%.1f' class='carte-lab' text-anchor='middle'>%s</text>", carte$lx[k],
                                                 carte$ly[k] + if (carte$admin1[k] %in% "ML00") 24 else 5, syn_esc(r$region)))
  }
  s <- paste0(s, lab, "</svg>")
  paste0(s, syn_legende_intensite(b, rampe, reg$cout, nat))
}

# legende de la carte : barre de couleurs graduee (une case par classe), bornes en XOF sous les jonctions, repere de
# l'ensemble des marches au-dessus, puis les deux cas sans couleur (hachures, gris)
syn_legende_intensite <- function(b, rampe, v, nat) {
  v <- v[!is.na(v)]
  if (!length(v)) return("")
  W <- 460; x0 <- 10; hb <- 14; y0 <- 26; nc <- length(rampe); wc <- (W - 2 * x0) / nc
  s <- sprintf("<svg viewBox='0 0 %d 66' class='leg-int' role='img' aria-label='Échelle des coûts'>", W)
  for (i in seq_len(nc)) {
    s <- paste0(s, sprintf("<rect x='%.1f' y='%d' width='%.1f' height='%d' fill='%s'><title>%s</title></rect>", x0 + (i - 1) * wc + if (i > 1) 1 else 0, y0, wc - if (i > 1) 1 else 0, hb, rampe[i],
                                 syn_esc(if (nc == 1) "toutes les régions" else if (i == 1) paste0("moins de ", syn_n(b[1]), " XOF") else if (i == nc) paste0(syn_n(b[nc - 1]), " XOF et plus") else paste0(syn_n(b[i - 1]), " à ", syn_n(b[i]), " XOF"))))
  }
  # bornes : minimum, jonctions, maximum des regions calculees
  bords <- c(min(v), b, max(v))
  for (i in seq_along(bords)) s <- paste0(s, sprintf("<text x='%.1f' y='%d' class='val2' text-anchor='%s'>%s</text>", x0 + (i - 1) * wc, y0 + hb + 15,
                                                     if (i == 1) "start" else if (i == length(bords)) "end" else "middle", syn_n(bords[i])))
  # repere de l'ensemble des marches : position dans sa classe, proportionnelle entre les bornes de la classe
  if (!is.na(nat)) {
    k <- syn_classe(nat, b); lo <- bords[k]; hi <- bords[k + 1]
    xn <- x0 + (k - 1) * wc + if (is.finite(hi - lo) && hi > lo) wc * min(1, max(0, (nat - lo) / (hi - lo))) else wc / 2
    s <- paste0(s, sprintf("<path d='M%.1f %d l-5 -7 h10 Z' fill='%s'/>", xn, y0 - 1, SYN_COUL$encre),
                sprintf("<text x='%.1f' y='%d' class='val2' text-anchor='%s'>Ensemble des marchés : %s</text>", xn, y0 - 10,
                        if (xn < W * 0.25) "start" else if (xn > W * 0.75) "end" else "middle", syn_n(nat)))
  }
  paste0(s, "</svg><div class='legende'><span class='leg'>XOF par personne et par mois, médiane des cercles de chaque région</span>",
         "<span class='leg'><span class='sw hach'></span>Évaluée, MEB non calculé (données insuffisantes)</span>",
         "<span class='leg'><span class='sw' style='background:", SYN_SANS, "'></span>Région sans cercle évalué</span></div>")
}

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

# classes du SFM : barre segmentee (une partie par classe, nombre de cercles inscrit si la place le permet)
syn_barre_sfm <- function(cl, couleurs, texte) {
  n <- table(factor(cl, levels = names(couleurs))); n <- n[n > 0]
  if (!length(n)) return("")
  W <- 680; H <- 28; tot <- sum(n); x <- 0
  s <- sprintf("<svg viewBox='0 0 %d %d' class='graph segm' role='img' aria-label='Classification des cercles'>", W, H)
  for (k in names(n)) {
    w <- W * n[[k]] / tot
    s <- paste0(s, sprintf("<rect x='%.1f' y='0' width='%.1f' height='%d' rx='4' fill='%s'><title>%s : %d cercle(s)</title></rect>", x + 1, max(0, w - 2), H, couleurs[[k]], syn_esc(k), n[[k]]))
    if (w > 34) s <- paste0(s, sprintf("<text x='%.1f' y='19' class='segm-lab' fill='%s'>%d</text>", x + 8, texte[[k]], n[[k]]))
    x <- x + w
  }
  s <- paste0(s, "</svg>")
  leg <- paste0("<div class='legende'>", paste0(vapply(names(n), function(k) sprintf("<span class='leg'><span class='sw' style='background:%s'></span>%s%s</span>",
                couleurs[[k]], syn_esc(k), if (W * n[[k]] / tot <= 34) paste0(" (", n[[k]], ")") else ""), ""), collapse = ""), "</div>")
  paste0(s, leg)
}

syn_table <- function(df, num = character(0)) {
  h <- paste0("<tr>", paste0("<th>", syn_esc(names(df)), "</th>", collapse = ""), "</tr>")
  b <- vapply(seq_len(nrow(df)), function(i) paste0("<tr>", paste0(vapply(names(df), function(n) {
    v <- df[[n]][i]; paste0("<td", if (n %in% num) " class='num'" else "", ">", if (is.na(v)) "–" else syn_esc(v), "</td>")
  }, ""), collapse = ""), "</tr>"), "")
  paste0("<table>", h, paste0(b, collapse = ""), "</table>")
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
.alerte{background:#fff2cc;border-left:4px solid #c00000;padding:10px 14px;border-radius:4px;margin:12px 0 4px;font-size:13.5px;}
.tuiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:12px;margin-top:10px;}
.tuile{background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:12px 14px;}
.tuile .lib{color:var(--encre2);font-size:13px;} .tuile .val{font-size:24px;font-weight:600;margin-top:2px;} .tuile .det{color:var(--encre2);font-size:12.5px;}
.tuile.hero{grid-column:span 2;} .tuile.hero .val{font-size:48px;line-height:1.1;}
.carte-bloc{display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1fr);gap:18px;align-items:start;}
.carte-bloc table{font-size:12px;} .carte-bloc th,.carte-bloc td{padding:4px 6px;} .defile{overflow-x:auto;}
@media (max-width:760px){.carte-bloc{grid-template-columns:1fr;} .tuile.hero{grid-column:auto;}}
svg.graph{width:100%;height:auto;background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;padding:8px;}
svg.segm{border:none;padding:0;background:none;}
svg.carte{width:100%;height:auto;background:#fff;border:1px solid rgba(11,11,11,.10);border-radius:8px;}
svg.leg-int{width:100%;max-width:460px;height:auto;display:block;margin-top:6px;}
svg text{font-family:system-ui,-apple-system,'Segoe UI',sans-serif;}
.lab{font-size:12.5px;fill:#666666;} .val,.val2{paint-order:stroke;stroke:#ffffff;stroke-width:3px;} .val{font-size:12.5px;fill:#191919;font-weight:600;} .val2{font-size:12px;fill:#666666;}
.carte-lab{font-size:13px;fill:#191919;paint-order:stroke;stroke:#ffffff;stroke-width:3.5px;pointer-events:none;}
.segm-lab{font-size:13px;font-weight:700;}
path:hover,rect:hover{opacity:.8;}
.legende{display:flex;flex-wrap:wrap;gap:6px 16px;margin:8px 0 2px;font-size:12.5px;color:var(--encre2);}
.leg{display:inline-flex;align-items:center;gap:6px;} .sw{display:inline-block;width:14px;height:14px;border-radius:3px;border:1px solid rgba(11,11,11,.15);}
.sw.hach{background:repeating-linear-gradient(45deg,#fff,#fff 3px,#9c9c9c 3px,#9c9c9c 4.5px);}
table{border-collapse:collapse;width:100%;background:#fff;font-size:13px;margin:8px 0;}
th{background:var(--rouge);color:#fff;text-align:left;padding:6px 8px;font-weight:600;} td{padding:5px 8px;border-bottom:1px solid var(--ligne);vertical-align:top;}
td.num{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap;}
details{margin:6px 0;} summary{cursor:pointer;color:var(--encre2);font-size:13px;}
.note{color:var(--encre2);font-size:13px;} ul.net{margin:6px 0;padding-left:20px;}
footer{margin-top:34px;padding-top:12px;border-top:1px solid var(--ligne);color:var(--encre2);font-size:12.5px;}
@media print{body{background:#fff;} .page{padding:0;} details{display:block;} details>summary{display:none;} h2{break-after:avoid;} svg{break-inside:avoid;}}
"

# d : liste construite par 3_analyse_mensuelle.R (voir l'appel)
build_synthese_html <- function(d) {
  tuile <- function(lib, val, det = "", cl = "") paste0("<div class='tuile ", cl, "'><div class='lib'>", syn_esc(lib), "</div><div class='val'>", val, "</div>",
                                                         if (nzchar(det)) paste0("<div class='det'>", det, "</div>") else "", "</div>")
  nat <- d$meb_nat
  tuiles <- paste0("<div class='tuiles'>",
    tuile("Panier alimentaire du MEB, ensemble des marchés (XOF par personne et par mois)", syn_n(nat),
          paste0("Ménage de ", d$taille, " : ", syn_n(nat * d$taille), " XOF · ", syn_n(nat * d$taille / d$eur, 2), " EUR · ", syn_n(nat * d$taille / d$usd, 2), " USD"), "hero"),
    tuile("Entretiens retenus", syn_n(d$n_entretiens), paste0(syn_n(d$n_supprimes), " supprimés au nettoyage")),
    tuile("Cercles couverts", paste0(d$n_cercles, if (!is.na(d$n_attendus)) paste0("/", d$n_attendus) else ""), if (!is.na(d$n_attendus)) "cercles de la liste du CWG avec des entretiens" else ""),
    tuile("Cercles avec un MEB calculé", paste0(d$n_meb_ok, "/", d$n_cercles), paste0(d$n_meb_prudence, " à interpréter avec prudence · ", d$n_meb_insuff, " données insuffisantes")),
    tuile("Fonctionnalité des marchés (provisoire)", syn_esc(d$sfm_nat), "classification de l'ensemble des marchés"),
    "</div>")
  # tableau a cote de la carte : du plus cher au moins cher (classement lisible sans la carte), non calcules a la fin
  reg_tab <- d$regions %>% arrange(is.na(cout), desc(cout), region) %>%
    transmute(`Région` = region, `Cercles` = n_cercles, `XOF par personne` = syn_n(cout),
              `Écart à l'ensemble` = ifelse(is.na(cout), "–", syn_pct(cout / nat - 1)), `État` = etat)
  s_evo <- if (!is.null(d$evo)) {
    paste0("<h2>Évolution des prix depuis ", syn_esc(d$lab_prev), "</h2>",
           "<p class='note'>Prix médian de l'ensemble des marchés : les cinq plus fortes hausses (rouge) et baisses (bleu). Toutes les évolutions, par cercle aussi, sont dans la feuille « Evolution des prix » du classeur d'analyse.</p>",
           syn_graph_evolution(d$evo),
           "<details><summary>Tableau : tous les articles</summary>", syn_table(d$evo %>% transmute(Article = article, `Unité` = unite, `Mois précédent (XOF)` = syn_n(prec),
                                                                                               `Ce mois-ci (XOF)` = syn_n(cur), `Évolution` = syn_pct(evolution)),
                                                                                    num = c("Mois précédent (XOF)", "Ce mois-ci (XOF)", "Évolution")), "</details>")
  } else "<h2>Évolution des prix</h2><p class='note'>Pas de comparaison ce mois-ci : importez le classeur d'analyse du mois précédent à l'étape « Analyse mensuelle » pour l'obtenir.</p>"
  s_surv <- if (nrow(d$surveiller)) syn_table(d$surveiller, num = "Articles avec assez de prix") else "<p class='note'>Aucun : le MEB est calculé sans réserve dans tous les cercles.</p>"
  piliers <- syn_table(d$piliers, num = c("Médiane des cercles", "Maximum"))
  paste0("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>",
    "<title>ICSM Mali – Synthèse ", syn_esc(d$periode), "</title><style>", SYN_CSS, "</style></head><body><div class='page'>",
    "<header><div class='surtitre'>REACH · Initiative conjointe de suivi des marchés (ICSM)</div><h1>Mali – synthèse de ", syn_esc(d$periode), "</h1>",
    "<div class='sous'>", syn_n(d$n_entretiens), " entretiens avec des commerçants dans ", d$n_cercles, " cercles, du ", syn_esc(d$date_debut), " au ", syn_esc(d$date_fin), "</div></header>",
    "<div class='alerte'><b>Provisoire.</b> Les quantités du panier alimentaire du MEB sont en cours de validation par le CWG : ne pas publier ces coûts comme MEB avant validation. Résultats indicatifs (échantillonnage raisonné des marchés et des commerçants).</div>",
    "<h2>Chiffres clés</h2>", tuiles,
    "<h2>Coût du panier alimentaire du MEB par région</h2>",
    "<div class='carte-bloc'><div>", syn_carte(d$carte, d$regions, nat), "</div><div>",
    "<p class='note'>XOF par personne et par mois. Plus le bleu est foncé, plus le panier est cher (cinq classes de régions, bornes sous la carte ; repère : ensemble des marchés). Survolez une région pour voir son coût. Le panier d'une région est celui de sa zone du CWG (céréale et tubercule de référence), coûté avec la médiane des prix de ses cercles.</p>",
    "<div class='defile'>", syn_table(reg_tab, num = c("Cercles", "XOF par personne", "Écart à l'ensemble")), "</div></div></div>",
    s_evo,
    "<h2>Cercles à surveiller</h2>",
    "<p class='note'>Cercles dont le MEB n'est pas calculé (moins de ", d$min_articles, " articles du panier avec au moins ", d$min_prix, " prix) ou est à interpréter avec prudence. À l'avenir, viser ", d$objectif_prix, " prix par article dans ces cercles (feuille « Manques_a_combler » du suivi quotidien).</p>",
    s_surv,
    "<h2>Fonctionnalité des marchés (classification provisoire)</h2>",
    "<p class='note'>Score de fonctionnalité des marchés (méthode REACH), par cercle. Classification provisoire, publiée seulement après deux cycles pilotes.</p>",
    syn_barre_sfm(d$sfm_cercles, d$sfm_couleurs, d$sfm_texte),
    "<details><summary>Tableau : médiane des cercles pour chaque pilier</summary>", piliers, "</details>",
    "<h2>Nettoyage des données</h2><ul class='net'>", paste0("<li>", d$nettoyage, "</li>", collapse = ""), "</ul>",
    "<footer>Page produite automatiquement par le tableau de bord ICSM Mali le ", format(Sys.Date(), "%d/%m/%Y"), ", à partir du classeur d'analyse ",
    syn_esc(d$fichier), ". Méthode complète : bouton « Télécharger la méthodologie » du tableau de bord. Taux de change : ", syn_n(d$eur, 3), " XOF pour 1 EUR, ",
    syn_n(d$usd, 2), " XOF pour 1 USD.</footer></div></body></html>")
}
