################################################################################
# ICSM MALI (adapte du tableau de bord JMMI RCA) - DOCUMENT DE METHODOLOGIE TELECHARGEABLE (HTML)
################################################################################
# build_methodology_html() : chaine HTML autonome (CSS integre, meme mise en forme que le tableau de bord RCA),
# telechargeable depuis le tableau de bord (app.R, downloadHandler "download_methodology").
# Contenu : la note « ICSM Mali 2026 - panier de reference et outil de collecte » (parties 1 et 2) completee par
# la methode d'analyse (couverture, nettoyage, agregation, MEB alimentaire par zone du CWG, devises, SFM, limites).
# Les tableaux du panier (zones, quantites, articles, bornes) sont lus dans ressources/MLI_parametres_meb.xlsx au
# moment du telechargement : ce sont toujours ceux du calcul. Constantes pays : scripts/parametres_mli.R.
################################################################################

CSS_METHODOLOGY <- r"(
:root{
  --accent:#EE5958; --accent-dark:#B93331; --ink:#262626; --ink-soft:#595959;
  --paper:#FFFFFF; --panel:#FAFAFA; --line:#E3E3E3; --stripe:#F6F6F6; --tag-bg:#FDEDED;
  --tag-bg-warn:#FFF7E6; --tag-line-warn:#FFE1A8;
}
*{box-sizing:border-box;}
html,body{margin:0;padding:0;}
body{
  font-family:'Segoe UI',-apple-system,BlinkMacSystemFont,'Helvetica Neue',Arial,sans-serif;
  color:var(--ink); background:var(--paper); line-height:1.65; font-size:15.5px;
}
.page{max-width:900px;margin:0 auto;padding:48px 32px 100px;}
.masthead{border-bottom:4px solid var(--accent);padding-bottom:26px;margin-bottom:36px;}
.eyebrow{text-transform:uppercase;letter-spacing:.09em;font-size:12px;font-weight:700;color:var(--accent-dark);}
h1{font-size:31px;margin:10px 0 6px;line-height:1.22;}
.subtitle{font-size:17px;color:var(--ink-soft);margin:0 0 16px;font-weight:400;}
.meta{font-size:13px;color:var(--ink-soft);}
.meta b{color:var(--ink);}
h2{font-size:22px;margin:52px 0 14px;padding-top:22px;border-top:1px solid var(--line);color:var(--accent-dark);}
h2 .num{color:var(--ink-soft);font-weight:400;margin-right:8px;}
h3{font-size:17px;margin:30px 0 8px;color:var(--ink);}
h4{font-size:14.5px;margin:20px 0 6px;text-transform:uppercase;letter-spacing:.04em;color:var(--ink-soft);}
p{margin:0 0 14px;}
a{color:var(--accent-dark);}
.lead{font-size:15.5px;background:var(--panel);border-left:3px solid var(--accent);padding:14px 18px;border-radius:0 6px 6px 0;margin:14px 0 20px;}
table{width:100%;border-collapse:collapse;margin:14px 0 22px;font-size:13.8px;}
th,td{text-align:left;padding:8px 11px;border-bottom:1px solid var(--line);vertical-align:top;}
th{background:var(--accent);color:#fff;font-weight:600;font-size:13px;}
tbody tr:nth-child(even) td{background:var(--stripe);}
code{font-family:Consolas,'Courier New',monospace;font-size:12.6px;background:#fff;border:1px solid var(--line);padding:1px 5px;border-radius:3px;}
td code{background:var(--stripe);}
.foot-note{font-size:12.5px;color:var(--ink-soft);margin:-10px 0 26px;}
.indicator{margin:14px 0;padding:13px 17px;background:var(--panel);border:1px solid var(--line);border-radius:7px;}
.indicator .ind-head{font-weight:700;font-size:14.5px;margin-bottom:4px;}
.indicator .ind-head .max{font-weight:400;color:var(--ink-soft);font-size:13px;}
.formula{font-family:Consolas,'Courier New',monospace;background:#fff;border:1px solid var(--line);padding:10px 14px;border-radius:6px;font-size:13px;margin:10px 0;overflow-x:auto;white-space:pre-wrap;}
.pillar-card{border:1px solid var(--line);border-radius:8px;padding:16px 18px;margin:16px 0;}
.pillar-card .pillar-title{font-weight:700;font-size:16px;color:var(--accent-dark);}
.toc{background:var(--panel);border:1px solid var(--line);border-radius:9px;padding:20px 26px;margin-bottom:40px;}
.toc-title{font-weight:700;font-size:12.5px;text-transform:uppercase;letter-spacing:.07em;color:var(--accent-dark);margin-bottom:10px;}
.toc-list{margin:0;padding-left:22px;columns:2;column-gap:34px;list-style:decimal;}
.toc-list>li{margin-bottom:11px;font-size:14.5px;font-weight:700;break-inside:avoid;}
.toc-list>li>a{color:var(--ink);text-decoration:none;}
.toc-list>li>a:hover{color:var(--accent-dark);text-decoration:underline;}
.toc-sub{list-style:none;margin:6px 0 0;padding-left:13px;border-left:2px solid var(--line);}
.toc-sub li{margin-bottom:6px;font-size:12.8px;font-weight:400;}
.toc-sub a{color:var(--ink-soft);text-decoration:none;}
.toc-sub a:hover{color:var(--accent-dark);text-decoration:underline;}
.assumption{display:flex;gap:13px;margin-bottom:17px;padding-bottom:17px;border-bottom:1px dashed var(--line);}
.assumption:last-child{border-bottom:none;}
.assumption .n{flex:0 0 26px;height:26px;border-radius:50%;background:var(--accent);color:#fff;font-weight:700;font-size:12.5px;display:flex;align-items:center;justify-content:center;margin-top:2px;}
.assumption .body strong{display:block;margin-bottom:3px;font-size:14.8px;}
.assumption .body span.tag{display:inline-block;font-size:11px;font-weight:700;text-transform:uppercase;letter-spacing:.04em;color:var(--accent-dark);background:var(--tag-bg);border-radius:4px;padding:1px 7px;margin-right:7px;vertical-align:1px;}
.callout{background:var(--tag-bg);border:1px solid #F6C7C6;border-radius:6px;padding:12px 16px;font-size:13.6px;margin:16px 0;}
.callout.warn{background:var(--tag-bg-warn);border-color:var(--tag-line-warn);}
.callout .callout-title{font-weight:700;display:block;margin-bottom:3px;}
.two-col{display:grid;grid-template-columns:1fr 1fr;gap:18px;}
footer{margin-top:64px;padding-top:22px;border-top:1px solid var(--line);font-size:12.5px;color:var(--ink-soft);}
@media (max-width:640px){.toc-list{columns:1;} .two-col{grid-template-columns:1fr;}}
@media print{
  body{font-size:12px;}
  .toc,h2,h3,.indicator,table,.pillar-card{break-inside:avoid;}
  a{color:var(--ink);text-decoration:none;}
}
)"

# ------------------------------------------------------------------------------------------------------------
# utilitaires
# ------------------------------------------------------------------------------------------------------------
html_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
html_table <- function(df, code_cols = character(0)) {
  head <- paste0("<tr>", paste0("<th>", html_esc(names(df)), "</th>", collapse = ""), "</tr>")
  rows <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(names(df), function(cn) {
      v <- df[[cn]][i]; v <- if (is.na(v)) "" else html_esc(as.character(v))
      if (cn %in% code_cols && nzchar(v)) paste0("<code>", v, "</code>") else v
    }, character(1))
    paste0("<tr>", paste0("<td>", cells, "</td>", collapse = ""), "</tr>")
  }, character(1))
  paste0("<table><thead>", head, "</thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
}
fmt_fr <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = " ", decimal.mark = ",")
assumption <- function(n, tag, title, body) paste0("<div class='assumption'><div class='n'>", n, "</div><div class='body'><strong><span class='tag'>", tag, "</span>", title, "</strong>", body, "</div></div>")

# parametres du panier, lus au moment du telechargement (meme fichier que le calcul : pas de divergence possible)
read_methodo_params <- function(path = FICHIER_PARAMETRES_MEB) {
  rd <- function(sh) as.data.frame(readxl::read_excel(path, sheet = sh, col_types = "text"), stringsAsFactors = FALSE)
  list(articles = rd("articles"), zones = rd("zones_cwg"), composantes = rd("composantes"), parametres = rd("parametres"),
       reference = if ("reference_cwg_2023" %in% readxl::excel_sheets(path)) rd("reference_cwg_2023") else NULL)
}

build_methodology_html <- function() {
  generated_on <- format(Sys.Date(), "%d/%m/%Y")
  p <- read_methodo_params()
  lbl <- setNames(p$articles$libelle, sub("_price_item$", "", p$articles$variable))
  pv <- setNames(p$parametres$valeur, p$parametres$cle)
  taille <- pv[["taille_menage"]]; min_prix <- pv[["min_prix_marche"]]; seuil <- round(100 * as.numeric(pv[["seuil_part_prix_empruntes"]]))
  val_pv <- function(cle, defaut) if (cle %in% names(pv)) pv[[cle]] else defaut
  objectif_prix <- val_pv("objectif_prix_marche", OBJECTIF_PRIX_MARCHE); min_art <- val_pv("min_articles_locaux", MIN_ARTICLES_LOCAUX_MEB); max_prud <- val_pv("max_articles_prudence", MAX_ARTICLES_PRUDENCE_MEB)

  zones_tbl <- p$zones %>% group_by(zone_cwg) %>%
    summarise(`Régions de l'outil` = paste(region, collapse = ", "), `Céréale` = unname(lbl[first(cereale)]), Tubercule = unname(lbl[first(tubercule)]), .groups = "drop") %>%
    rename(`Zone du CWG (ancienne région)` = zone_cwg)
  comp <- p$composantes %>% filter(secteur == "alimentaire") %>%
    transmute(Groupe = groupe, Article = unname(lbl[sub("_price_item$", "", variable)]), `Variable (outil)` = variable,
              `Quantité par personne et par mois` = fmt_fr(as.numeric(quantite_par_personne_mois), 3), `Unité du prix` = unite,
              `Entre dans le panier` = recode(regle, toutes = "toutes les zones", cereale_zone = "si céréale de la zone", tubercule_zone = "si tubercule de la zone"))
  art_tbl <- p$articles %>% transmute(`Catégorie` = categorie_libelle, Article = libelle, `Variable (outil)` = variable, `Unité du prix` = unite_prix,
                                      `Bornes plausibles (XOF)` = paste0(fmt_fr(as.numeric(prix_min)), " – ", fmt_fr(as.numeric(prix_max))))
  ref_html <- if (!is.null(p$reference)) html_table(p$reference %>% transmute(`Zone du CWG` = zone_cwg, `MEB alimentaire` = fmt_fr(as.numeric(meb_alimentaire)),
                                                                                `MEB non alimentaire` = fmt_fr(as.numeric(meb_non_alimentaire)), `MEB total` = fmt_fr(as.numeric(meb_total)))) else ""

  header_html <- paste0(
    "<div class='masthead'>",
    "<div class='eyebrow'>Initiative conjointe de suivi des marchés (ICSM / JMMI) &middot; ", PAYS, "</div>",
    "<h1>Méthodologie de l'ICSM Mali 2026</h1>",
    "<div class='subtitle'>Panier de référence, outil de collecte, nettoyage, panier alimentaire du MEB par zone du CWG, conversion en euros et en dollars, Score de Fonctionnalité des Marchés</div>",
    "<div class='meta'>Document généré depuis le tableau de bord ICSM Mali le <b>", generated_on, "</b>. Il reprend la note « ICSM Mali 2026 – panier de référence et outil de collecte » ",
    "et la complète par la méthode d'analyse. Les tableaux du panier (zones, quantités, articles) sont lus dans le fichier de paramètres du tableau de bord ",
    "(<code>", FICHIER_PARAMETRES_MEB, "</code>) au moment du téléchargement : ils sont toujours ceux du calcul.</div>",
    "</div>")

  toc_html <- paste0(
    "<div class='toc'><div class='toc-title'>Table des matières</div><ol class='toc-list'>",
    "<li><a href='#apropos'>À propos de ce document</a></li>",
    "<li><a href='#contexte'>Contexte et objectifs</a></li>",
    "<li><a href='#couverture'>Couverture et échantillonnage</a></li>",
    "<li><a href='#panier'>Panier de référence et liste des articles</a><ul class='toc-sub'><li><a href='#panier-cwg'>Articles alimentaires et panier du CWG</a></li><li><a href='#panier-kcal'>Du régime du PAM aux paniers 2025 et 2026</a></li><li><a href='#panier-cereales'>Céréales par région, semoule et couverture</a></li><li><a href='#panier-changements'>Articles retirés, regroupés ou ajoutés</a></li><li><a href='#panier-nfi'>Articles non alimentaires : quels secteurs suivre</a></li></ul></li>",
    "<li><a href='#outil'>Outil de collecte</a></li>",
    "<li><a href='#nettoyage'>Nettoyage des données</a></li>",
    "<li><a href='#agregation'>Agrégation des prix</a></li>",
    "<li><a href='#meb'>Panier alimentaire du MEB par zone du CWG</a></li>",
    "<li><a href='#nonalim'>Panier non alimentaire : à venir</a></li>",
    "<li><a href='#devises'>Conversion en euros et en dollars US</a></li>",
    "<li><a href='#sfm'>Score de Fonctionnalité des Marchés</a></li>",
    "<li><a href='#limites'>Limites</a></li>",
    "<li><a href='#calendrier'>Calendrier et comparabilité avec 2025</a></li>",
    "<li><a href='#hypotheses'>Hypothèses et points à valider avec le CWG</a></li>",
    "<li><a href='#sources'>Sources et glossaire</a></li>",
    "</ol></div>")

  s_apropos <- paste0("<h2 id='apropos'><span class='num'>1.</span>À propos de ce document</h2>",
    "<p>Ce document décrit comment les données de l'ICSM Mali sont collectées, nettoyées et analysées par le tableau de bord, et comment le coût du panier alimentaire du MEB est calculé. Il s'adresse aux membres du Cash Working Group (CWG), aux partenaires de collecte et aux équipes qui utilisent les classeurs produits.</p>",
    "<div class='lead'>Le tableau de bord produit quatre classeurs : le suivi quotidien de la collecte, le classeur « à vérifier » rempli par l'équipe de suivi, le jeu de données nettoyé (avec les prix en euros et en dollars US) et l'analyse mensuelle (prix médians, coût du panier alimentaire du MEB, Score de Fonctionnalité des Marchés, analyse descriptive).</div>")

  s_contexte <- paste0("<h2 id='contexte'><span class='num'>2.</span>Contexte et objectifs</h2>",
    "<p>L'Initiative conjointe de suivi des marchés (ICSM) suit chaque mois les prix et la disponibilité des articles du panier de dépenses minimum (MEB) du CWG Mali, ainsi que le fonctionnement des marchés, pour informer les programmes de transferts monétaires. Le premier cycle 2026 est collecté du 3 au 16 décembre 2026 dans 40 cercles.</p>",
    "<p>L'outil suit <b>28 articles</b> : 18 articles alimentaires et 10 articles non alimentaires et d'énergie, contre 33 dans l'outil 2025 et 44 dans la liste proposée par le CWG. Il ajoute aux questions de prix et de fonctionnement des marchés un module de faisabilité des transferts monétaires (premier cycle seulement).</p>")

  s_couverture <- paste0("<h2 id='couverture'><span class='num'>3.</span>Couverture et échantillonnage</h2>",
    "<p>La collecte couvre 40 cercles, répartis entre trois partenaires : ACPED dans la région de Kidal, AVS dans des cercles des régions de Tombouctou et de Taoudenni, et REACH dans les autres cercles. Dans chaque cercle, le marché principal du chef-lieu est évalué ; Bamako sert de marché de référence (marché de comparaison pour les autres cercles). <b>Le marché est donc le cercle</b> : toutes les analyses par marché se font au niveau du cercle (admin2).</p>",
    "<p>Les commerçants sont choisis de façon raisonnée (détaillants établis vendant les articles suivis). Pour chaque article, au moins ", objectif_prix, " prix sont recherchés par marché auprès de commerçants différents ; d'autres commerçants sont visités jusqu'à atteindre ce nombre. Les résultats sont <b>indicatifs</b> : ils décrivent les marchés évalués et ne sont pas représentatifs de l'ensemble des marchés du pays.</p>")

  s_panier <- paste0("<h2 id='panier'><span class='num'>4.</span>Panier de référence et liste des articles</h2>",
    "<h3 id='panier-cwg'>4.1 Articles alimentaires et panier du CWG</h3>",
    "<p>Le panier alimentaire du CWG compte neuf groupes d'aliments, avec un article de référence par groupe. Seule la céréale (et le tubercule à Sikasso) change d'une ancienne région à l'autre, selon les habitudes de consommation relevées par l'ENSAN de septembre 2022. L'ICSM relève au moins un article par groupe, et pour chaque article le prix de la variété la moins chère, celle qu'achète un ménage vulnérable. Le prix est relevé dans l'unité standard ; si le commerçant vend dans une autre unité (tas, mesure, sachet), l'enquêteur note cette unité et son poids, et le prix est ramené à l'unité standard par l'outil.</p>",
    "<h3 id='panier-kcal'>4.2 Du régime du PAM aux paniers 2025 et 2026</h3>",
    "<p>Le panier minimal alimentaire de REACH part du régime de référence du PAM : 2 142 kcal par personne et par jour, réparties entre catégories d'aliments (NutVal). Les calories des catégories non suivies (pain, fromage, beurre, épices) sont reportées sur les catégories suivies, puis converties en quantités, article par article (kcal pour 100 g, part comestible).</p>",
    "<ul><li><b>Panier 2025 :</b> les articles suivis couvraient 62 % des calories du régime du PAM ; les calories manquantes étaient réparties sur toutes les catégories (× 1,61), sans poisson ni fruit.</li>",
    "<li><b>Panier 2026 :</b> les articles suivis couvrent 84 % des calories ; chaque groupe du régime du PAM garde sa part, et les calories manquantes sont réparties à l'intérieur du groupe (× 1,08). Le poisson fumé et la banane sont ajoutés ; les œufs (1 par jour) et les bananes (2 par jour) ont une quantité fixée.</li>",
    "<li><b>Viande et poisson :</b> ils se partagent les calories de leur groupe selon la dépense : 60 % pour la viande et 40 % pour le poisson, la même part en ville et en milieu rural, soit environ 4 kg de viande pour 1 kg de poisson. Les calories de la viande et du poisson ensemble (environ 485 kcal par jour) sont celles du régime du PAM.</li></ul>",
    "<h3 id='panier-cereales'>4.3 Céréales par région, semoule et couverture</h3>",
    "<p>Chaque nouvelle région reprend la céréale et le tubercule de sa région d'origine (tableau ci-dessous). Le petit mil, le sorgho, le maïs et le riz sont relevés partout : le coût du panier de chaque zone est calculé avec sa céréale, et les prix restent comparables d'une région à l'autre. <b>La semoule est relevée dans les quatre cercles de la région de Kidal</b> (Kidal, Abeïbara, Tessalit et Timétrine), dont elle est la céréale de référence ; ailleurs, elle n'apparaît pas dans la liste des articles (en décembre 2025, elle n'avait de prix que dans 5 des 21 marchés du pilote).</p>",
    html_table(zones_tbl),
    "<p class='foot-note'>Source : CWG Mali, rapport du panier de dépenses minimum (décembre 2023, tableau 1) ; rattachement des régions actuelles à leur région d'origine.</p>",
    "<h3 id='panier-changements'>4.4 Articles retirés, regroupés ou ajoutés</h3>",
    "<ul><li><b>Moins de céréales :</b> le maïs et le riz ne sont relevés qu'une fois, pour la variété la moins chère.</li>",
    "<li><b>Une seule huile :</b> l'huile végétale la moins chère (arachide ou palme).</li>",
    "<li><b>Échalote au lieu des carottes</b> (légume de contre-saison, le plus cher des légumes suivis en 2025).</li>",
    "<li><b>Poisson fumé et banane ajoutés</b> (régime du PAM, liste du CWG).</li>",
    "<li><b>Volaille, mouton et lait frais retirés ; œufs gardés.</b></li>",
    "<li><b>Non alimentaire :</b> ibuprofène, eau en bouteille, seau, bassin, bidon, pagne, SRO avec zinc et CTA retirés ; piles et allumettes ajoutées.</li></ul>",
    "<h3 id='panier-nfi'>4.5 Articles non alimentaires : quels secteurs suivre</h3>",
    "<p>Le panier non alimentaire du CWG (12 396 XOF par personne et par mois en 2023) couvre sept secteurs. L'ICSM relève les biens vendus sur les marchés : WASH et abris (eau en sachet, savons, moustiquaire), énergie (bois, charbon, piles, allumettes), protection (serviettes hygiéniques), communication (piles). L'éducation, la santé et le transport, faits surtout de services, seraient estimés avec la MSNA 2026. Le crédit téléphonique, internet, l'électricité et la vidange de latrine viendraient de sources secondaires.</p>",
    "<h4>Les 28 articles de l'outil</h4>", html_table(art_tbl, code_cols = "Variable (outil)"),
    "<p class='foot-note'>Bornes plausibles : utilisées au nettoyage pour signaler un prix à vérifier (prix de référence de décembre 2025 ÷ 5 et × 5, provisoires).</p>")

  s_outil <- paste0("<h2 id='outil'><span class='num'>5.</span>Outil de collecte</h2>",
    "<p>L'outil Kobo reprend celui de 2025, mis aux normes des standards de données JMMI de REACH/IMPACT (noms de variables, unités standard ; préfixe <code>MLI_</code> pour les variables propres au Mali). Chaque commerçant est interrogé avec un formulaire distinct.</p>",
    "<ul><li><b>A. Données du commerçant</b> (localisation, type de commerce, consentement).</li>",
    "<li><b>B. Prix, stocks et approvisionnement</b> : pour chaque article vendu, prix dans l'unité déclarée, conversion vers l'unité standard (<code>&lt;article&gt;_price_item</code>), jours de stock et de réapprovisionnement ; puis chaînes d'approvisionnement par catégorie. Ces prix alimentent les prix médians et le coût du panier par cercle et pour l'ensemble des marchés.</li>",
    "<li><b>C. Disponibilité sur le marché</b> des articles des catégories vendues.</li>",
    "<li><b>D à H. Fin du questionnaire</b> : commerçants, clients et demande ; accès au marché et sécurité ; fonctionnement du commerce ; paiements, services financiers et crédit ; faisabilité de l'aide en espèces et en coupons (questions reprises de l'évaluation de faisabilité de REACH en République centrafricaine).</li></ul>",
    "<p>Les questions du Score de Fonctionnalité des Marchés de 2025 sont gardées. Dans les questions numériques, <code>-999</code> signifie « ne sait pas ».</p>")

  s_nettoyage <- paste0("<h2 id='nettoyage'><span class='num'>6.</span>Nettoyage des données</h2>",
    "<p>Le nettoyage se fait en deux passes avec le tableau de bord, à la fin de la collecte. Pendant la collecte, le <b>suivi quotidien</b> compte les entretiens et les prix par commune, cercle et région, et signale par cercle les articles sans prix (rouge), avec moins de ", min_prix, " prix (orange : pas assez pour le MEB) et sous l'objectif de ", objectif_prix, " prix (jaune), pour que les équipes complètent la collecte. L'onglet « Manques_a_combler » liste, pour chacun des cercles évalués, les prix encore à relever et indique si le MEB du cercle serait déjà calculable ; l'onglet « Enqueteurs » donne quelques indicateurs de qualité par enquêteur (durée des entretiens, « ne sait pas », réponses « autre », prix hors des bornes, refus) pour les rappeler pendant la collecte.</p>",
    "<h3>Passe 1 « Pour suivi » : vérifications</h3>",
    "<ul><li>Réponses sans information utile (« RAS », « rien à signaler »…) et valeurs <code>-999</code> (ne sait pas) mises à vide automatiquement et journalisées.</li>",
    "<li>Consentement refusé ; valeurs suspectes (99, 999, 88, 888, -888) ; jours de stock supérieurs à 365 ; vérifications logiques de <code>ressources/check_list_mli.xlsx</code>.</li>",
    "<li>Prix normalisés (<code>&lt;article&gt;_price_item</code>) statistiquement aberrants, et prix hors des bornes plausibles de l'article : chaque prix signalé est affiché avec toutes les réponses saisies de son article (prix saisi, unité, poids de l'unité, tas).</li>",
    "<li>Quasi-doublons, entretiens avec beaucoup de valeurs manquantes, réponses « autre » à recoder.</li></ul>",
    "<h3>Passe 2 « Finale » : corrections et jeu de données final</h3>",
    "<ul><li>Les décisions de l'équipe de suivi sont appliquées (correction, valeur manquante, suppression de l'entretien).</li>",
    "<li>Tous les champs calculés de l'outil qui mènent au prix normalisé (conversion de l'unité, puis prix) sont <b>recalculés avec les formules de l'outil lui-même</b> sur les réponses corrigées ; chaque valeur recalculée est journalisée.</li>",
    "<li>Les prix sont convertis en euros et en dollars US (section 10).</li>",
    "<li>Les données personnelles sont retirées (GPS, appareil, nom de la boutique, identifiant de l'enquêteur).</li>",
    "<li>Le classeur final suit le modèle de checklist des normes minimales de nettoyage : READ_ME, survey, choices, raw_data, clean_data, cleaning_log, deletion_log, variable_tracker.</li></ul>")

  s_agregation <- paste0("<h2 id='agregation'><span class='num'>7.</span>Agrégation des prix</h2>",
    "<div class='formula'>Prix d'un article dans un cercle = médiane des prix normalisés relevés dans le cercle (à partir de ", min_prix, " prix)\nPrix d'une région / d'une zone du CWG / national = médiane des médianes des cercles où l'article a au moins ", min_prix, " prix</div>",
    "<p>Chaque cercle (marché) compte pour une observation, quel que soit le nombre de commerçants interrogés. Un article est <b>mesuré localement</b> dans un cercle à partir de ", min_prix, " prix (les TdR en demandent ", objectif_prix, " : c'est l'objectif de collecte). Avec moins de ", min_prix, " prix, le cercle prend un <b>prix de secours</b> : la médiane des médianes des cercles de la région où l'article est mesuré localement, puis de la zone du CWG, puis de l'ensemble des marchés (« Prix médian par article » : fond rose avec 1 ou 2 prix dans le cercle, police rouge sans aucun prix). Un article collecté seulement dans certaines régions (semoule : région de Kidal) est marqué « n.c. » (non collecté) ailleurs. Les prix nuls ou négatifs sont ignorés.</p>",
    "<p><b>Évolution des prix.</b> Quand le classeur d'analyse du mois précédent est importé, la feuille « Evolution des prix » compare le prix médian de chaque article, pour l'ensemble des marchés et pour chaque cercle. Une évolution qui repose sur un prix de secours (moins de ", min_prix, " prix dans le cercle) dans l'un des deux mois est grisée : elle est peu fiable. La page de synthèse du mois reprend les plus fortes hausses et baisses.</p>")

  s_meb <- paste0("<h2 id='meb'><span class='num'>8.</span>Panier alimentaire du MEB par zone du CWG</h2>",
    "<div class='lead'>Le MEB du CWG Mali varie selon l'ancienne région (9 zones). Le tableau de bord calcule donc, pour chaque cercle, le coût du <b>le panier de sa zone</b> : mêmes articles et mêmes quantités partout, sauf la céréale et le tubercule de référence.</div>",
    "<h3>Composition et quantités</h3>", html_table(comp, code_cols = "Variable (outil)"),
    "<p class='foot-note'>Quantités par personne et par mois, dans l'unité du prix de l'outil, quantité achetée (déchets compris), pour 2 142 kcal par jour (panier minimal v2). Banane : 60 bananes × 120 g.</p>",
    "<h3>Calcul</h3>",
    "<div class='formula'>Coût par personne (cercle) = Σ quantité × prix médian du cercle   (céréale et tubercule de la zone du CWG)\nCoût ménage = coût par personne × ", taille, "</div>",
    assumption(1, "Prix", paste0("Article avec moins de ", min_prix, " prix dans un cercle"), paste0("<p>Prix de secours (section 7) : médiane des cercles de la région où l'article a au moins ", min_prix, " prix, puis de la zone du CWG, puis de l'ensemble des marchés. Les articles concernés et la source de leur prix sont indiqués dans la colonne Note de la feuille du MEB.</p>")),
    assumption(2, "Suffisance", "Quand le MEB d'un cercle est-il calculé ?", paste0("<p>Le MEB alimentaire d'un cercle n'est calculé que si <b>au moins ", min_art, " articles</b> de son panier y ont au moins ", min_prix, " prix. Sinon, le coût reste vide (« données insuffisantes »). Avec ", min_art, " ou ", max_prud, " articles mesurés localement, ou si plus de ", seuil, " % de la valeur vient de prix de secours, le coût est donné « à interpréter avec prudence ». La colonne « Articles avec au moins ", min_prix, " prix » de la feuille du MEB indique le nombre d'articles mesurés localement (rouge : non calculé ; ambre : prudence).</p>")),
    assumption(3, "Niveaux", "Cercles et national", paste0("<p>Le coût est donné par cercle (marché) et pour l'ensemble des marchés : médiane des coûts des cercles calculés, car les paniers diffèrent d'une zone à l'autre ; la note de la ligne nationale indique les cercles exclus. Pas de coût agrégé par région ni par zone du CWG : la région et la zone servent de prix de secours, et la zone choisit la céréale et le tubercule du panier. Le coût par région reste seulement dans <code>meb_analysis</code> (format standard REACH, niveau admin1 : même panier, médiane des médianes des cercles de la région où l'article a au moins ", min_prix, " prix, même règle de suffisance).</p>")),
    assumption(4, "Ménage", "Taille du ménage", paste0("<p>Ménage de référence de ", taille, " personnes (médiane de la MSNA 2026). Le CWG publie ses valeurs par personne ; les deux sont donnés.</p>")),
    "<div class='callout warn'><span class='callout-title'>Valeurs provisoires</span>Les quantités du panier 2026 ne sont pas encore validées par le CWG. Elles visent 2 142 kcal par personne et par jour avec le régime de référence du PAM : la viande et le poisson y couvrent environ 485 kcal par jour (23 % de l'apport), soit 7,25 kg de viande par personne et par mois avec la répartition 60:40 ; la viande pèse alors autour de 40 % du coût du panier. Le coût obtenu est donc nettement plus élevé que le MEB alimentaire publié par le CWG en 2023 (13 225 XOF par personne et par mois au niveau national), qui repose sur les quantités consommées par une cohorte de ménages de l'ENSAN. Les coûts de l'ICSM ne doivent pas être publiés comme MEB avant validation des quantités par le CWG.</div>",
    "<h3>Ordre de grandeur : MEB du CWG en 2023</h3>",
    "<p>Valeurs publiées par le CWG, par personne et par mois, prix moyens régionaux de septembre 2023 (XOF). Le panier du CWG et sa méthode (quantités consommées par une cohorte de l'ENSAN) diffèrent de ceux de l'ICSM : la comparaison n'est qu'indicative.</p>", ref_html)

  s_nonalim <- paste0("<h2 id='nonalim'><span class='num'>9.</span>Panier non alimentaire : à venir</h2>",
    "<p>Le coût du panier non alimentaire n'est pas encore calculé : les quantités de chaque article (savons, eau, énergie, serviettes, piles, moustiquaire) et les sources des secteurs faits de services (éducation, santé, transport, communication) sont en cours d'analyse avec le CWG. Le fichier de paramètres et le code acceptent déjà des lignes non alimentaires (colonne <code>secteur</code>). Les prix des articles non alimentaires sont publiés dans « Prix médian par article ».</p>")

  s_devises <- paste0("<h2 id='devises'><span class='num'>10.</span>Conversion en euros et en dollars US</h2>",
    "<p>Les taux sont saisis à l'étape « Finale » du nettoyage, enregistrés dans la feuille READ_ME du jeu de données final, puis relus par l'analyse : les prix et le MEB sont convertis avec les mêmes taux.</p>",
    "<ul><li><b>Euro :</b> parité fixe du franc CFA, ", DEFAULT_EUR_XRATE, " XOF pour 1 EUR.</li>",
    "<li><b>Dollar US :</b> cours de référence de la BCEAO pour la période de collecte (valeur pré-remplie : ", DEFAULT_USD_XRATE, " XOF pour 1 USD au ", format(as.Date(XRATE_DATE), "%d/%m/%Y"), "), à mettre à jour à chaque cycle.</li></ul>",
    "<div class='formula'>&lt;article&gt;_price_eur_xrate_official = arrondi(&lt;article&gt;_price_item ÷ taux EUR ; 2)\n&lt;article&gt;_price_usd_xrate_official = arrondi(&lt;article&gt;_price_item ÷ taux USD ; 2)</div>",
    "<p>Deux colonnes par article (56 au total), placées juste après le prix en XOF, selon la nomenclature des standards de données JMMI du siège. Dans l'analyse, le MEB est donné en XOF, en euros et en dollars US ; la feuille <code>meb_analysis</code> suit le format de la base HQ (<code>meb_food_local_currency</code>, <code>meb_food_usd_xrate_official</code>…).</p>")

  s_sfm <- paste0("<h2 id='sfm'><span class='num'>11.</span>Score de Fonctionnalité des Marchés</h2>",
    "<p>Le score (sur 100) suit la méthode standard de REACH ; il est calculé par cercle (marché), puis le national est la médiane des scores des cercles.</p>",
    html_table(data.frame(`Pilier` = c("Accessibilité", "Disponibilité", "Accessibilité financière", "Résilience des circuits d'approvisionnement", "Infrastructures"),
                          `Poids` = c(25, 30, 15, 20, 10),
                          `Indicateurs (questions)` = c("AC.1 problèmes d'accès physique, AC.2 routes dangereuses (mfs_ac1) ; AC.3 groupes empêchés d'accéder au marché (mfs_ac3, choix multiple) ; AC.4 incidents de sécurité (mfs_ac4)",
                                                        "AV.1 réponse la plus fréquente pour chaque article, parmi largement disponible (3), limitée (2) et indisponible (0) ; « ne sait pas » et « préfère ne pas répondre » ne sont pas comptés",
                                                        "AF.1 prix médian du cercle comparé à la médiane nationale ; AF.2 difficultés financières des clients ; AF.3 capacité à prévoir les prix",
                                                        "RE.1 jours de stock moins jours de réapprovisionnement ; RE.3 dépendance à un seul fournisseur (10 catégories) ; RE.4 difficultés de réapprovisionnement",
                                                        "IN.1 bâtiments dangereux ; IN.2 stockage sécurisé ; IN.3 moyens de paiement autres que les espèces"),
                          check.names = FALSE)),
    "<p><b>Adaptations au Mali.</b> Les maximums des piliers Disponibilité et Résilience ne comptent que les articles et les catégories renseignés dans le cercle : la semoule, demandée seulement dans la région de Kidal, ne pénalise pas les autres cercles. Chaque part de commerçants est calculée sur ceux qui ont répondu à la question. AF.1 compare le prix médian du cercle au prix national, c'est-à-dire à la médiane des médianes des cercles. Si la question des moyens de paiement (IN.3, module finance) n'est pas posée lors d'un cycle, le pilier Infrastructures est calculé sur IN.1 et IN.2 (sur 7, ramené à 10). Les parts sont comparées aux seuils sans arrondi.</p>",
    "<p><b>Ligne nationale et régions.</b> Chaque pilier et le score total sont la médiane des valeurs des cercles, calculées séparément : la somme des piliers nationaux peut donc différer du score total national. La classification nationale applique les règles ci-dessous à ces médianes. Dans <code>mfs_analysis</code>, une région est la médiane des cercles de la région.</p>",
    "<p>Chaque pilier est ramené à son poids (score brut ÷ score maximum × poids). Classification (dans cet ordre) : <b>données insuffisantes</b> si un pilier ne peut pas être calculé ; <b>problèmes graves</b> si le score est inférieur à 25 % ou si au moins 3 piliers sont sous 50 % de leur maximum ; <b>mauvaise fonctionnalité</b> si le score est inférieur à 50 % ou si 2 piliers sont sous 50 % ; <b>fonctionnalité complète</b> si le score dépasse 80 % sans aucun pilier sous 50 % ; <b>fonctionnalité limitée</b> dans les autres cas. <b>Classification provisoire</b> : les TdR prévoient de ne publier les catégories qu'après deux cycles pilotes.</p>",
    "<div class='callout warn'><span class='callout-title'>Codes de l'outil Mali</span>Les codes de choix utilisés par le score (ex. <code>nsp</code>, <code>nspr</code>, <code>largement_disponible</code>) sont déclarés dans <code>scripts/mfs.R</code> ; à chaque analyse, le journal signale tout code absent de l'outil (un code absent ferait valoir 0 à l'indicateur).</div>")

  s_limites <- paste0("<h2 id='limites'><span class='num'>12.</span>Limites</h2>",
    "<ul><li>Échantillonnage raisonné : résultats indicatifs, un marché par cercle.</li>",
    "<li>Quantités du panier 2026 provisoires (notamment la répartition viande et poisson, fondée sur un prix implicite du poisson tant que le premier cycle ne donne pas son prix).</li>",
    "<li>Le panier du CWG fixe une céréale par ancienne région ; les habitudes peuvent varier à l'intérieur d'une région.</li>",
    "<li>Prix déclarés par les commerçants, dans des unités locales converties avec des poids déclarés ou de référence (tas, pièces).</li>",
    "<li>Panier non alimentaire non encore calculé.</li></ul>")

  s_calendrier <- paste0("<h2 id='calendrier'><span class='num'>13.</span>Calendrier et comparabilité avec 2025</h2>",
    "<p>Collecte mensuelle du 1er au 15 du mois, de décembre 2026 à novembre 2027 (premier cycle : 3–16 décembre 2026). Les sections finance et faisabilité ne sont collectées qu'au premier cycle.</p>",
    "<p>Les quantités du panier 2026 diffèrent de celles du PMA publié en 2025 (méthode de répartition des calories, œufs et bananes fixés, poisson et banane ajoutés) : comparer le coût 2026 au PMA 2025 crée une rupture de série. La feuille « Evolution du MEB alimentaire », créée seulement quand le classeur d'analyse du mois précédent est importé, compare deux cycles 2026 calculés avec les mêmes paramètres.</p>")

  s_hyp <- paste0("<h2 id='hypotheses'><span class='num'>14.</span>Hypothèses et points à valider avec le CWG</h2>",
    assumption(1, "Panier", "Quantités alimentaires provisoires", "<p>Viande et poisson répartis 60:40 en valeur (environ 4:1 en poids) : part de la viande à vérifier avec l'EHCVM, rapport de poids à recalculer avec le prix du poisson fumé relevé au premier cycle ; calories de la viande et du poisson (23 % de l'apport) à confirmer.</p>"),
    assumption(2, "Non alimentaire", "Quantités et poids des articles non alimentaires", "<p>À décider avec le CWG (communication, protection, énergie, WASH et abris), ainsi que les sources des services sans prix de marché (crédit téléphonique, internet, électricité, vidange de latrine).</p>"),
    assumption(3, "Prix", "Bornes de prix plausibles", "<p>Provisoires (÷ 5 et × 5 du prix de référence de décembre 2025) ; à resserrer après le premier cycle dans la feuille « articles » du fichier de paramètres.</p>"),
    assumption(4, "Devise", "Taux du dollar", "<p>Cours de référence de la BCEAO de la période de collecte, à saisir à chaque cycle.</p>"))

  s_sources <- paste0("<h2 id='sources'><span class='num'>15.</span>Sources et glossaire</h2>",
    "<ul><li>CWG Mali, rapport du panier de dépenses minimum et valeur de transferts (décembre 2023 ; janvier 2025 pour la liste des céréales) ; liste de produits du CWG (novembre 2026).</li>",
    "<li>REACH, termes de référence ICSM Mali 2026 (v2) ; note « ICSM Mali 2026 – panier de référence et outil de collecte » (décembre 2026) ; JMMI I Mali I Panier minimal v2.</li>",
    "<li>Outil ICSM 2026 (v11.1) et son plan d'analyse (DAP) ; standards de données JMMI de REACH/IMPACT (2024).</li>",
    "<li>BCEAO, cours de référence des principales devises contre franc CFA.</li></ul>",
    "<h3>Glossaire</h3>", html_table(data.frame(Sigle = c("BCEAO", "CTA", "CWG", "DAP", "EHCVM", "ENSAN", "ICSM / JMMI", "MEB", "MSNA", "PAM", "PMA", "SFM / MFS", "SRO", "TdR", "XOF"), Signification = c("Banque centrale des États de l'Afrique de l'Ouest", "Combinaison thérapeutique à base d'artémisinine (antipaludique)", "Cash Working Group (groupe de travail sur les transferts monétaires)", "Plan d'analyse des données (onglet de l'outil)", "Enquête harmonisée sur les conditions de vie des ménages (INSTAT)", "Enquête nationale sur la sécurité alimentaire et nutritionnelle", "Initiative conjointe de suivi des marchés (Joint Market Monitoring Initiative)", "Panier de dépenses minimum (Minimum Expenditure Basket)", "Évaluation multisectorielle des besoins (Multi-Sector Needs Assessment)", "Programme alimentaire mondial", "Panier minimal alimentaire publié par REACH (série 2025)", "Score de fonctionnalité des marchés (Market Functionality Score)", "Sels de réhydratation orale", "Termes de référence", "Franc CFA de l'Afrique de l'Ouest (code ISO)"), check.names = FALSE)))

  footer <- paste0("<footer>ICSM Mali &middot; tableau de bord adapté du tableau de bord JMMI de la République centrafricaine &middot; document généré le ", generated_on, ".</footer>")

  paste0("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><title>Méthodologie ICSM Mali 2026</title><style>", CSS_METHODOLOGY,
         "</style></head><body><div class='page'>", header_html, toc_html, s_apropos, s_contexte, s_couverture, s_panier, s_outil,
         s_nettoyage, s_agregation, s_meb, s_nonalim, s_devises, s_sfm, s_limites, s_calendrier, s_hyp, s_sources, footer, "</div></body></html>")
}
