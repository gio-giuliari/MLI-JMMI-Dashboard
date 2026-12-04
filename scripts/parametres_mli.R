################################################################################
# ICSM MALI - PARAMETRES PAYS (charges par app.R et par chaque script principal)
################################################################################
# Toutes les valeurs propres au Mali sont reunies ici (le tableau de bord RCA les avait codees en dur
# dans chaque script). Pour un autre pays ou une autre annee, modifier ce fichier et
# ressources/MLI_parametres_meb.xlsx (articles, zones du CWG, quantites du panier) - pas les scripts.
################################################################################

PAYS <- "Mali"
PAYS_ISO3 <- "MLI"                       # code pays des fichiers et des feuilles HQ (meb_analysis, mfs_analysis)
LIBELLE_PROJET <- "ICSM"                 # Initiative conjointe de suivi des marches (JMMI)
LIBELLE_NATIONAL <- "Mali"               # libelle de la ligne nationale (suivi quotidien)
LIBELLE_ENSEMBLE <- "Ensemble des marchés évalués"   # libelle de la ligne nationale (analyse)

#-------------------------------------------------------------------------------
# monnaie et taux de change
#-------------------------------------------------------------------------------
DEVISE <- "XOF"                          # franc CFA de l'UEMOA (code ISO 4217)
DEVISE_LIBELLE <- "francs CFA (XOF)"
# taux pre-remplis dans le tableau de bord (etape "Finale" du nettoyage), modifiables avant chaque lancement.
# EUR : parite fixe du franc CFA (655,957 XOF pour 1 EUR). USD : cours de reference de la BCEAO, a mettre a
# jour a chaque cycle (https://www.bceao.int/fr/cours/cours-de-reference-des-principales-devises-contre-Franc-CFA).
DEFAULT_EUR_XRATE <- 655.957
DEFAULT_USD_XRATE <- 601.41
XRATE_DATE <- "2026-12-01"
XRATE_SOURCE <- "BCEAO, cours de référence des principales devises contre franc CFA"

#-------------------------------------------------------------------------------
# texte de la feuille READ_ME (jeu de donnees nettoye et classeur d'analyse)
#-------------------------------------------------------------------------------
# Tire des termes de reference de l'ICSM Mali 2026 (contexte, objectifs, questions de recherche, methodologie, limites)
# et du DAP 2026 (Lisez-Moi : presentation et methodologie de l'ICSM). Le texte ne renvoie a aucun document exterieur
# au classeur (demande utilisateur, 04/12/2026). Les lignes calculees (periode, couverture, nombre d'enquetes, taux,
# partenaires) sont ajoutees par write_read_me_sheet() (scripts/fonctions_nettoyage.R) et par l'analyse.
READ_ME_CONTEXTE <- paste(
  "Le Mali traverse une crise prolongée : conflit dans le Nord et le Centre, blocus de plusieurs villes et, depuis septembre 2025, crise du carburant qui perturbe l'approvisionnement des marchés, augmente les coûts de transport et pèse sur les prix.",
  "La plupart des ménages achètent leur nourriture au marché, et les transferts monétaires (espèces, coupons) sont une modalité clé de la réponse humanitaire.",
  "Le suivi des prix existant porte surtout sur les denrées alimentaires ; il renseigne peu sur les articles non alimentaires et l'énergie, les stocks, les délais de réapprovisionnement ou l'accès au cash.",
  "L'Initiative conjointe de suivi des marchés (ICSM / JMMI), conduite par REACH avec le Cash Working Group (CWG) du Mali et ses partenaires, comble ce manque par une collecte mensuelle auprès des commerçants.")
READ_ME_OBJECTIF <- "Informer la programmation humanitaire basée sur les transferts monétaires au Mali, coordonnée par le Cash Working Group, en assurant un suivi régulier des prix, de la disponibilité des biens et du fonctionnement des marchés."
READ_ME_OBJECTIFS_SPEC <- paste0("- ", c(
  "Suivre le niveau et l'évolution des prix des principaux biens alimentaires, non alimentaires et énergétiques, et le coût du panier alimentaire du MEB.",
  "Mesurer la fonctionnalité des marchés (accessibilité, disponibilité, abordabilité, résilience, infrastructures) avec le score de fonctionnalité des marchés (SFM).",
  "Comprendre la capacité des marchés à répondre à une hausse de la demande : stocks, réapprovisionnement, chaînes d'approvisionnement, transport.",
  "Comprendre l'accès des commerçants et de leurs clients au cash, aux services financiers et au crédit."), collapse = "\n")
READ_ME_QUESTIONS <- paste0("- ", c(
  "Quel est le prix médian des articles suivis et le coût du MEB alimentaire, par cercle et par région, et comment évoluent-ils d'un mois à l'autre ?",
  "Quelle est la disponibilité des articles suivis et quelles sont les causes des ruptures ?",
  "Quel est le niveau de fonctionnalité des marchés évalués et quelles dimensions sont les plus contraintes ?",
  "Comment évoluent la demande, les prix, les fournisseurs et les conditions de transport, et quels facteurs l'expliquent ?",
  "Quel est l'accès des commerçants et de leurs clients au cash, aux services financiers et au crédit ?"), collapse = "\n")
READ_ME_METHODE_COLLECTE <- paste(
  "Entretiens structurés avec des informateurs clés : les commerçants au détail (et non les grossistes), pour mesurer les prix payés par les consommateurs.",
  "Échantillonnage raisonné : le marché principal du chef-lieu de chaque cercle évalué ; dans chaque marché, les commerçants vendant le plus grand nombre d'articles suivis sont priorisés, un seul commerce par commerçant.",
  "Pour chaque article, le prix de la qualité la moins chère disponible est relevé (celle qu'achèterait un ménage vulnérable), avec un objectif d'au moins 4 prix par article et par marché auprès de commerçants différents.",
  "Prix ramenés à une unité standard (kilogramme, litre ou unité) ; les unités locales (tas, mesure) sont pesées ou converties.",
  "Collecte mensuelle, du 1er au 15 du mois, sur KoboCollect. Le questionnaire couvre le commerçant, les prix, stocks et délais de réapprovisionnement par article, la disponibilité au marché, la fonctionnalité du marché (SFM) et des questions sur la demande, le transport et les fournisseurs.")
READ_ME_METHODE_NETTOYAGE <- paste(
  "Suivi quotidien pendant la collecte (entretiens reçus par partenaire et par cercle, prix manquants, qualité par enquêteur), puis nettoyage selon les normes minimales d'IMPACT (feuille CHECKLIST_Data_Cleaning).",
  "Contrôles logiques et valeurs suspectes vérifiés avec les équipes de terrain ; prix inhabituels comparés à la médiane du cercle ; réponses « autre » recodées ; entretiens sans consentement ou en double supprimés ; prix recalculés à l'unité standard après chaque correction.",
  "Chaque modification est dans cleaning_log, chaque suppression dans deletion_log. Les données personnelles (coordonnées GPS, appareil, nom du commerce, identifiant de l'enquêteur) sont retirées.")
READ_ME_LIMITES <- paste(
  "Échantillonnage raisonné : les résultats ne sont pas statistiquement représentatifs et sont indicatifs à l'échelle du marché et du cercle.",
  "Quand moins de 4 prix ont pu être relevés pour un article dans un marché, la médiane est calculée avec les prix disponibles et signalée comme telle.",
  "Le contexte sécuritaire, les blocus et la crise du carburant peuvent empêcher la collecte dans certains marchés et rendre les prix très volatils : les données peuvent devenir rapidement obsolètes.")
# libelles des lignes de taux (relus par l'analyse : read_xrates_from_readme() dans scripts/fonctions_analyse.R)
READ_ME_LIB_TAUX <- c(eur = "Taux de change EUR/XOF (XOF pour 1 EUR)", usd = "Taux de change USD/XOF (XOF pour 1 USD)")
READ_ME_LIB_CONTACTS <- "Contacts (Nom - poste - adresse e-mail)"
# lignes d'introduction du READ_ME (libelle, texte), dans l'ordre ; methode_analyse : ajoutee par l'analyse seulement.
# periode, couverture, nombre, taux, partenaires et contacts : valeurs du cycle (texte deja mis en forme accepte).
readme_sections_nettoyage <- function(collection_start, collection_end, admin1_covered, admin2_covered, partners_covered,
                                      final_survey_count, eur_xrate, usd_xrate, methode_analyse = NULL,
                                      periode = NULL, couverture = NULL, partenaires = NULL, contacts = NULL) {
  s <- list(
    c("Contexte", READ_ME_CONTEXTE),
    c("Objectif général", READ_ME_OBJECTIF),
    c("Objectifs spécifiques", READ_ME_OBJECTIFS_SPEC),
    c("Questions de recherche", READ_ME_QUESTIONS),
    c("Méthodologie de collecte", READ_ME_METHODE_COLLECTE),
    c("Nettoyage des données", READ_ME_METHODE_NETTOYAGE),
    if (!is.null(methode_analyse)) c("Méthodologie d'analyse", methode_analyse),
    c("Limites", READ_ME_LIMITES),
    c("Période de collecte", if (!is.null(periode)) periode else paste0(collection_start, " au ", collection_end)),
    c("Couverture géographique", if (!is.null(couverture)) couverture else paste0(
      "Régions couvertes : ", paste(sort(unique(admin1_covered)), collapse = ", "),
      " | Cercles couverts : ", paste(sort(unique(admin2_covered)), collapse = ", "))),
    c("Nombre final d'enquêtes", as.character(final_survey_count)),
    c(READ_ME_LIB_TAUX[["eur"]], as.character(eur_xrate)),
    c(READ_ME_LIB_TAUX[["usd"]], as.character(usd_xrate)),
    c("Partenaires participants", if (!is.null(partenaires)) partenaires else paste0(
      "Coordonné par REACH avec le Cash Working Group (CWG) ; collecte de terrain assurée ce cycle par : ",
      paste(sort(unique(partners_covered)), collapse = ", "), ".")),
    c(READ_ME_LIB_CONTACTS, if (!is.null(contacts)) contacts else "Équipe REACH Mali (à compléter)")
  )
  Filter(Negate(is.null), s)
}

#-------------------------------------------------------------------------------
# niveaux administratifs (outil Kobo : admin1 = region, admin2 = cercle, admin3 = commune)
#-------------------------------------------------------------------------------
NIVEAU_ADMIN1 <- "Région"; NIVEAU_ADMIN2 <- "Cercle"; NIVEAU_ADMIN3 <- "Commune"
NIVEAU_ADMIN1_PL <- "Régions"; NIVEAU_ADMIN2_PL <- "Cercles"; NIVEAU_ADMIN3_PL <- "Communes"
# le marche evalue = le marche principal du chef-lieu de chaque cercle (TdR 2026) : unite de marche = admin2
MARKET_LEVEL <- "admin2"
# Bamako : ML00 / ML0000 dans l'outil, ML20 / ML2001 dans les limites OCHA (COD-AB) et la base HQ
PCODE_RECODE_OCHA <- c(ML00 = "ML20", ML0000 = "ML2001")

#-------------------------------------------------------------------------------
# outil Kobo : noms et codes propres au Mali
#-------------------------------------------------------------------------------
ORG_LIST_NAME <- "r_organisation_nom"    # liste des partenaires (RCA : "ong")
CONSENT_NO <- "non"
IDNK_CODE <- "nsp"                       # « ne sait pas » dans les listes de choix (RCA : "ne_sait_pas")
NSP_NUMERIQUE <- -999                    # « ne sait pas » saisi dans les questions numeriques (prix, jours)
SENTINEL_VALUES <- c(99, 999, 88, 888, -888)   # valeurs suspectes signalees pour verification (-999 est traite a part)
PRICE_INPUT_SUFFIX <- "_price_input_item"      # prix saisi (RCA : "_price_unit_item")
ITEM_HELPER_PREFIX <- "MLI_"                    # variables d'aide par article : MLI_<article>_...
# colonnes retirees des donnees finales (DPI) en plus des notes et des points GPS
PII_COLS <- c("audit", "audit_URL", "deviceid", "device_id", "enum_id", "MLI_enumerator_id_so",
              "shop_name", "organisation_name_label",
              "_submitted_by", "_notes", "_tags")   # colonnes systeme Kobo : compte utilisateur, notes libres
# colonnes d'information ajoutees aux lignes du classeur "A verifier"
INFO_COLS_MLI <- c("date", "submission_date", "admin1_code", "admin1_label", "admin2_code", "admin2_label",
                   "admin3_code", "admin3_label", "marketplace", "enum_id", "shop_name", "organisation_name_label")

#-------------------------------------------------------------------------------
# seuils
#-------------------------------------------------------------------------------
# valeurs par defaut ; celles de la feuille « parametres » de ressources/MLI_parametres_meb.xlsx priment (analyse)
OBJECTIF_PRIX_MARCHE <- 4      # TdR 2026 : 4 prix recherches par article et par marche (objectif de collecte, suivi quotidien)
MIN_PRIX_MARCHE <- 3           # analyse (regle de la RCA) : article « mesure localement » dans un cercle a partir de 3 prix
MIN_ARTICLES_LOCAUX_MEB <- 9   # MEB d'un cercle calcule si au moins 9 des 13 articles du panier sont mesures localement (RCA : 6 sur 9)
MAX_ARTICLES_PRUDENCE_MEB <- 10   # 9 ou 10 articles mesures localement : « a interpreter avec prudence »
SEUIL_PART_PRIX_EMPRUNTES <- 0.25   # MEB : « a interpreter avec prudence » si plus de 25 % de la valeur vient de prix de secours

#-------------------------------------------------------------------------------
# fichiers produits
#-------------------------------------------------------------------------------
PREFIXE_SUIVI <- "MLI_ICSM_"                         # suivi quotidien et classeur "a verifier"
PREFIXE_DATASET <- "REACH_MLI_Dataset_ICSM_"         # classeur final nettoye
PREFIXE_ANALYSE <- "REACH_MLI_Analyse_ICSM_"         # classeur d'analyse
PREFIXE_SYNTHESE <- "REACH_MLI_Synthese_ICSM_"       # page de synthese mensuelle (HTML), produite avec l'analyse
FICHIER_METHODOLOGIE <- "Methodologie_ICSM_Mali_2026.html"
FICHIER_PARAMETRES_MEB <- "ressources/MLI_parametres_meb.xlsx"

# MOIS_FR (sans accents) : noms de fichiers et cles internes. MOIS_FR_AFFICHE : texte des classeurs
# (cellules, en-tetes, READ_ME) - « Décembre 2026 » plutot que « Decembre 2026 ».
MOIS_FR <- c("Janvier", "Fevrier", "Mars", "Avril", "Mai", "Juin",
             "Juillet", "Aout", "Septembre", "Octobre", "Novembre", "Decembre")
MOIS_FR_AFFICHE <- c("Janvier", "Février", "Mars", "Avril", "Mai", "Juin",
                     "Juillet", "Août", "Septembre", "Octobre", "Novembre", "Décembre")
mois_affiche <- function(m) {
  i <- match(m, MOIS_FR)
  ifelse(is.na(i), m, MOIS_FR_AFFICHE[i])
}

#-------------------------------------------------------------------------------
# duree estimee de chaque etape (minuteur de l'app)
#-------------------------------------------------------------------------------
# duree (secondes) = fixe + par_1000 x (nombre d'entretiens / 1 000), puis x FACTEUR_DUREE_SERVEUR.
# Mesuree le 03/12/2026 sur un ordinateur portable (R 4.5.3) avec tests/test_pipeline_mli.R sur 1 000 et
# 3 000 entretiens simules. Le minuteur de l'app affiche cette estimation et le temps ecoule ; si, une fois
# l'app deployee, les durees reelles s'ecartent nettement de l'estimation, ajustez FACTEUR_DUREE_SERVEUR
# (ex. 1.5 si le serveur est 1,5 fois plus lent) plutot que les durees ci-dessous.
DUREE_ETAPES <- list(
  suivi      = c(fixe = 15,  par_1000 = 2),     # 17 s pour 1 000 entretiens, 21 s pour 3 000
  pour_suivi = c(fixe = 84,  par_1000 = 8.5),   # 92 s / 109 s
  finale     = c(fixe = 119, par_1000 = 19.5),  # 138 s / 177 s
  analyse    = c(fixe = 250, par_1000 = 60)     # 04/12/2026, analyse descriptive par cercle, 951 entretiens nettoyes, 6 processus :
)                                               # 151-164 s ordinateur peu charge, 443-457 s charge (par region : 166-323 s).
                                                # Cout surtout fixe (~210 questions x ensemble + 40 cercles)
DUREE_MOIS_PRECEDENT <- 0   # secondes ajoutees a l'analyse avec le classeur du mois precedent (mesure : aucune)
FACTEUR_DUREE_SERVEUR <- 1

# analyse descriptive (feuille « Analyse ») : nombre de processus R qui se partagent les questions. 0 = automatique
# (coeurs physiques - 1, au plus 6) ; 1 = un seul processus (sans parallelisme). Memes calculs et memes resultats dans
# tous les cas ; si les processus ne peuvent pas etre lances (serveur qui l'interdit), l'analyse repasse a 1 processus.
PROCESSUS_ANALYSE <- 0

# suivi quotidien, feuille « Enqueteurs » (scripts/suivi_qualite.R) : seuils des points a verifier par enqueteur
SEUILS_ENQUETEUR <- list(
  min_entretiens = 5,             # les parts (refus, -999, « autre », entretiens courts) ne sont jugees qu'a partir de 5 entretiens
  duree_courte_min = 15,          # entretien « tres court » : moins de 15 minutes
  duree_longue_min = 120,         # entretien « long » : plus de 2 heures (information)
  part_entretiens_courts = 0.20,  # rouge : au moins 20 % d'entretiens tres courts
  part_prix_hors_bornes = 0.05,   # rouge : au moins 5 % des prix hors des bornes plausibles de l'article
  part_nsp = 0.10,                # orange : au moins 10 % des reponses numeriques a -999 (« ne sait pas »)
  autres_par_entretien = 1,       # orange : en moyenne au moins 1 reponse « autre » par entretien
  entretiens_par_jour = 12,       # orange : plus de 12 entretiens par jour de collecte
  part_sans_consentement = 0.20   # orange : au moins 20 % de refus
)

#-------------------------------------------------------------------------------
# garde-fous (test d'utilisation abusive du 03/12/2026 : 85 scenarios, 41 donnaient un resultat faux sans
# alerte ou un plantage - voir docs/TECHNICAL_REFERENCE.md, section 7 « Guardrails »)
#-------------------------------------------------------------------------------
TAUX_EUR_PARITE <- 655.957           # parite fixe du franc CFA
TOLERANCE_EUR <- 0.5
TAUX_USD_LIMITES <- c(400, 900)      # hors de cette plage : blocage (faute de frappe, taux inverse, EUR/USD intervertis)
TAUX_USD_PLAUSIBLE <- c(520, 700)    # hors de cette plage : avertissement
FACTEUR_PRIX_IMPOSSIBLE <- 10        # Finale : prix <= 0, > 10 x borne max ou < borne min / 10 -> blocage
PART_MAX_HORS_MOIS <- 0.05           # nettoyage : plus de 5 % des enquetes hors du mois du cycle -> blocage
JOURS_FUTUR_MAX <- 31                # date a plus de 31 jours dans le futur (horloge du telephone fausse)
FACTEUR_ECART_MEB <- 3               # analyse : cout > 3 x ou < 1/3 de la mediane des cercles -> avertissement
PREFIXE_PCODE <- "ML"                # codes admin du Mali ; un autre prefixe = donnees d'un autre pays

# arret_garde_fou() : arrete le traitement avec un message en trois parties (titre || probleme || que faire),
# affiche tel quel par l'app (diagnose_error() dans app.R). avertir() : le traitement continue ; la ligne
# « ATTENTION : ... » du journal est reprise dans l'encadre « Succes » de l'app (et dans le READ_ME du
# classeur quand le script l'y ecrit, voir GARDE_FOU$avertissements).
GARDE_FOU <- new.env()
GARDE_FOU$avertissements <- character(0)
arret_garde_fou <- function(titre, message, action) {
  stop(paste0("GARDE-FOU || ", titre, " || ", message, " || ", action), call. = FALSE)
}
avertir <- function(...) {
  msg <- paste0(...)
  GARDE_FOU$avertissements <- c(GARDE_FOU$avertissements, msg)
  cat("ATTENTION : ", msg, "\n", sep = "")
  invisible(msg)
}
fmt_nombre <- function(x) format(x, decimal.mark = ",", big.mark = " ", scientific = FALSE, trim = TRUE)

# les 40 cercles evalues (feuille « cercles_evalues » du fichier de parametres, liste du CWG de novembre 2026) ;
# NULL si la feuille est absente (ancien fichier de parametres) : aucun controle n'est alors fait
lire_cercles_evalues <- function(path = FICHIER_PARAMETRES_MEB) {
  tryCatch({
    if (!"cercles_evalues" %in% readxl::excel_sheets(path)) return(NULL)
    x <- as.data.frame(readxl::read_excel(path, sheet = "cercles_evalues", col_types = "text"), stringsAsFactors = FALSE)
    x[!is.na(x$admin2) & nzchar(x$admin2), , drop = FALSE]
  }, error = function(e) NULL)
}
# avertissement : cercle evalue sans aucun entretien (couverture), ou cercle des donnees hors de la liste
controler_cercles_attendus <- function(codes_presents, etape = "") {
  ce <- lire_cercles_evalues()
  if (is.null(ce) || !nrow(ce)) return(invisible(NULL))
  codes_presents <- unique(na.omit(codes_presents))
  manq <- ce[!ce$admin2 %in% codes_presents, , drop = FALSE]
  if (nrow(manq)) avertir(nrow(manq), " cercle(s) évalué(s) sans aucun entretien", if (nzchar(etape)) paste0(" ", etape) else "", " : ",
                          paste0(manq$cercle, " (", manq$region, ")", collapse = ", "),
                          ". Vérifiez la collecte, ou la liste « cercles_evalues » du fichier de paramètres si la couverture a changé.")
  hors <- setdiff(codes_presents, ce$admin2)
  if (length(hors)) avertir(length(hors), " cercle(s) des données absent(s) de la liste des cercles évalués (", paste(hors, collapse = ", "),
                            ") : vérifiez le code du cercle dans ces enquêtes, ou complétez la liste « cercles_evalues ».")
  invisible(manq)
}

# taux de change saisis a la Finale : list(bloque = message ou NULL, avert = message ou NULL)
controler_taux <- function(eur, usd) {
  eur <- suppressWarnings(as.numeric(eur)); usd <- suppressWarnings(as.numeric(usd))
  if (length(eur) != 1 || length(usd) != 1 || is.na(eur) || is.na(usd)) {
    return(list(bloque = "Taux de change manquant ou non numérique.", avert = NULL))
  }
  if (abs(usd - TAUX_EUR_PARITE) <= TOLERANCE_EUR && abs(eur - TAUX_EUR_PARITE) > TOLERANCE_EUR) {
    return(list(bloque = paste0("Les taux EUR et USD semblent inversés (EUR = ", fmt_nombre(eur), ", USD = ", fmt_nombre(usd),
                                "). Le taux EUR est toujours 655,957 (parité fixe) ; le taux USD est d'environ 600."), avert = NULL))
  }
  if (abs(eur - TAUX_EUR_PARITE) > TOLERANCE_EUR) {
    return(list(bloque = paste0("Le taux EUR/XOF doit être 655,957 (parité fixe du franc CFA). Vous avez saisi ", fmt_nombre(eur), "."), avert = NULL))
  }
  if (usd < TAUX_USD_LIMITES[1] || usd > TAUX_USD_LIMITES[2]) {
    return(list(bloque = paste0("Le taux USD/XOF saisi (", fmt_nombre(usd), ") n'est pas plausible : il faut environ ",
                                TAUX_USD_PLAUSIBLE[1], " à ", TAUX_USD_PLAUSIBLE[2], " XOF pour 1 USD."), avert = NULL))
  }
  avert <- if (usd < TAUX_USD_PLAUSIBLE[1] || usd > TAUX_USD_PLAUSIBLE[2]) {
    paste0("Le taux USD/XOF (", fmt_nombre(usd), ") sort de la fourchette habituelle (", TAUX_USD_PLAUSIBLE[1], " à ",
           TAUX_USD_PLAUSIBLE[2], " XOF pour 1 USD) : vérifiez le cours BCEAO de la période de collecte.")
  } else NULL
  list(bloque = NULL, avert = avert)
}

# "2026-12" -> "Décembre 2026"
libelle_mois <- function(ym) paste(MOIS_FR_AFFICHE[as.integer(substr(ym, 6, 7))], substr(ym, 1, 4))

# dates des enquetes : colonne vide, dates dans le futur ou trop anciennes, plusieurs mois melanges.
# bloquer = TRUE (nettoyage) : arret ; FALSE (suivi, analyse) : avertissement. Une colonne date vide bloque toujours.
controler_periode <- function(dates, uuids = NULL, bloquer = TRUE, aujourd_hui = Sys.Date()) {
  d <- suppressWarnings(as.Date(dates))
  if (length(d) == 0 || all(is.na(d))) {
    arret_garde_fou("Colonne « date » vide ou absente",
                    "La colonne « date » est vide ou absente : impossible de savoir à quel mois appartiennent les données.",
                    "Utilisez l'export Kobo complet, sans le modifier dans Excel, puis relancez.")
  }
  signaler <- function(titre, msg, action) if (bloquer) arret_garde_fou(titre, msg, action) else avertir(msg)
  hors <- which(!is.na(d) & (d > aujourd_hui + JOURS_FUTUR_MAX | as.integer(format(d, "%Y")) < as.integer(format(aujourd_hui, "%Y")) - 1))
  if (length(hors)) {
    ex <- paste0(format(d[hors[1]]), if (!is.null(uuids)) paste0(", enquête ", uuids[hors[1]]) else "")
    signaler("Dates impossibles",
             paste0(length(hors), " enquête(s) ont une date dans le futur ou trop ancienne (ex. ", ex, ")."),
             "Vérifiez la date des téléphones des enquêteurs et corrigez ces enquêtes dans Kobo, puis exportez à nouveau.")
  }
  tab <- sort(table(format(d[!is.na(d)], "%Y-%m")), decreasing = TRUE)
  if (1 - max(tab) / sum(tab) > PART_MAX_HORS_MOIS) {
    signaler("Enquêtes de plusieurs mois",
             paste0("Le fichier contient des enquêtes de plusieurs mois : ", paste0(as.integer(tab), " en ", libelle_mois(names(tab)), collapse = ", "),
                    if (!bloquer) ". Seul le mois le plus fréquent est utilisé pour nommer le fichier." else "."),
             "Exportez depuis Kobo uniquement les enquêtes du mois du cycle, puis relancez.")
  }
  invisible(TRUE)
}

#-------------------------------------------------------------------------------
# colonne de libelle de l'outil Kobo
#-------------------------------------------------------------------------------
# Le pipeline lit partout "label::french". L'outil Mali n'a qu'une colonne "label" ; un outil multilingue
# exporte par KoboToolbox a "label::French (fr)" (ou "label::Français (fr)"). Ajoute "label::french" (copie)
# a partir de la premiere colonne trouvee, dans cet ordre : label::fr..., label, toute colonne label...
# Noms de colonnes deja en minuscules (rename_with(tolower) chez l'appelant).
ajouter_colonne_libelle_fr <- function(df) {
  n <- names(df)
  if ("label::french" %in% n) return(df)
  src <- grep("^label::fr", n, value = TRUE)[1]
  if (is.na(src) && "label" %in% n) src <- "label"
  if (is.na(src)) src <- grep("^label", n, value = TRUE)[1]
  if (!is.na(src)) df[["label::french"]] <- df[[src]]
  df
}
