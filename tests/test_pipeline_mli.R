################################################################################
# ICSM MALI - TEST DE BOUT EN BOUT DU TABLEAU DE BORD (sans interface)
################################################################################
# Lance les 4 modes du tableau de bord exactement comme app.R (run_pipeline() / run_analyse_pipeline() :
# dossier temporaire, variables d'environnement, execution en processus) sur les fichiers de sample_input/,
# copie les classeurs produits dans sample_output/ et verifie les resultats attendus.
# Utilisation, depuis le dossier du tableau de bord :
#   Rscript tests/test_pipeline_mli.R [etapes]     etapes = suivi,pour_suivi,finale,analyse (defaut : toutes)
################################################################################
args <- commandArgs(TRUE)
etapes <- if (length(args) >= 1) strsplit(args[1], ",")[[1]] else c("suivi", "pour_suivi", "finale", "analyse")
suppressMessages(source("app.R", local = TRUE))   # definit run_pipeline(), run_analyse_pipeline(), constantes
suppressMessages({ library(readxl) })

RAW <- normalizePath("sample_input/ICSM_2026_entretiens_simules_v11.xlsx")
KOBO <- normalizePath(list.files("sample_input", pattern = "outil.*\\.xlsx$|DAP_et_outil.*\\.xlsx$", full.names = TRUE)[1])
MANIFESTE <- normalizePath("tests/erreurs_plantees.csv")   # erreurs plantees dans RAW (tests/creer_echantillon_1000.R)
OUT <- normalizePath(Sys.getenv("MLI_TEST_OUT", "sample_output"), mustWork = FALSE); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)   # MLI_TEST_OUT : autre dossier de sortie
cat("donnees :", basename(RAW), "| outil :", basename(KOBO), "\n")

ECHECS <- character(0)
verifier <- function(cond, msg) { cat(if (isTRUE(cond)) "  [OK]   " else "  [ECHEC]", msg, "\n"); if (!isTRUE(cond)) ECHECS <<- c(ECHECS, msg) }
lancer <- function(lbl, expr) {
  cat("\n==== ", lbl, " ====\n", sep = ""); t0 <- Sys.time()
  r <- expr
  cat("  duree :", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s | ok :", r$ok, "\n")
  if (!isTRUE(r$ok)) { cat(tail(strsplit(r$log, "\n")[[1]], 40), sep = "\n"); stop("echec de l'etape ", lbl, " : ", r$error_message) }
  dest <- file.path(OUT, basename(r$file)); file.copy(r$file, dest, overwrite = TRUE); cat("  sortie :", dest, "\n")
  if (!is.null(r$synthese)) { ds <- file.path(OUT, basename(r$synthese)); file.copy(r$synthese, ds, overwrite = TRUE); attr(r, "synthese") <- ds; cat("  synthese :", ds, "\n") }
  attr(r, "dest") <- dest; r
}

if ("suivi" %in% etapes) {
  r <- lancer("suivi quotidien", run_pipeline("suivi", RAW, KOBO))
  np <- read_excel(attr(r, "dest"), sheet = "Nombre_Prix", skip = 1)
  verifier(any(grepl("CERCLES", np[[1]])) && any(grepl("^R.GIONS", np[[1]])), "Nombre_Prix : bannieres CERCLES / REGIONS")
  verifier(which(grepl("^CERCLES", np[[1]])) < which(grepl("^COMMUNES", np[[1]])), "Nombre_Prix : cercles avant communes")
  sem <- np$semolina_price_item[!is.na(np$niveau_admin) & np$niveau_admin == "cercle" & !np$region %in% "Kidal"]
  verifier(length(sem) > 0 && all(sem == "n.c."), "Nombre_Prix : semoule « n.c. » hors de la region de Kidal")
  mp <- suppressWarnings(as.numeric(unlist(read_excel(attr(r, "dest"), sheet = "Prix_Median", skip = 1)[, grep("_price_item$", names(read_excel(attr(r, "dest"), sheet = "Prix_Median", skip = 1)))])))
  verifier(!any(mp < 0, na.rm = TRUE), "Prix_Median : aucun prix negatif (-999 exclu)")
  shs <- excel_sheets(attr(r, "dest"))
  mq <- read_excel(attr(r, "dest"), sheet = "Manques_a_combler", skip = 1)
  etat <- function(c) mq$`État`[mq$Cercle == c]; detail <- function(c) mq$`Détail (prix relevés / objectif)`[mq$Cercle == c]
  verifier(shs[1] == "Manques_a_combler" && nrow(mq) == 40, paste0("Manques_a_combler : premiere feuille, ", nrow(mq), " cercles evalues"))
  verifier(identical(etat("Fangasso"), "MEB non calculable") && identical(etat("Markala"), "MEB à interpréter avec prudence") &&
           isTRUE(grepl("Tomates 2/4", detail("Kayes"))) && isTRUE(grepl("Semoule 2/4", detail("Tessalit"))),
           "Manques_a_combler : manques plantes retrouves (Fangasso non calculable, Markala prudence, Kayes tomates 2/4, Tessalit semoule 2/4)")
  en <- read_excel(attr(r, "dest"), sheet = "Enqueteurs", skip = 1)
  verifier("Enqueteurs" %in% shs && nrow(en) > 0 && !anyDuplicated(en$`Enquêteur`), paste0("Enqueteurs : ", nrow(en), " enqueteurs, ", sum(!is.na(en$`Points à vérifier`)), " avec des points a verifier"))
}

if ("pour_suivi" %in% etapes) {
  r <- lancer("nettoyage - pour suivi", run_pipeline("pour_suivi", RAW, KOBO))
  sh <- excel_sheets(attr(r, "dest"))
  verifier(all(c("1_Lisez_moi", "3_A_verifier", "4_Verification_prix", "5_Reponses_autres") %in% sh), "classeur a verifier : onglets attendus")
  vp <- read_excel(attr(r, "dest"), sheet = "4_Verification_prix", col_types = "text")
  ra <- read_excel(attr(r, "dest"), sheet = "5_Reponses_autres", col_types = "text")
  cat("  lignes Verification_prix :", nrow(vp), "| reponses autre :", nrow(ra), "\n")
  verifier(nrow(vp) > 0, paste0("4_Verification_prix : prix signales (", length(unique(vp$`Identifiant enquete (ne pas modifier)`)), " entretiens)"))
  rep_autre <- ra$`Reponse "autre" actuelle (ne pas modifier)`
  verifier(nrow(ra) > 0 && !any(rep_autre %in% c("Réponse simulée", "RAS", "Rien à signaler", "Pas de problème")),
           paste0("5_Reponses_autres : ", nrow(ra), " reponses a classer, aucune reponse vide de sens (RAS... videes automatiquement)"))
  # corrections suggerees (colonne grise, a verifier par l'equipe) sur les erreurs plantees
  man <- read.csv(MANIFESTE, encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = "")
  sugg <- function(d, id) { m <- man[man$id == id, ]; d$`Correction suggeree (a verifier)`[d$`Identifiant enquete (ne pas modifier)` == m$uuid & d$`Variable (ne pas modifier)` %in% m$variable][1] }
  s_p1 <- sugg(vp, "P1"); s_p3 <- sugg(vp, "P3"); s_p4 <- sugg(vp, "P4"); s_p5 <- sugg(vp, "P5")
  verifier(isTRUE(grepl(paste0("/ 10 = ", man$valeur_origine[man$id == "P1"]), s_p1)) && isTRUE(grepl(paste0("x 10 = ", man$valeur_origine[man$id == "P3"]), s_p3)) &&
           isTRUE(grepl(paste0("x 10 = ", man$valeur_origine[man$id == "P4"]), s_p4)) && isTRUE(grepl("^Pas de correction evidente", s_p5)),
           paste0("corrections suggerees : P1 « ", s_p1, " » ; P3 « ", s_p3, " » ; P4 « ", s_p4, " » ; P5 « ", substr(s_p5, 1, 60), "... »"))
  av <- read_excel(attr(r, "dest"), sheet = "3_A_verifier", col_types = "text")
  verifier(isTRUE(grepl("ne sait pas", sugg(av, "S1"))) && all(grepl("^Pas de consentement", av$`Correction suggeree (a verifier)`[av$`Variable (ne pas modifier)` %in% "consent"])),
           "corrections suggerees dans 3_A_verifier : 999 -> « ne sait pas », refus -> suppression")
  PASSE1 <- attr(r, "dest")
}

if ("finale" %in% etapes) {
  if (!exists("PASSE1")) PASSE1 <- tail(sort(list.files(OUT, pattern = "suivi_a_verifier.*\\.xlsx$", full.names = TRUE)), 1)
  rempli <- file.path(tempdir(), "classeur_suivi_a_verifier_rempli.xlsx")
  system2(file.path(R.home("bin"), "Rscript"), c("tests/simuler_classeur_rempli.R", shQuote(PASSE1), shQuote(rempli), shQuote(MANIFESTE), shQuote(KOBO)))
  attendu <- readRDS(paste0(rempli, ".attendu.rds"))
  det <- attendu$detection[attendu$detection$id != "D1o", ]   # l'original d'un quasi-doublon peut ne pas etre signale
  verifier(all(det$trouve), paste0("erreurs plantees signalees dans le classeur a verifier : ", sum(det$trouve), "/", nrow(det),
                                   if (any(!det$trouve)) paste0(" (manquent : ", paste(det$id[!det$trouve], det$variable[!det$trouve], collapse = ", "), ")") else ""))
  r <- lancer("nettoyage - finale", run_pipeline("finale", RAW, KOBO, filled_path = rempli,
                                                 eur_xrate = DEFAULT_EUR_XRATE, usd_xrate = DEFAULT_USD_XRATE))
  FINALE <- attr(r, "dest")
  cd <- read_excel(FINALE, sheet = "clean_data", skip = 1, col_types = "text")
  pv <- grep("_price_item$", names(cd), value = TRUE)
  eur <- paste0(sub("_price_item$", "", pv), "_price_eur_xrate_official"); usd <- paste0(sub("_price_item$", "", pv), "_price_usd_xrate_official")
  verifier(length(pv) == 28 && all(eur %in% names(cd)) && all(usd %in% names(cd)), paste0("clean_data : 28 prix + 56 colonnes EUR/USD (", sum(eur %in% names(cd)) + sum(usd %in% names(cd)), ")"))
  verifier(all(match(eur, names(cd)) == match(pv, names(cd)) + 1) && all(match(usd, names(cd)) == match(pv, names(cd)) + 2), "colonnes EUR/USD placees juste apres <article>_price_item")
  num <- function(x) suppressWarnings(as.numeric(x))
  ok_eur <- all(vapply(seq_along(pv), function(i) isTRUE(all.equal(num(cd[[eur[i]]]), round(num(cd[[pv[i]]]) / as.numeric(DEFAULT_EUR_XRATE), 2))), logical(1)))
  ok_usd <- all(vapply(seq_along(pv), function(i) isTRUE(all.equal(num(cd[[usd[i]]]), round(num(cd[[pv[i]]]) / as.numeric(DEFAULT_USD_XRATE), 2))), logical(1)))
  verifier(ok_eur, paste0("prix EUR = round(prix / ", DEFAULT_EUR_XRATE, ", 2)")); verifier(ok_usd, paste0("prix USD = round(prix / ", DEFAULT_USD_XRATE, ", 2)"))
  verifier(!any(unlist(lapply(cd[c(pv, grep("_price_input_item$|_days_item$", names(cd), value = TRUE))], function(x) num(x) == -999)), na.rm = TRUE), "aucun -999 restant (prix, jours)")
  verifier(all(cd$consent %in% "oui"), "entretiens sans consentement supprimes")
  # chaque decision du classeur rempli (erreurs plantees + journaux manuels) se retrouve dans clean_data
  col_cd <- function(v) if (v %in% names(cd)) v else gsub("/", ".", v, fixed = TRUE)
  ens <- function(z) sort(strsplit(trimws(z), " +")[[1]])
  res_v <- vapply(seq_len(nrow(attendu$verifs)), function(i) {
    a <- attendu$verifs[i, ]; ligne <- cd[cd$uuid == a$uuid, ]
    if (a$variable == "_ENQUETE_") return(if (a$valeur == "<SUPPRIMEE>") nrow(ligne) == 0 else nrow(ligne) == 1)
    if (nrow(ligne) != 1 || !col_cd(a$variable) %in% names(cd)) return(FALSE)
    v <- ligne[[col_cd(a$variable)]][1]
    if (a$valeur == "<VIDE>") return(is.na(v) || v == "")
    if (!is.na(num(a$valeur))) return(isTRUE(abs(num(v) - num(a$valeur)) < 1e-6))
    identical(ens(v), ens(a$valeur))
  }, logical(1))
  for (id in unique(attendu$verifs$id)) {
    k <- attendu$verifs$id == id
    verifier(all(res_v[k]), paste0("decision ", id, " appliquee : ", paste(attendu$verifs$variable[k], attendu$verifs$valeur[k], sep = " = ", collapse = " ; ")))
  }
  verifier(!any(attendu$supprimes %in% cd$uuid), paste0("entretiens supprimes absents de clean_data (", length(attendu$supprimes), ")"))
  dl <- read_excel(FINALE, sheet = "deletion_log", col_types = "text")
  ok_r <- vapply(seq_len(nrow(attendu$raisons)), function(i) any(apply(dl[dl$uuid %in% attendu$raisons$uuid[i], , drop = FALSE], 1, function(r) any(grepl(attendu$raisons$raison[i], r, fixed = TRUE)))), logical(1))
  verifier(all(ok_r), paste0("deletion_log : raison de chaque suppression manuelle (", sum(ok_r), "/", length(ok_r), ")"))
  cl <- read_excel(FINALE, sheet = "cleaning_log", col_types = "text")
  jv <- attendu$verifs[grepl("^[JP]", attendu$verifs$id) & attendu$verifs$variable != "_ENQUETE_", ]
  ok_j <- vapply(seq_len(nrow(jv)), function(i) any(cl$uuid == jv$uuid[i] & cl$variable == jv$variable[i]) || jv$id[i] == "P5", logical(1))
  verifier(all(ok_j), paste0("cleaning_log : corrections et recalculs journalises (", sum(ok_j), "/", length(ok_j), ")"))
  # reponses « autre » : choix existant coche, « autre » decoche, texte vide ; texte reecrit ; reponse supprimee
  au <- attendu$autres
  ok_a <- vapply(seq_len(nrow(au)), function(i) {
    a <- au[i, ]; ligne <- cd[cd$uuid == a$uuid, ]; if (nrow(ligne) != 1) return(TRUE)   # entretien supprime entre-temps
    txt <- ligne[[a$texte]][1]; refv <- ligne[[a$ref]][1]
    if (a$action == "reecrire") return(identical(txt, a$code))
    if (!(is.na(txt) || txt == "")) return(FALSE)
    if (a$action == "supprimer") return(!("autre" %in% ens(coalesce(refv, ""))))
    if (a$type == "select_one") return(identical(refv, a$code))
    ch <- function(o) num(ligne[[col_cd(paste0(a$ref, "/", o))]][1])
    a$code %in% ens(refv) && !("autre" %in% ens(refv)) && isTRUE(ch(a$code) == 1) && isTRUE(ch("autre") == 0)
  }, logical(1))
  verifier(nrow(au) > 0 && all(ok_a), paste0("reponses autre appliquees (", paste(names(table(au$action)), table(au$action), collapse = ", "), ") : ", sum(ok_a), "/", nrow(au)))
  rm_ <- read_excel(FINALE, sheet = "READ_ME", col_names = FALSE, col_types = "text")
  verifier(any(grepl("EUR/XOF", rm_[[1]])) && any(grepl("USD/XOF", rm_[[1]])), "READ_ME : taux EUR/XOF et USD/XOF enregistres")
  verifier(all(c("Contexte", "Objectifs spécifiques", "Questions de recherche", "Méthodologie de collecte", "Limites") %in% rm_[[1]]) &&
           !any(grepl("^Avertissements|^Source des taux", rm_[[1]])), "READ_ME du jeu nettoye : contexte et methodologie (TdR, DAP) ; ni avertissements ni source des taux")
  verifier(!any(grepl("^_gps|device_id|shop_name|MLI_enumerator_id_so", names(cd))), "donnees personnelles retirees (GPS, appareil, boutique, enqueteur)")
}

if ("analyse" %in% etapes) {
  if (!exists("FINALE")) FINALE <- tail(sort(list.files(OUT, pattern = paste0("^", PREFIXE_DATASET, ".*\\.xlsx$"), full.names = TRUE)), 1)
  r <- lancer("analyse mensuelle", run_analyse_pipeline(FINALE))
  AN <- attr(r, "dest"); sh <- excel_sheets(AN)
  attendues <- c("Coût médian du MEB alimentaire", "MEB alimentaire par groupe",
                 "Prix médian par article", "Score de Fonctionnalité", "Analyse", "meb_composition", "meb_analysis", "mfs_analysis")
  verifier(all(attendues %in% sh), paste0("feuilles d'analyse presentes (", sum(attendues %in% sh), "/", length(attendues), ")"))
  retirees <- c("Détail du MEB alimentaire", "prix_cercles", "Evolution du MEB alimentaire", "Evolution des prix")
  verifier(!any(retirees %in% sh), "pas de feuilles Détail du MEB / prix_cercles ; pas d'Evolution (MEB, prix) sans mois precedent")
  rm_an <- read_excel(AN, sheet = "READ_ME", col_names = FALSE, col_types = "text")
  verifier(all(c("Contexte", "Objectif général", "Objectifs spécifiques", "Questions de recherche", "Méthodologie de collecte", "Nettoyage des données",
                 "Méthodologie d'analyse", "Limites") %in% rm_an[[1]]) && !any(grepl("^Avertissements|^Source des taux", rm_an[[1]])) &&
           !any(grepl("TdR|RCA|BCEAO|MSNA|fichier de param", unlist(rm_an))),
           "READ_ME de l'analyse : contexte, objectifs, questions, methodologie, limites ; ni avertissements, ni source des taux, ni renvoi exterieur")
  idx <- rm_an[[1]][(which(rm_an[[1]] %in% "Onglets")[1] + 1):nrow(rm_an)]
  verifier(identical(sort(idx[!is.na(idx)]), sort(sh)), "READ_ME : index = toutes les feuilles du classeur")
  an_sh <- read_excel(AN, sheet = "Analyse", n_max = 3)
  verifier(ncol(an_sh) == 3 + 40 && any(names(an_sh) == "Ansongo\n(Gao)") && names(an_sh)[3] == "Total",
           paste0("Analyse : colonne Total + une colonne par cercle (", ncol(an_sh) - 3, "), en-tetes « Cercle (Région) »"))
  meb <- read_excel(AN, sheet = "Coût médian du MEB alimentaire", col_types = "text")
  ce <- meb[meb$Niveau %in% "Cercle", ]; num <- function(x) suppressWarnings(as.numeric(x))
  cout <- num(ce$`Coût par personne (XOF)`); art <- ce[[grep("^Articles avec au moins", names(ce))]]; n_loc <- num(sub("/.*$", "", art))
  verifier(nrow(ce) == 40, "MEB : 40 cercles")
  # regle de la RCA : MEB calcule si au moins 9 des 13 articles ont au moins 3 prix dans le cercle ; prudence a 9-10
  verifier(all(is.na(cout) == (n_loc < 9)), paste0("MEB calcule seulement avec au moins 9/13 articles mesures localement (", sum(!is.na(cout)), " cercles calcules, ",
                                                    sum(is.na(cout)), " donnees insuffisantes : ", paste(ce$Cercle[is.na(cout)], collapse = ", "), ")"))
  verifier(all(grepl("prudence", ce$Note[!is.na(cout) & n_loc <= 10])), "9 ou 10 articles mesures localement : « a interpreter avec prudence »")
  verifier(is.na(cout[ce$Cercle == "Fangasso"]) && grepl("données insuffisantes", ce$Note[ce$Cercle == "Fangasso"]), paste0("Fangasso (manques plantes) : MEB non calcule (", art[ce$Cercle == "Fangasso"], ")"))
  verifier(!is.na(cout[ce$Cercle == "Markala"]) && grepl("prudence", ce$Note[ce$Cercle == "Markala"]), paste0("Markala (3 manques plantes) : MEB calcule, a interpreter avec prudence (", art[ce$Cercle == "Markala"], ")"))
  nat <- meb[meb$Niveau %in% "National", ]
  verifier(isTRUE(abs(num(nat$`Coût par personne (XOF)`) - median(cout, na.rm = TRUE)) < 1e-6), "national = mediane des cercles calcules")
  verifier(all(ce$`Céréale`[ce$`Région` %in% c("Sikasso", "Bougouni")] == "Maïs (variété la moins chère)") && all(ce$Tubercule[ce$`Région` %in% c("Sikasso", "Bougouni")] == "Pommes de terre"), "zone Sikasso : maïs + pommes de terre")
  verifier(all(ce$`Céréale`[ce$`Région` == "Bamako"] == "Riz (variété la moins chère)") && all(ce$`Céréale`[ce$`Région` == "Kayes"] == "Petit mil"), "Bamako : riz ; Kayes : petit mil")
  verifier(!any(meb$Niveau %in% c("Zone du CWG", "Région")) && !any(grepl("ZONES DU CWG|^R.GIONS", unlist(meb))) &&
           nrow(meb[meb$Niveau %in% "National", ]) == 1, "MEB : niveaux cercle et national seulement (ni region, ni zone du CWG)")
  regles <- read_excel(AN, sheet = "Coût médian du MEB alimentaire", col_names = FALSE, col_types = "text")[[1]]
  verifier(!any(grepl("RCA|TdR|BCEAO|MSNA|fichier de param|CWG de 2023|CWG en 2023|Détail du MEB|panier minimal", regles)), "MEB : regles de calcul sans renvoi a un document exterieur")
  verifier(isTRUE(all.equal(num(ce$`Coût ménage de 5 (XOF)`), 5 * num(ce$`Coût par personne (XOF)`))), "menage = 5 x par personne")
  verifier(isTRUE(all.equal(num(ce$`Coût par personne (EUR)`), num(ce$`Coût par personne (XOF)`) / as.numeric(DEFAULT_EUR_XRATE))), "MEB en euros au taux du nettoyage")
  kid <- ce[ce$`Région` %in% "Kidal", ]
  verifier(nrow(kid) == 4 && grepl("Semoule", kid$Note[kid$Cercle == "Tessalit"]) && grepl("région", kid$Note[kid$Cercle == "Tessalit"]) &&
           !any(grepl("Semoule", kid$Note[kid$Cercle != "Tessalit"])),
           "Kidal : semoule mesuree dans 3 cercles ; Tessalit (2 prix plantes) prend le prix de la region (colonne Note)")
  comp <- read_excel(AN, sheet = "meb_composition", col_types = "text")
  verifier(!"Source" %in% names(comp), "meb_composition : sans colonne Source")
  verifier(all(abs(num(comp$`Quantité par personne et par mois`[comp$Variable == "beef_meat_price_item"]) - 7.2499) < 0.001) &&
           all(abs(num(comp$`Quantité par personne et par mois`[comp$Variable == "fish_smoked_price_item"]) - 1.8125) < 0.001), "viande 7,25 kg / poisson 1,81 kg partout (60:40)")
  grp <- read_excel(AN, sheet = "MEB alimentaire par groupe", col_types = "text"); gcols <- setdiff(names(grp), c("Niveau", "Région", "Cercle", "Zone du CWG", "Total (XOF par personne)"))
  gc <- grp[grp$Niveau %in% "Cercle", ]; gc <- gc[!is.na(num(gc$`Total (XOF par personne)`)), ]
  verifier(isTRUE(all.equal(rowSums(sapply(gc[gcols], num), na.rm = TRUE), num(gc$`Total (XOF par personne)`))), "somme des groupes = cout total (cercles calcules)")
  verifier(!any(grp$Niveau %in% c("Région", "Zone du CWG")) && sum(grp$Niveau %in% "Cercle") == 40 && sum(grp$Niveau %in% "National") == 1,
           "MEB alimentaire par groupe : 40 cercles + national, pas de lignes Région")
  sfm <- read_excel(AN, sheet = "Score de Fonctionnalité", col_types = "text")
  verifier(sum(!is.na(num(sfm$`Total Score SFM`))) >= 41, paste0("SFM calcule pour les cercles + national (", sum(!is.na(num(sfm$`Total Score SFM`))), " scores)"))
  verifier(!any(grepl("^xl/threadedComments/", utils::unzip(AN, list = TRUE)$Name)), "classeur d'analyse sans fils de discussion (lisible par Excel)")
  wbx <- paste(readLines(unz(AN, "xl/workbook.xml"), warn = FALSE), collapse = "")
  verifier(grepl('activeTab="0"', wbx, fixed = TRUE) && sh[1] == "READ_ME", "classeur d'analyse : s'ouvre sur READ_ME (premier onglet, actif)")
  ma <- read_excel(AN, sheet = "meb_analysis", col_types = "text")
  verifier(all(ma$country == PAYS_ISO3) && all(ma$currency_code == DEVISE) && "ML20" %in% ma$admin1_code && !"ML00" %in% ma$admin1_code, "meb_analysis : MLI, XOF, Bamako recode ML20")
  m2 <- ma[ma$admin_level_aggregation %in% "admin2", ]
  verifier(nrow(m2) == 40 && !anyNA(m2$admin2_code) && !anyNA(m2$admin1_label) && !any(duplicated(m2$admin2_code)), "meb_analysis : 40 cercles, jointure sur les codes")
  fa <- read_excel(AN, sheet = "mfs_analysis", col_types = "text"); f2 <- fa[fa$admin_level_aggregation %in% "admin2", ]
  verifier(nrow(f2) == 40 && !anyNA(f2$admin2_code) && sum(!is.na(f2$mfs_functionality_classification)) == 40, "mfs_analysis : 40 cercles avec code et classification")
  # 2e analyse avec un « mois precedent » fabrique a partir de la 1re : feuilles du MEB et des prix, Mois = Novembre,
  # couts et prix divises par 1,05 -> evolution = +5,0 % partout (un classeur du MEME mois est refuse par les
  # garde-fous). Meme nom de fichier que la 1re : le 1er classeur est mis de cote puis remis.
  SYN <- attr(r, "synthese")
  verifier(!is.null(SYN) && file.exists(SYN), "page de synthese HTML produite avec l'analyse")
  h <- if (!is.null(SYN) && file.exists(SYN)) paste(readLines(SYN, encoding = "UTF-8", warn = FALSE), collapse = " ") else ""
  h <- gsub("[\u00a0\u202f]", " ", h)   # la page ecrit les milliers avec une espace fine insecable
  nat_txt <- formatC(round(num(nat$`Coût par personne (XOF)`)), format = "d", big.mark = " ")
  verifier(grepl(nat_txt, h, fixed = TRUE) && grepl(paste0(sum(!is.na(cout)), "/40"), h, fixed = TRUE) && grepl("<svg", h, fixed = TRUE) &&
           lengths(regmatches(h, gregexpr("<path d='M", h))) >= 40,
           paste0("synthese : MEB national (", nat_txt, " XOF), cercles calcules (", sum(!is.na(cout)), "/40), graphiques et deux cartes (contours des 20 regions)"))
  n_teintes <- sum(vapply(c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e"), function(cl) grepl(paste0("fill='", cl, "'"), h, fixed = TRUE), logical(1)))
  n_points <- lengths(regmatches(h, gregexpr("<circle cx=", h)))
  verifier(grepl("class='leg-int'", h, fixed = TRUE) && n_teintes >= 4 && n_points >= 80 && grepl("du MEB par cercle</h2>", h, fixed = TRUE) &&
           !grepl("par zone du CWG</h2>|par région</h2>", h),
           paste0("synthese : MEB par cercle sur une echelle d'intensite (", n_teintes, " teintes de bleu, legende graduee) ; ", n_points, " points (40 cercles x 2 cartes) ; ni zone ni region"))
  sfm_nat_txt <- paste0(round(100 * num(sfm$`Total Score SFM`[sfm$`Région` %in% LIBELLE_ENSEMBLE])), " %")
  parties_sfm <- c("Score par cercle et par dimension", "Points d&#39;attention|Points d'attention", "Accessibilité des marchés", "Disponibilité des produits",
                   "Signaux d'alerte : stocks", "Difficultés d'approvisionnement", "Évolution du nombre de clients et de vendeurs")
  verifier(all(vapply(parties_sfm, function(p) grepl(p, h), logical(1))) && grepl(sfm_nat_txt, h, fixed = TRUE) &&
           lengths(regmatches(h, gregexpr("class='pastille'", h))) >= 41,
           paste0("synthese : fonctionnalite des marches (SFM national ", sfm_nat_txt, ", tableau des 40 cercles par dimension, acces, disponibilite, stocks, approvisionnement, clients et vendeurs)"))
  n_lect <- lengths(regmatches(h, gregexpr("class='lecture'", h)))
  verifier(grepl("Messages clés", h, fixed = TRUE) && grepl("projet de texte", h, fixed = TRUE) && n_lect >= 8 && grepl("Écarts de prix entre marchés</h2>", h, fixed = TRUE) &&
           grepl(paste0("Le panier alimentaire du MEB coûte ", nat_txt), h, fixed = TRUE) && !grepl("à  |à [.,;]|  ;|\\(\\)| \\.", gsub("<[^>]+>", "", sub("<style>.*</style>", "", h))),
           paste0("synthese : messages cles (projet de texte), ", n_lect, " paragraphes « Lecture », ecarts de prix entre marches ; pas de fragment vide"))
  prec <- meb; prec$Mois[!is.na(prec$Mois)] <- "Novembre"
  prec$`Coût par personne (XOF)` <- num(prec$`Coût par personne (XOF)`) / 1.05
  # « Prix médian par article » du mois precedent : meme disposition, prix / 1,05 (sans styles : aucun prix de secours repere)
  pm_prec <- as.data.frame(read_excel(AN, sheet = "Prix médian par article", col_names = FALSE, col_types = "text"))
  hr_p <- which(apply(pm_prec, 1, function(z) any(z %in% "Cercle")))[1]
  for (j in 4:ncol(pm_prec)) { v <- num(pm_prec[[j]]); k <- seq_along(v) > hr_p & !is.na(v); pm_prec[[j]][k] <- as.character(v[k] / 1.05) }
  AN_PREC <- file.path(tempdir(), "analyse_mois_precedent_novembre.xlsx")
  writexl::write_xlsx(list(`Coût médian du MEB alimentaire` = prec), AN_PREC)
  wb_prec <- openxlsx2::wb_load(AN_PREC)
  wb_prec <- openxlsx2::wb_add_worksheet(wb_prec, "Prix médian par article")
  wb_prec <- openxlsx2::wb_add_data(wb_prec, "Prix médian par article", pm_prec, col_names = FALSE, na = "")
  openxlsx2::wb_save(wb_prec, AN_PREC, overwrite = TRUE)
  AN_GARDE <- sub("\\.xlsx$", "_garde.xlsx", AN); file.rename(AN, AN_GARDE)
  SYN_GARDE <- if (!is.null(SYN) && file.exists(SYN)) { g <- sub("\\.html$", "_garde.html", SYN); file.rename(SYN, g); g } else NULL
  r2 <- lancer("analyse mensuelle (avec mois precedent)", run_analyse_pipeline(FINALE, previous_clean_path = AN_PREC, previous_mois = "Novembre"))
  evo <- read_excel(attr(r2, "dest"), sheet = "Evolution du MEB alimentaire", col_types = "text")
  verifier(nrow(evo) > 0 && all(abs(num(evo$`Évolution`) - 0.05) < 1e-9, na.rm = TRUE) && sum(!is.na(num(evo$`Évolution`))) == sum(!is.na(cout)) + 1 &&
           !any(evo$Niveau %in% "Région"),
           paste0("Evolution du MEB : ", sum(!is.na(num(evo$`Évolution`))), " lignes comparees (cercles calcules + national), +5,0 % partout"))
  verifier(any(grepl("^Novembre 2026", names(evo))), "Evolution : colonne du mois precedent lue dans le classeur (« Novembre 2026 »)")
  ep <- read_excel(attr(r2, "dest"), sheet = "Evolution des prix", skip = 3, col_types = "text")
  ep <- ep[seq_len(which(is.na(ep$Article))[1] - 1), ]
  verifier(nrow(ep) == 28 && all(abs(num(ep$`Évolution`) - 0.05) < 1e-9, na.rm = TRUE) && sum(!is.na(num(ep$`Évolution`))) == 28,
           paste0("Evolution des prix : ", sum(!is.na(num(ep$`Évolution`))), " articles, +5,0 % partout (ensemble des marches)"))
  SYN2 <- attr(r2, "synthese"); h2 <- if (!is.null(SYN2) && file.exists(SYN2)) paste(readLines(SYN2, encoding = "UTF-8", warn = FALSE), collapse = " ") else ""
  h2 <- gsub("[  ]", " ", h2)
  verifier(grepl("Évolution des prix depuis novembre 2026", h2, fixed = TRUE) && grepl("+5,0", h2, fixed = TRUE),
           "synthese avec mois precedent : section « Évolution des prix depuis novembre 2026 » (+5,0 %)")
  verifier(grepl("Le MEB alimentaire a augmenté de 5,0 % depuis novembre 2026", h2, fixed = TRUE) &&
           grepl("le coût du panier alimentaire du MEB de l'ensemble des marchés a augmenté de 5,0 %", h2, fixed = TRUE),
           "synthese avec mois precedent : message cle et lecture « le MEB a augmenté de 5,0 % depuis novembre 2026 »")
  file.rename(attr(r2, "dest"), sub("\\.xlsx$", "_test_evolution.xlsx", attr(r2, "dest")))
  if (!is.null(SYN2) && file.exists(SYN2)) file.rename(SYN2, sub("\\.html$", "_test_evolution.html", SYN2))
  file.rename(AN_GARDE, AN)
  if (!is.null(SYN_GARDE)) file.rename(SYN_GARDE, SYN)
}

## garde-fous : controles rapides, sans relancer le pipeline -----------------------------------------
cat("\n==== garde-fous ====\n")
verifier(!is.null(controler_taux(601.41, 655.957)$bloque), "taux EUR/USD intervertis : bloque")
verifier(!is.null(controler_taux(655.957, 6.0141)$bloque), "taux USD absurde : bloque")
verifier(!is.null(controler_taux(655.957, 510)$avert) && is.null(controler_taux(655.957, 510)$bloque) && is.null(controler_taux(655.957, 601.41)$avert),
         "taux USD 510 : avertissement ; 601,41 : rien")
e <- tryCatch(controler_periode(as.character(Sys.Date() + 400)), error = conditionMessage)
verifier(is.character(e) && startsWith(e, "GARDE-FOU || "), "date dans le futur : bloque (message GARDE-FOU)")
d <- diagnose_error("finale", "log", "GARDE-FOU || Titre || Probleme || Action")
verifier(identical(c(d$titre, d$message, d$action), c("Titre", "Probleme", "Action")), "diagnose_error : message GARDE-FOU affiche tel quel")
csv <- tempfile(fileext = ".xlsx"); writeLines("a;b\n1;2", csv)
types <- c(identifier_fichier(RAW), identifier_fichier(KOBO), identifier_fichier(csv),
           if (exists("PASSE1")) identifier_fichier(PASSE1), if (exists("FINALE")) identifier_fichier(FINALE), if (exists("AN")) identifier_fichier(AN))
verifier(identical(types, c("brut", "outil", "texte", if (exists("PASSE1")) "revue", if (exists("FINALE")) "nettoye", if (exists("AN")) "analyse")),
         paste0("type des fichiers reconnu (", paste(types, collapse = ", "), ")"))
verifier(!is.null(verifier_case("file_kobo", RAW)) && is.null(verifier_case("file_raw", RAW)), "donnees brutes dans la case « Outil Kobo » : refuse")

if (length(ECHECS)) { cat("\nECHECS :", length(ECHECS), "\n"); cat(paste("-", ECHECS), sep = "\n"); quit(status = 1) } else cat("\nTOUS LES TESTS OK\n")
