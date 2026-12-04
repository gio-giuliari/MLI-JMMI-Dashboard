################################################################################
# ICSM MALI - TEST : erreurs plantees dans les entretiens simules (donnees d'essai du nettoyage)
################################################################################
# Les entretiens simules (06.scripts/ICSM_2026_outil_tests_deploiement.R, mode realiste) sont « propres » : aucun
# prix aberrant, aucune valeur suspecte. Ce script y plante des erreurs CONNUES, comme on en trouve dans une vraie
# collecte, et ecrit leur liste (manifeste) avec la decision que l'equipe de suivi doit prendre et le resultat attendu
# dans le classeur final :
#   prix (onglet 4_Verification_prix) : saisie x10, x100, /10, poids de l'unite /10, prix eleve mais vrai (x4), prix x10
#     dans un entretien a supprimer ;
#   valeurs suspectes et incoherences (onglet 3_A_verifier) : 999 jours de stock, age 99, age 95, stock de riz 200 jours ;
#   quasi-doublon : un entretien recopie avec 2 reponses changees ;
#   corrections manuelles (onglets 6_Journal_additionnel / 7_Journal_suppression), qu'aucune verification ne signale.
# Les champs calcules de la chaine des prix (<article>_price_item et intermediaires) sont recalcules avec l'evaluateur
# du tableau de bord (scripts/evaluation_xlsform.R), comme Kobo l'aurait fait a la saisie.
# Utilisation (depuis le dossier du tableau de bord) :
#   Rscript tests/planter_erreurs.R <entretiens_propres.xlsx> <outil.xlsx> <sortie.xlsx> <manifeste.csv>
################################################################################
suppressMessages({ library(readxl); library(dplyr); library(stringr); library(tibble); library(writexl) })
source("scripts/evaluation_xlsform.R")
args <- commandArgs(TRUE); IN <- args[1]; OUTIL <- args[2]; OUT <- args[3]; MAN <- args[4]
set.seed(20261204)

x <- read_excel(IN, sheet = 1, guess_max = 100000)
lis <- read_excel(IN, sheet = "Lisez-moi")
ks <- read_excel(OUTIL, sheet = "survey", col_types = "text") %>% filter(!is.na(name))
num <- function(v) suppressWarnings(as.numeric(v))
ok <- x$consent %in% "oui"
utilises <- integer(0)
choisir <- function(cond) {
  k <- which(cond & ok & !(seq_len(nrow(x)) %in% utilises))
  if (!length(k)) stop("aucun entretien ne remplit la condition")
  k <- k[sample.int(length(k), 1)]; utilises <<- c(utilises, k); k
}
chaine <- function(df) recompute_price_items(df, ks)$df   # champs calcules recalcules (comme Kobo)
M <- list()
ajouter <- function(id, onglet, k, variable, origine, plantee, decision, nouvelle = NA, attendus = list(), note = "") {
  att <- if (length(attendus)) paste(names(attendus), vapply(attendus, as.character, ""), sep = "=", collapse = " | ") else ""
  M[[length(M) + 1]] <<- data.frame(id = id, onglet = onglet, uuid = x$`_uuid`[k], variable = variable,
                                    valeur_origine = as.character(origine), valeur_plantee = as.character(plantee),
                                    decision = decision, nouvelle_valeur = as.character(nouvelle), attendu = att, note = note,
                                    stringsAsFactors = FALSE)
}
prix_ok <- function(it) { v <- num(x[[paste0(it, "_price_input_item")]]); !is.na(v) & v > 0 }

## --- erreurs de prix (onglet 4_Verification_prix) ---------------------------------------------------------------
planter_prix <- function(id, it, facteur, decision, nouvelle_fn, attendu_fn, cond = TRUE, note = "") {
  k <- choisir(prix_ok(it) & cond); vin <- paste0(it, "_price_input_item"); vpi <- paste0(it, "_price_item")
  o_in <- num(x[[vin]][k]); o_pi <- num(x[[vpi]][k])
  x[[vin]][k] <<- round(o_in * facteur); x[k, ] <<- chaine(x[k, ])
  ajouter(id, "4_Verification_prix", k, vin, o_in, x[[vin]][k], decision, nouvelle_fn(o_in), attendu_fn(o_in, o_pi, num(x[[vpi]][k])), note)
}
planter_prix("P1", "rice", 10, "Corriger la reponse", function(o) o, function(o, p, n) list(rice_price_input_item = o, rice_price_item = p),
             cond = x$admin2 %in% "ML0000", note = "zero en trop")
planter_prix("P2", "beef_meat", 100, "Mettre une valeur manquante", function(o) NA, function(o, p, n) list(beef_meat_price_input_item = "<VIDE>", beef_meat_price_item = "<VIDE>"),
             note = "deux zeros en trop, vrai prix inconnu")
planter_prix("P3", "sugar", 0.1, "Corriger la reponse", function(o) o, function(o, p, n) list(sugar_price_input_item = o, sugar_price_item = p),
             cond = num(x$sugar_price_input_item) %% 10 == 0 & num(x$sugar_price_input_item) >= 200, note = "zero oublie")
planter_prix("P5", "tomato", 4, "Ne rien changer", function(o) NA, function(o, p, n) list(tomato_price_item = n),
             note = "prix eleve mais confirme par l'enqueteur")
planter_prix("P6", "fish_smoked", 10, "Supprimer toute l'enquete", function(o) NA, function(o, p, n) list(`_ENQUETE_` = "<SUPPRIMEE>"),
             note = "entretien rejete")

# P4 : poids de l'unite declaree saisi en grammes /10 (500 g -> 50 g) : le prix au kg est multiplie par 10
gin <- "MLI_onion_other_unit_conversion_grams_nt"
k <- choisir(prix_ok("onion") & x$onion_std_unit_item %in% "non" & num(x[[gin]]) >= 200 & num(x$MLI_onion_conversion_grams_nt) == num(x[[gin]]))
o_g <- num(x[[gin]][k]); o_pi <- num(x$onion_price_item[k])
x[[gin]][k] <- o_g / 10; x[k, ] <- chaine(x[k, ])
stopifnot(abs(num(x$onion_price_item[k]) - 10 * o_pi) < 1e-6)
ajouter("P4", "4_Verification_prix", k, gin, o_g, o_g / 10, "Corriger la reponse", o_g, list(MLI_onion_other_unit_conversion_grams_nt = o_g, onion_price_item = o_pi),
        "poids de l'unite en grammes divise par 10")

## --- valeurs suspectes et incoherences (onglet 3_A_verifier) -----------------------------------------------------
planter <- function(id, var, cond, valeur, decision, nouvelle, attendu, note) {
  k <- choisir(cond); o <- x[[var]][k]; x[[var]][k] <<- valeur
  ajouter(id, "3_A_verifier", k, var, o, valeur, decision, nouvelle, setNames(list(attendu), var), note)
}
planter("S1", "onion_stock_duration_days_item", num(x$onion_stock_duration_days_item) > 0, 999, "Mettre une valeur manquante", NA, "<VIDE>", "999 = code d'enqueteur pour « ne sait pas »")
planter("S2", "vendor_age", !is.na(x$vendor_age), 99, "Corriger la reponse", 39, 39, "99 au lieu de 39")
planter("L1", "vendor_age", !is.na(x$vendor_age), 95, "Ne rien changer", NA, 95, "commercant de 95 ans, confirme")
planter("L2", "rice_stock_duration_days_item", num(x$rice_stock_duration_days_item) > 0, 200, "Corriger la reponse", 20, 20, "200 au lieu de 20")

# quasi-doublon : un entretien recopie (meme commercant saisi deux fois), 2 reponses changees
k <- choisir(!is.na(x$vendor_age) & x$vendor_age < 80)
copie <- x[k, ]; copie$`_uuid` <- "dddddddd-0000-4000-8000-000000000001"; copie$`_id` <- max(x$`_id`) + 1; copie$`_index` <- max(x$`_index`) + 1
copie$vendor_age <- copie$vendor_age + 1; copie$`_submission_time` <- copie$`_submission_time` + 3600
copie$comments <- "Entretien saisi une deuxieme fois"
x <- bind_rows(x, copie)
M[[length(M) + 1]] <- data.frame(id = "D1", onglet = "3_A_verifier", uuid = copie$`_uuid`, variable = NA, valeur_origine = x$`_uuid`[k],
                                 valeur_plantee = "copie", decision = "Supprimer toute l'enquete", nouvelle_valeur = NA,
                                 attendu = "_ENQUETE_=<SUPPRIMEE>", note = paste("copie de l'entretien", x$`_uuid`[k], "(l'original est garde)"), stringsAsFactors = FALSE)
M[[length(M) + 1]] <- data.frame(id = "D1o", onglet = "3_A_verifier", uuid = x$`_uuid`[k], variable = NA, valeur_origine = NA, valeur_plantee = "original",
                                 decision = "Ne rien changer", nouvelle_valeur = NA, attendu = "_ENQUETE_=<GARDEE>", note = "original du quasi-doublon", stringsAsFactors = FALSE)
ok <- x$consent %in% "oui"; utilises <- c(utilises, nrow(x))

## --- corrections manuelles (aucune verification ne les signale) ---------------------------------------------------
k <- choisir(prix_ok("cowpea") & num(x$cowpea_price_input_item) > 100)
o <- num(x$cowpea_price_input_item[k]); p <- num(x$cowpea_price_item[k]); n <- o - 25
ajouter("J1", "6_Journal_additionnel", k, "cowpea_price_input_item", o, o, "change_response", n,
        list(cowpea_price_input_item = n, cowpea_price_item = p * n / o), "prix mal recopie, corrige apres appel au commercant")
k <- choisir(!is.na(x$mfs_in2_available_storage_facility_so) & !x$mfs_in2_available_storage_facility_so %in% "stockage_domicile")
ajouter("J2", "6_Journal_additionnel", k, "mfs_in2_available_storage_facility_so", x$mfs_in2_available_storage_facility_so[k], x$mfs_in2_available_storage_facility_so[k],
        "change_response", "stockage_domicile", list(mfs_in2_available_storage_facility_so = "stockage_domicile"), "stocke a son domicile (rappel)")
k <- choisir(num(x$sugar_restock_wait_days_item) > 0)
ajouter("J3", "6_Journal_additionnel", k, "sugar_restock_wait_days_item", x$sugar_restock_wait_days_item[k], x$sugar_restock_wait_days_item[k],
        "blank_response", NA, list(sugar_restock_wait_days_item = "<VIDE>"), "delai invente par l'enqueteur")
sm <- "mfs_ac1_physical_access_mkt_issues_sm"
k <- choisir(x[[sm]] %in% "aucun")
ajouter("J4", "6_Journal_additionnel", k, sm, "aucun", "aucun", "change_response", "manque_transport penurie_carburant",
        setNames(list("manque_transport penurie_carburant", 0, 1, 1), c(sm, paste0(sm, "/", c("aucun", "manque_transport", "penurie_carburant")))),
        "choix multiple corrige : les colonnes par choix doivent suivre")
k <- choisir(TRUE)
ajouter("J5", "6_Journal_additionnel", k, NA, NA, NA, "remove_survey", NA, list(`_ENQUETE_` = "<SUPPRIMEE>"), "Entretien d'essai de l'enqueteur")
k <- choisir(TRUE)
ajouter("X1", "7_Journal_suppression", k, NA, NA, NA, "Commercant grossiste, hors cible", NA, list(`_ENQUETE_` = "<SUPPRIMEE>"), "")
k <- choisir(TRUE)
ajouter("X2", "7_Journal_suppression", k, NA, NA, NA, "Entretien fait par telephone, prix non verifies", NA, list(`_ENQUETE_` = "<SUPPRIMEE>"), "")

man <- bind_rows(M)
lis <- bind_rows(lis, setNames(data.frame(paste0("Erreurs plantées pour tester le nettoyage (", nrow(man), " cas : prix aberrants, valeurs suspectes, incohérences, quasi-doublon, corrections manuelles) ",
                                               "par tests/planter_erreurs.R ; liste et décisions attendues dans tests/erreurs_plantees.csv.")), names(lis)))
write_xlsx(setNames(list(x, lis), c(excel_sheets(IN)[1], "Lisez-moi")), OUT)
write.csv(man, MAN, row.names = FALSE, fileEncoding = "UTF-8", na = "")
cat("donnees :", OUT, "(", nrow(x), "entretiens ) | manifeste :", MAN, "(", nrow(man), "cas )\n")
print(man[, c("id", "onglet", "variable", "valeur_origine", "valeur_plantee", "decision", "nouvelle_valeur")], right = FALSE)
