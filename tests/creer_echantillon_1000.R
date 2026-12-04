################################################################################
# ICSM MALI - JEU D'ESSAI DE 1 000 ENTRETIENS (sample_input/)
################################################################################
# 1. Simule 1 000 entretiens (25 par cercle, 40 cercles) avec 06.scripts/ICSM_2026_outil_tests_deploiement.R, en mode
#    realiste : comme le prevoient les TdR (§217), chaque article est releve chez 5 a 7 commercants par cercle (au moins
#    4 prix), avec quelques manques voulus pour tester les regles de suffisance du MEB (voir le Lisez-moi du fichier).
# 2. Y plante des erreurs connues (tests/planter_erreurs.R) : prix aberrants, valeurs suspectes, incoherences,
#    quasi-doublon, et la liste des corrections manuelles a saisir dans les journaux du classeur « suivi a verifier ».
# Ecrit sample_input/ICSM_2026_entretiens_simules_v11.xlsx et tests/erreurs_plantees.csv (manifeste lu par
# tests/simuler_classeur_rempli.R et tests/test_pipeline_mli.R).
# Utilisation, depuis le dossier du tableau de bord :
#   Rscript tests/creer_echantillon_1000.R
################################################################################
OUTIL <- normalizePath(list.files("sample_input", pattern = "outil.*\\.xlsx$", full.names = TRUE)[1])
DEST <- file.path(getwd(), "sample_input", "ICSM_2026_entretiens_simules_v11.xlsx")
MAN <- file.path(getwd(), "tests", "erreurs_plantees.csv")
RACINE <- normalizePath("../..")                       # dossier projet (14.MLI_JMMI_support)
SIMUL <- file.path(RACINE, "06.scripts", "ICSM_2026_outil_tests_deploiement.R")
stopifnot(file.exists(SIMUL), file.exists(OUTIL))
RS <- file.path(R.home("bin"), "Rscript")
propre <- file.path(tempdir(), "entretiens_simules_propres.xlsx")

old <- setwd(RACINE)                                   # le simulateur lit les limites des regions depuis la racine du projet
st <- system2(RS, c(shQuote(SIMUL), shQuote(OUTIL), "1000", "2026", shQuote(propre)), stdout = TRUE, stderr = TRUE)
setwd(old)
cat(grep("Export|Simulation|TESTS", st, value = TRUE), sep = "\n")
if (!file.exists(propre) || !any(grepl("TESTS OK", st))) stop("la simulation a echoue :\n", paste(tail(st, 20), collapse = "\n"))

st <- system2(RS, c("tests/planter_erreurs.R", shQuote(propre), shQuote(OUTIL), shQuote(DEST), shQuote(MAN)), stdout = TRUE, stderr = TRUE)
cat(st, sep = "\n")
if (!file.exists(DEST)) stop("echec de tests/planter_erreurs.R")
