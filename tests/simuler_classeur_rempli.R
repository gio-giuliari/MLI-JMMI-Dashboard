################################################################################
# ICSM MALI - TEST : remplit le classeur "suivi a verifier" (1ere passe du nettoyage) comme l'equipe de suivi
################################################################################
# Joue le role de l'equipe de suivi pour tester la 2eme passe ("Finale"), a partir du manifeste des erreurs plantees
# (tests/erreurs_plantees.csv, ecrit par tests/planter_erreurs.R) :
#   - 3_A_verifier et 4_Verification_prix : decision prevue par le manifeste sur chaque ligne d'une erreur plantee
#     (corriger, vider, garder, supprimer l'enquete) ; entretiens sans consentement : « Supprimer toute l'enquete » ;
#     toutes les autres lignes : « Ne rien changer ». Note si une erreur plantee n'a pas ete signalee.
#   - 5_Reponses_autres : comme le ferait l'equipe, selon le texte : « Orange Money » -> « Mobile money » (choix existant),
#     « Braquage sur la route » -> « Vol ou cambriolage de biens »..., « Tas de 3 » -> reecrit, « Mevente » -> supprime ;
#     le reste : « Ne rien changer ».
#   - 6_Journal_additionnel et 7_Journal_suppression : corrections manuelles du manifeste.
# Utilisation : Rscript tests/simuler_classeur_rempli.R <classeur_a_verifier.xlsx> <classeur_rempli.xlsx> <manifeste.csv> <outil.xlsx>
# Ecrit aussi <classeur_rempli>.attendu.rds : resultats attendus dans le classeur final (lu par tests/test_pipeline_mli.R).
################################################################################
suppressMessages({ library(openxlsx); library(readxl); library(dplyr); library(stringr) })
args <- commandArgs(TRUE); src <- args[1]; dst <- args[2]; man <- read.csv(args[3], encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = ""); OUTIL <- args[4]
H_UUID <- "Identifiant enquete (ne pas modifier)"; H_VAR <- "Variable (ne pas modifier)"; H_ACT <- "Que faire ? (obligatoire)"
H_NEW <- "Nouvelle reponse (si 'Corriger la reponse') - si plusieurs choix, separer par ;"
H_COM <- "Commentaire (raison de suppression si l'enquete entiere est supprimee)"
wb <- loadWorkbook(src)
ecrire <- function(sheet, df, header, values) { cn <- which(names(df) == header); if (length(cn) == 1 && length(values)) writeData(wb, sheet, x = values, startCol = cn, startRow = 2, colNames = FALSE) }
detection <- list(); supprimes <- character(0); raisons <- list()

## 3_A_verifier et 4_Verification_prix ------------------------------------------------------------------------------
remplir_revue <- function(sheet) {
  d <- read_excel(src, sheet = sheet, col_types = "text"); n <- nrow(d)
  act <- rep("Ne rien changer", n); nv <- rep(NA_character_, n); com <- rep(NA_character_, n)
  sans <- which(d[[H_VAR]] %in% "consent")
  act[sans] <- "Supprimer toute l'enquete"; com[sans] <- "Pas de consentement"
  supprimes <<- c(supprimes, d[[H_UUID]][sans])
  for (i in which(man$onglet == sheet)) {
    m <- man[i, ]
    rows <- if (is.na(m$variable)) which(d[[H_UUID]] == m$uuid & is.na(d[[H_VAR]])) else which(d[[H_UUID]] == m$uuid & d[[H_VAR]] %in% m$variable)
    detection[[m$id]] <<- data.frame(id = m$id, onglet = sheet, variable = coalesce(m$variable, "(enquete entiere)"), trouve = length(rows) > 0, stringsAsFactors = FALSE)
    if (!length(rows)) next
    act[rows] <- m$decision
    if (m$decision == "Corriger la reponse") nv[rows] <- m$nouvelle_valeur
    if (m$decision == "Supprimer toute l'enquete") { com[rows] <- m$note; raisons[[m$uuid]] <<- m$note }
  }
  ecrire(sheet, d, H_ACT, act); ecrire(sheet, d, H_NEW, nv); ecrire(sheet, d, H_COM, com)
  invisible(n)
}
n3 <- remplir_revue("3_A_verifier"); n4 <- remplir_revue("4_Verification_prix")

## 5_Reponses_autres -------------------------------------------------------------------------------------------------
ks <- read_excel(OUTIL, sheet = "survey", col_types = "text"); kc <- read_excel(OUTIL, sheet = "choices", col_types = "text")
RECODE <- c("Orange Money" = "Mobile money", "Moov Money" = "Mobile money", "Wave" = "Mobile money",
            "Troc contre du mil" = "Troc (les clients peuvent payer des biens avec d'autres biens)",
            "Crédit, les clients paient à la fin du mois" = "Crédit informel (les clients peuvent acheter maintenant et payer plus tard)",
            "Braquage sur la route" = "Vol ou cambriolage de biens", "Vol de marchandises la nuit" = "Vol ou cambriolage de biens",
            "Racket aux postes de contrôle" = "Extorsion, prélèvements ou taxes imposés par des groupes armés ou d'autres acteurs",
            "Route coupée par les eaux" = "Dangers ou dommages sur les routes menant au marché", "Pont effondré" = "Dangers ou dommages sur les routes menant au marché")
REECRIRE <- c("Tas de 3" = "Tas de 3 pièces", "Boîte de tomate" = "Boîte de concentré de tomate (mesure locale)")
SUPPRIMER <- c("Mévente")
ra <- read_excel(src, sheet = "5_Reponses_autres", col_types = "text")
H_RESP <- "Reponse \"autre\" actuelle (ne pas modifier)"; H_LIST <- "Liste de choix (ne pas modifier)"; H_TYPE <- "Type de question (ne pas modifier)"
H_TXT <- "Nouvelle reponse - texte libre (si Reecrire ; ou Reattribuer a plusieurs choix, separes par ;)"
H_CH <- "Nouvelle reponse - choix existant (si Reattribuer a un seul choix)"
ref_de <- function(v) { r <- ks$relevant[match(v, ks$name)]; m <- str_match(r, "\\$\\{(\\w+)\\}\\s*,\\s*'autre'")[, 2]; if (is.na(m)) str_match(r, "\\$\\{(\\w+)\\}")[, 2] else m }
act <- rep("Ne rien changer", nrow(ra)); txt <- rep(NA_character_, nrow(ra)); chx <- rep(NA_character_, nrow(ra)); autres <- list()
for (i in seq_len(nrow(ra))) {
  resp <- ra[[H_RESP]][i]; v <- ra[[H_VAR]][i]; lst <- ra[[H_LIST]][i]; typ <- ra[[H_TYPE]][i]; ref <- ref_de(v)
  lab <- unname(RECODE[resp])
  if (!is.na(lab) && lab %in% kc$label[kc$list_name %in% lst]) {
    code <- kc$name[kc$list_name %in% lst & kc$label == lab][1]
    act[i] <- "Reattribuer a un choix existant"; chx[i] <- lab
    autres[[length(autres) + 1]] <- data.frame(uuid = ra[[H_UUID]][i], texte = v, ref = ref, type = typ, action = "reattribuer", code = code, stringsAsFactors = FALSE)
  } else if (resp %in% names(REECRIRE)) {
    act[i] <- "Reecrire"; txt[i] <- REECRIRE[[resp]]
    autres[[length(autres) + 1]] <- data.frame(uuid = ra[[H_UUID]][i], texte = v, ref = ref, type = typ, action = "reecrire", code = REECRIRE[[resp]], stringsAsFactors = FALSE)
  } else if (resp %in% SUPPRIMER) {
    act[i] <- "Supprimer"
    autres[[length(autres) + 1]] <- data.frame(uuid = ra[[H_UUID]][i], texte = v, ref = ref, type = typ, action = "supprimer", code = NA, stringsAsFactors = FALSE)
  }
}
ecrire("5_Reponses_autres", ra, H_ACT, act); ecrire("5_Reponses_autres", ra, H_TXT, txt); ecrire("5_Reponses_autres", ra, H_CH, chx)

## 6_Journal_additionnel et 7_Journal_suppression -----------------------------------------------------------------
j <- man[man$onglet == "6_Journal_additionnel", ]
if (nrow(j)) writeData(wb, "6_Journal_additionnel", startRow = 2, colNames = FALSE,
                       x = data.frame(uuid = j$uuid, variable = j$variable, issue = j$note, feedback = j$note, change_type = j$decision,
                                      old_value = j$valeur_origine, new_value = j$nouvelle_valeur, stringsAsFactors = FALSE))
s <- man[man$onglet == "7_Journal_suppression", ]
if (nrow(s)) writeData(wb, "7_Journal_suppression", startRow = 2, colNames = FALSE, x = data.frame(uuid = s$uuid, reason_deletion = s$decision, stringsAsFactors = FALSE))
for (k in which(j$decision == "remove_survey")) raisons[[j$uuid[k]]] <- j$note[k]
for (k in seq_len(nrow(s))) raisons[[s$uuid[k]]] <- s$decision[k]
saveWorkbook(wb, dst, overwrite = TRUE)

## resultats attendus -----------------------------------------------------------------------------------------------
verifs <- bind_rows(lapply(seq_len(nrow(man)), function(i) {
  if (is.na(man$attendu[i]) || !nzchar(man$attendu[i])) return(NULL)
  p <- str_split(man$attendu[i], " \\| ")[[1]]
  data.frame(id = man$id[i], uuid = man$uuid[i], variable = sub("=.*$", "", p), valeur = sub("^[^=]*=", "", p), stringsAsFactors = FALSE)
}))
supprimes <- unique(c(supprimes, verifs$uuid[verifs$variable == "_ENQUETE_" & verifs$valeur == "<SUPPRIMEE>"]))
attendu <- list(detection = bind_rows(detection), verifs = verifs, supprimes = supprimes,
                raisons = data.frame(uuid = names(raisons), raison = unlist(raisons), stringsAsFactors = FALSE),
                autres = bind_rows(autres), textes_autres = ra[[H_RESP]], n_lignes = c(a_verifier = n3, prix = n4, autres = nrow(ra)))
saveRDS(attendu, paste0(dst, ".attendu.rds"))
cat("classeur rempli :", dst, "\n  lignes : 3_A_verifier", n3, "| 4_Verification_prix", n4, "| 5_Reponses_autres", nrow(ra),
    "\n  erreurs plantees signalees :", sum(attendu$detection$trouve), "/", nrow(attendu$detection),
    if (any(!attendu$detection$trouve)) paste0(" (NON signalees : ", paste(attendu$detection$id[!attendu$detection$trouve], collapse = ", "), ")") else "",
    "\n  reponses autre : ", paste(names(table(attendu$autres$action)), table(attendu$autres$action), collapse = ", "), "\n")
