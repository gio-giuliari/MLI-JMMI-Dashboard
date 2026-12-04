################################################################################
# ICSM MALI - VERIFICATION INDEPENDANTE DES RESULTATS DE L'ANALYSE
################################################################################
# Recalcule, depuis clean_data et ressources/MLI_parametres_meb.xlsx, d'apres la methode documentee
# (docs/TECHNICAL_REFERENCE.md, docs/Methodologie_MFS.md, page de methodologie) et SANS les fonctions de calcul du pipeline :
#   1. le MEB alimentaire (cercles, regions, national, articles en prix de secours de la colonne Note, meb_analysis) ;
#   2. les prix medians des cercles (« Prix médian par article ») ;
#   3. le SFM (5 piliers, total, classification ; compare a calculate_mfs() puis aux feuilles arrondies) ;
#   4. la feuille « Analyse » (chaque proportion, chaque effectif, chaque mediane de prix).
# Utilisation, depuis le dossier du tableau de bord :
#   Rscript tests/verifier_resultats.R [classeur_nettoye.xlsx] [classeur_analyse.xlsx]
# (par defaut : les classeurs de sample_output/). Code de sortie 1 si un controle echoue.
# A relancer apres toute modification du calcul, de l'outil Kobo ou du fichier de parametres.
################################################################################
suppressMessages({ library(readxl); library(dplyr); library(tidyr); library(stringr); library(purrr) })
args <- commandArgs(TRUE)
DS <- if (length(args) >= 1) args[1] else "sample_output/REACH_MLI_Dataset_ICSM_Decembre-2026.xlsx"
AN <- if (length(args) >= 2) args[2] else "sample_output/REACH_MLI_Analyse_ICSM_Decembre-2026.xlsx"
P  <- "ressources/MLI_parametres_meb.xlsx"
num <- function(x) suppressWarnings(as.numeric(x))
RES <- logical(0)
chk <- function(nom, ok, detail = "") { cat(if (isTRUE(ok)) "  [OK]    " else "  [ECART] ", nom, if (nzchar(detail)) paste0(" - ", detail), "\n", sep = ""); RES[nom] <<- isTRUE(ok) }
lire <- function(f, sh, ...) suppressMessages(read_excel(f, sheet = sh, col_types = "text", ...))

cd <- lire(DS, "clean_data", skip = 1) %>% filter(consent == "oui")
rd <- lire(DS, "READ_ME", col_names = FALSE)
EUR <- num(rd[[2]][grep("EUR/XOF", rd[[1]])][1]); USD <- num(rd[[2]][grep("USD/XOF", rd[[1]])][1])
cat("classeur nettoye :", basename(DS), "|", nrow(cd), "entretiens,", n_distinct(cd$admin2_code), "cercles | EUR", EUR, "| USD", USD, "\n")
cat("classeur d'analyse :", basename(AN), "\n")
cer <- cd %>% distinct(admin1_code, admin1_label, admin2_code, admin2_label)
G <- c("admin1_label", "admin2_label")

##############################################################################################################
cat("\n== 1. MEB alimentaire ==\n")
zon <- lire(P, "zones_cwg")
comp <- lire(P, "composantes") %>% filter(secteur == "alimentaire") %>% mutate(q = num(quantite_par_personne_mois))
qte <- setNames(comp$q, comp$variable)
long <- cd %>% select(admin1_code, admin2_code, any_of(comp$variable)) %>% pivot_longer(-c(admin1_code, admin2_code), names_to = "var", values_to = "p") %>%
  mutate(p = num(p)) %>% filter(!is.na(p), p > 0)
# regles de suffisance (tableau de bord de la RCA) : article mesure localement a partir de MINP prix dans le cercle ; MEB
# d'un cercle (ou d'une region, d'une zone) calcule si au moins MINA articles du panier le sont ; prudence jusqu'a MAXP
# articles ou au-dela de SEUIL de la valeur en prix de secours
pv <- lire(P, "parametres"); pval <- function(k) num(pv$valeur[pv$cle == k])
MINP <- pval("min_prix_marche"); MINA <- pval("min_articles_locaux"); MAXP <- pval("max_articles_prudence"); SEUIL <- pval("seuil_part_prix_empruntes")
cat("regles : au moins", MINP, "prix par article ; MEB si au moins", MINA, "articles mesures localement ; prudence jusqu'a", MAXP, "articles ou plus de", 100 * SEUIL, "% en prix de secours\n")
cm <- long %>% group_by(admin1_code, admin2_code, var) %>% summarise(n = n(), med = median(p), .groups = "drop") %>%
  left_join(zon %>% select(admin1_code = admin1, zone = zone_cwg), by = "admin1_code")
cml <- cm %>% filter(n >= MINP)
rmed <- cml %>% group_by(admin1_code, var) %>% summarise(med = median(med), .groups = "drop")
zmed <- cml %>% group_by(zone, var) %>% summarise(med = median(med), .groups = "drop")
nvec <- cml %>% group_by(var) %>% summarise(med = median(med), .groups = "drop") %>% with(setNames(med, var))
nall <- cm %>% group_by(var) %>% summarise(med = median(med), .groups = "drop") %>% with(setNames(med, var))
panier <- function(a1) { z <- zon[zon$admin1 == a1, ]; c(comp$variable[comp$regle == "toutes"], paste0(z$cereale, "_price_item"), paste0(z$tubercule, "_price_item")) }
vec <- function(df, filt) { d <- df[filt, ]; setNames(d$med, d$var) }
resoudre <- function(v, niveaux) { pr <- rep(NA_real_, length(v)); src <- rep(NA_character_, length(v))
  for (nm in names(niveaux)) { t <- is.na(pr) & v %in% names(niveaux[[nm]]); pr[t] <- niveaux[[nm]][v[t]]; src[t] <- nm }; list(pr = pr, src = src) }
secours <- function(a1, zn) list("région" = vec(rmed, rmed$admin1_code == a1), "zone du CWG" = vec(zmed, zmed$zone == zn), national = nvec, "national (tous les cercles)" = nall)
# cout d'un panier et statut : niveau_local = nom de la source qui compte comme « mesure localement »
evaluer <- function(v, r, local) {
  n_loc <- sum(r$src == local); val <- qte[v] * r$pr; part <- sum(val[r$src != local]) / sum(val)
  calc <- n_loc >= MINA && !anyNA(r$pr)
  tibble(cout = if (calc) sum(val) else NA_real_, n_loc = n_loc, n_art = length(v), prudence = calc && (n_loc <= MAXP || part > SEUIL))
}
mine <- bind_rows(lapply(seq_len(nrow(cer)), function(k) { a <- cer[k, ]; zn <- zon$zone_cwg[zon$admin1 == a$admin1_code]; v <- panier(a$admin1_code)
  r <- resoudre(v, c(list(cercle = vec(cml, cml$admin2_code == a$admin2_code)), secours(a$admin1_code, zn)))
  tibble(admin1_label = a$admin1_label, admin2_label = a$admin2_label, var = v, q = unname(qte[v]), prix = r$pr, source = r$src) }))
cout <- mine %>% group_by(across(all_of(G))) %>% group_modify(function(g, k) evaluer(g$var, list(pr = g$prix, src = g$source), "cercle")) %>% ungroup()
meb <- lire(AN, "Coût médian du MEB alimentaire")
col_art <- grep("^Articles avec au moins", names(meb), value = TRUE)[1]
sc <- meb %>% filter(Niveau == "Cercle") %>% transmute(admin1_label = `Région`, admin2_label = Cercle, pp = num(`Coût par personne (XOF)`),
  men = num(`Coût ménage de 5 (XOF)`), eur = num(`Coût par personne (EUR)`), usd = num(`Coût ménage de 5 (USD)`), art = .data[[col_art]], note = Note)
j <- inner_join(cout, sc, by = G)
egal <- function(a, b, tol = 1e-6) all((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < tol))
chk("cercles : une ligne par cercle", nrow(j) == nrow(cer) && nrow(sc) == nrow(cer), paste(nrow(j), "/", nrow(cer)))
chk(paste0("cercles : MEB calcule seulement avec au moins ", MINA, " articles mesures localement (colonne « ", col_art, " »)"),
    egal(j$cout, j$pp) && all(j$art == paste0(j$n_loc, "/", j$n_art)),
    paste0(sum(!is.na(j$cout)), " calcules, ", sum(is.na(j$cout)), " donnees insuffisantes", if (any(is.na(j$cout))) paste0(" (", paste(j$admin2_label[is.na(j$cout)], collapse = ", "), ")") else ""))
chk("cercles : cout par personne = somme(quantite x prix)", egal(j$cout, j$pp), paste0("ecart max ", signif(max(abs(j$cout - j$pp), 0, na.rm = TRUE), 3), " XOF"))
chk("cercles : « a interpreter avec prudence » (peu d'articles locaux ou trop de prix de secours) et « donnees insuffisantes » dans la Note",
    all(j$prudence == grepl("prudence", j$note)) && all(is.na(j$cout) == grepl("données insuffisantes", j$note)), paste0(sum(j$prudence), " cercles a interpreter avec prudence"))
chk("cercles : menage = 5 x par personne ; EUR et USD aux taux du READ_ME", egal(j$men, 5 * j$pp) && egal(j$eur, j$pp / EUR, 1e-9) && egal(j$usd, 5 * j$pp / USD, 1e-9))
# articles en prix de secours (moins de MINP prix dans le cercle) : tous cites dans la colonne Note, avec leur source,
# et aucun autre (la feuille « Détail du MEB alimentaire » a ete retiree le 04/12/2026)
lib_art <- setNames(lire(P, "articles")$libelle, lire(P, "articles")$variable)
sec <- mine %>% filter(source != "cercle") %>% mutate(lib = unname(lib_art[var]))
seg_note <- function(nt) ifelse(!is.na(nt) & grepl("Prix de secours", nt), sub(" \\|.*$", "", sub("^.*Prix de secours \\([^)]*\\) : ", "", nt)), "")
jn <- sc %>% mutate(seg = seg_note(note), n_note = lengths(regmatches(seg, gregexpr(" prix ; ", seg)))) %>%
  left_join(sec %>% group_by(across(all_of(G))) %>% summarise(n_att = n(), libs = list(lib), srcs = list(source), .groups = "drop"), by = G) %>% mutate(n_att = coalesce(n_att, 0L))
ok_note <- all(jn$n_note == jn$n_att) && all(vapply(seq_len(nrow(jn)), function(i) all(mapply(function(l, s) grepl(paste0(l, " ("), jn$seg[i], fixed = TRUE) && grepl(paste0("; ", s, ")"), jn$seg[i], fixed = TRUE),
                                                                                         jn$libs[[i]] %||% character(0), jn$srcs[[i]] %||% character(0))), logical(1)))
chk("Note : chaque article en prix de secours (moins de 3 prix dans le cercle) cite avec sa source, et seulement ceux-la", ok_note,
    paste0(nrow(sec), " articles en prix de secours ; sources : ", paste(names(table(mine$source)), table(mine$source), collapse = ", ")))
reg <- cer %>% distinct(admin1_code, admin1_label)
mr <- reg %>% rowwise() %>% mutate(cout = { zn <- zon$zone_cwg[zon$admin1 == admin1_code]; v <- panier(admin1_code); s <- secours(admin1_code, zn); names(s)[1] <- "local"
  evaluer(v, resoudre(v, s), "local")$cout }) %>% ungroup()
jr <- inner_join(mr, meb %>% filter(Niveau == "Région") %>% transmute(admin1_label = `Région`, s = num(`Coût par personne (XOF)`)), by = "admin1_label")
chk("regions : panier regional (mediane des cercles avec au moins 3 prix, meme regle de suffisance)", nrow(jr) == nrow(reg) && egal(jr$cout, jr$s),
    paste0(sum(is.na(jr$cout)), " region(s) non calculee(s)"))
chk("niveaux : cercles, regions et national seulement (pas de niveau zone du CWG, comme la RCA)", all(meb$Niveau[!is.na(meb$Niveau)] %in% c("Cercle", "Région", "National")))
chk("parametres : une seule cereale et un seul tubercule par zone", all(zon %>% group_by(zone_cwg) %>% summarise(k = n_distinct(cereale) + n_distinct(tubercule)) %>% pull(k) == 2))
snat <- num(meb$`Coût par personne (XOF)`[meb$Niveau %in% "National"])
chk("national = mediane des cercles calcules", abs(median(cout$cout, na.rm = TRUE) - snat) < 1e-6, paste(round(snat), "XOF par personne,", sum(!is.na(cout$cout)), "cercles"))
ma <- lire(AN, "meb_analysis")
m2 <- ma %>% filter(admin_level_aggregation == "admin2") %>% transmute(admin2_label, admin1_label, v = num(meb_food_local_currency))
m1 <- ma %>% filter(admin_level_aggregation == "admin1") %>% transmute(admin1_label, v = num(meb_food_local_currency))
chk("meb_analysis : cercles, regions et national (menage, arrondi a l'unite)",
    inner_join(m2, cout, by = G) %>% with(egal(v, round(5 * cout), 0.5)) && nrow(m2) == nrow(cer) &&
    inner_join(m1, mr, by = "admin1_label") %>% with(egal(v, round(5 * cout), 0.5)) &&
    num(ma$meb_food_local_currency[ma$admin_level_aggregation == "admin0"]) == round(5 * snat))

cat("\n== 2. Prix medians des cercles ==\n")
art <- lire(P, "articles")
pm <- lire(AN, "Prix médian par article", col_names = FALSE)
hr <- which(apply(pm, 1, function(r) any(r %in% "Cercle")))[1]; hdr <- as.character(unlist(pm[hr, ])); body <- pm[(hr + 1):nrow(pm), ]
ccol <- which(hdr == "Cercle")[1]; rcol <- which(hdr == "Région")[1]
# chaque case cercle x article : mediane du cercle a partir de MINP prix, sinon prix de secours (comme le MEB) ;
# « n.c. » hors des regions ou l'article est collecte (colonne regions_collecte de la feuille articles)
pl <- cd %>% select(admin1_code, admin2_code, any_of(art$variable)) %>% pivot_longer(-c(admin1_code, admin2_code), names_to = "var", values_to = "p") %>%
  mutate(p = num(p)) %>% filter(!is.na(p), p > 0) %>% group_by(admin1_code, admin2_code, var) %>% summarise(n = n(), med = median(p), .groups = "drop") %>%
  left_join(zon %>% select(admin1_code = admin1, zone = zone_cwg), by = "admin1_code")
pll <- pl %>% filter(n >= MINP)
p_r <- pll %>% group_by(admin1_code, var) %>% summarise(med = median(med), .groups = "drop"); p_z <- pll %>% group_by(zone, var) %>% summarise(med = median(med), .groups = "drop")
p_n <- pll %>% group_by(var) %>% summarise(med = median(med), .groups = "drop") %>% with(setNames(med, var))
p_t <- pl %>% group_by(var) %>% summarise(med = median(med), .groups = "drop") %>% with(setNames(med, var)); p_n <- c(p_n, p_t[setdiff(names(p_t), names(p_n))])
rc <- if ("regions_collecte" %in% names(art)) setNames(art$regions_collecte, art$variable) else character(0)
ok <- 0; tot <- 0; n_sec <- 0; ex <- character(0)
for (k in seq_len(nrow(cer))) for (v in intersect(art$variable, names(cd))) {
  a <- cer[k, ]; zn <- zon$zone_cwg[zon$admin1 == a$admin1_code]
  col <- which(startsWith(hdr, art$libelle[art$variable == v]))[1]; rr <- which(body[[ccol]] == a$admin2_label & body[[rcol]] == a$admin1_label)[1]
  s <- if (!is.na(col) && !is.na(rr)) body[[col]][rr] else NA
  if (v %in% names(rc) && !is.na(rc[[v]]) && nzchar(rc[[v]]) && !(a$admin1_code %in% strsplit(rc[[v]], "[,; ]+")[[1]])) { tot <- tot + 1; if (identical(s, "n.c.")) ok <- ok + 1; next }
  loc <- pl[pl$admin2_code == a$admin2_code & pl$var == v, ]
  att <- if (nrow(loc) && loc$n >= MINP) loc$med else { n_sec <- n_sec + 1; resoudre(v, secours_prix <- list(r = vec(p_r, p_r$admin1_code == a$admin1_code), z = vec(p_z, p_z$zone == zn), n = p_n))$pr }
  tot <- tot + 1
  if (!is.na(num(s)) && !is.na(att) && abs(num(s) - att) < 1e-6) ok <- ok + 1 else if (length(ex) < 3) ex <- c(ex, paste(a$admin2_label, v))
}
chk(paste0("Prix median par article : mediane du cercle a partir de ", MINP, " prix, sinon prix de secours ; n.c. hors des regions de collecte"), ok == tot,
    paste0(ok, "/", tot, " cases (dont ", n_sec, " prix de secours)", if (length(ex)) paste0(" ; ex. ", paste(ex, collapse = ", ")) else ""))
nr <- which(body[[1]] %in% "Ensemble des marchés évalués")[1]
okn <- !is.na(nr) && all(vapply(intersect(art$variable, names(cd)), function(v) { col <- which(startsWith(hdr, art$libelle[art$variable == v]))[1]; isTRUE(abs(num(body[[col]][nr]) - p_n[[v]]) < 1e-6) }, TRUE))
chk("Prix median par article : ligne nationale = mediane des cercles avec au moins 3 prix", okn)

##############################################################################################################
cat("\n== 3. Score de Fonctionnalite des Marches ==\n")
d <- cd %>% mutate(across(matches("/|_stock_duration_days_item$|_restock_wait_days_item$|_price_item$"), num))
sm_any <- function(q, exclure) { cols <- grep(paste0("^", q, "/"), names(d), value = TRUE); cols <- cols[!sub(".*/", "", cols) %in% exclure]
  ifelse(is.na(d[[q]]), NA, rowSums(d[cols] == 1, na.rm = TRUE) > 0) }
part <- function(x) if (all(is.na(x))) NA_real_ else 100 * mean(x, na.rm = TRUE)
pal <- function(x, b, s) vapply(x, function(v) if (is.na(v)) NA_real_ else s[findInterval(v, b) + 1], 0)
q1 <- "mfs_ac1_physical_access_mkt_issues_sm"
d <- d %>% mutate(ac1 = sm_any(q1, c("aucun", "batiments_dangereux", "dangers_dommages", "nsp", "nspr")),
  ac2 = ifelse(is.na(.data[[q1]]), NA, .data[[paste0(q1, "/dangers_dommages")]] == 1), in1 = ifelse(is.na(.data[[q1]]), NA, .data[[paste0(q1, "/batiments_dangereux")]] == 1),
  ac3 = sm_any("mfs_ac3_physical_access_mkt_discrimination_sm", c("aucun", "nsp", "nspr")),
  ac4 = ifelse(is.na(mfs_ac4_physical_access_security_issues_yn), NA, mfs_ac4_physical_access_security_issues_yn == "oui"),
  af2 = sm_any("mfs_af2_financial_challenges_customers_sm", c("clients_aucun_probleme_financier", "nsp", "nspr")),
  af3 = ifelse(is.na(mfs_af3_price_forecasting_ability_yn), NA, mfs_af3_price_forecasting_ability_yn == "non"),
  re4 = sm_any("mfs_re4_shop_operational_difficulties_sm", c("aucun", "nsp", "nspr")),
  in2 = ifelse(is.na(mfs_in2_available_storage_facility_so), NA, mfs_in2_available_storage_facility_so %in% c("stockage_autre_installation", "stockage_domicile", "non_aucun", "autre")))
A_IN3 <- "mfs_in3_accepted_payment_modality_sm" %in% names(d) && any(!is.na(d$mfs_in3_accepted_payment_modality_sm))
d$in3 <- if (A_IN3) sm_any("mfs_in3_accepted_payment_modality_sm", c("especes_monnaie_locale", "especes_devises_etrangeres", "nsp", "nspr")) else NA
b <- d %>% group_by(across(all_of(G))) %>% summarise(across(c(ac1, ac2, ac4, af2, af3, re4, in1, in2, in3), part), ac3 = any(ac3 %in% TRUE), .groups = "drop") %>% mutate(
  AC = pal(ac1, c(5, 10, 25, 50), c(8, 6, 4, 2, 0)) + pal(ac2, c(5, 10, 25, 50), c(4, 3, 2, 1, 0)) + ifelse(ac3, 0, 2) + pal(ac4, c(5, 10, 20), c(3, 2, 1, 0)),
  AF23 = pal(af2, c(10, 25, 50), c(9, 6, 3, 0)) + pal(af3, c(10, 25, 50), c(6, 4, 2, 0)), RE4 = pal(re4, c(5, 10, 25, 50), c(12, 9, 6, 3, 0)),
  IN = pal(in1, c(5, 10, 25, 50), c(4, 3, 2, 1, 0)) + pal(in2, c(10, 25, 50), c(3, 2, 1, 0)) +
       if (A_IN3) vapply(in3, function(x) if (is.na(x)) NA_real_ else if (x > 75) 3 else if (x > 50) 2 else if (x > 25) 1 else 0, 0) else 0)
avc <- grep("_availability_market_item$", names(d), value = TRUE); VAL <- c(largement_disponible = 3, disponibilite_limitee = 2, totalement_indisponible = 0)
mode3 <- function(x) { x <- x[x %in% names(VAL)]; if (!length(x)) return(NA_real_); t <- table(x); top <- names(t)[t == max(t)]; unname(VAL[names(VAL)[names(VAL) %in% top][1]]) }
av <- d %>% group_by(across(all_of(G))) %>% summarise(across(all_of(avc), mode3), .groups = "drop") %>%
  mutate(AV = rowSums(across(all_of(avc)), na.rm = TRUE), AVmax = 3 * rowSums(!is.na(across(all_of(avc))))) %>% select(all_of(G), AV, AVmax)
pv <- grep("_price_item$", names(d), value = TRUE)
cmed <- d %>% group_by(across(all_of(G))) %>% summarise(across(all_of(pv), ~ median(.[. > 0], na.rm = TRUE)), .groups = "drop")
pv <- pv[vapply(pv, function(v) any(!is.na(cmed[[v]])), TRUE)]; nat <- vapply(pv, function(v) median(cmed[[v]], na.rm = TRUE), 0)
s_af1 <- function(r) ifelse(is.na(r), 0, ifelse(r > 1.5, -2, ifelse(r > 1.25, -1.5, ifelse(r > 1.1, -1, ifelse(r > 0.9, 0, ifelse(r > 0.75, 1, ifelse(r > 0.5, 1.5, 2)))))))
af1 <- cmed %>% mutate(s = rowSums(across(all_of(pv), ~ s_af1(. / nat[cur_column()]))), AF1 = (s + 2 * length(pv)) / (4 * length(pv)) * 12) %>% select(all_of(G), AF1)
st <- sub("_stock_duration_days_item$", "", grep("_stock_duration_days_item$", names(d), value = TRUE)); st <- st[paste0(st, "_restock_wait_days_item") %in% names(d)]
r1 <- d %>% select(all_of(G)); for (it in st) { x <- d[[paste0(it, "_stock_duration_days_item")]] - d[[paste0(it, "_restock_wait_days_item")]]; r1[[it]] <- ifelse(is.na(x), NA, ifelse(x > 3, 3, ifelse(x > 0, 2, ifelse(x == 0, 1, 0)))) }
r1 <- r1 %>% group_by(across(all_of(G))) %>% summarise(across(all_of(st), ~ if (all(is.na(.))) NA_real_ else median(., na.rm = TRUE)), .groups = "drop") %>%
  mutate(RE1 = rowSums(across(all_of(st)), na.rm = TRUE), RE1max = 3 * rowSums(!is.na(across(all_of(st))))) %>% select(all_of(G), RE1, RE1max)
cc <- grep("_supplier_unique_ctgy$", names(d), value = TRUE)
r3 <- d %>% group_by(across(all_of(G))) %>% summarise(across(all_of(cc), ~ if (all(is.na(.))) NA_real_ else 100 * mean(. == "oui", na.rm = TRUE)), .groups = "drop") %>%
  mutate(across(all_of(cc), ~ pal(., c(25, 50, 75), c(3, 2, 1, 0)))) %>% mutate(RE3 = rowSums(across(all_of(cc)), na.rm = TRUE), RE3max = 3 * rowSums(!is.na(across(all_of(cc))))) %>% select(all_of(G), RE3, RE3max)
moi <- b %>% left_join(av, by = G) %>% left_join(af1, by = G) %>% left_join(r1, by = G) %>% left_join(r3, by = G) %>% mutate(
  acc = AC / 17 * 25, dispo = AV / AVmax * 30, abord = (AF1 + AF23) / 27 * 15, resil = (RE1 + RE3 + RE4) / (RE1max + RE3max + 12) * 20,
  infra = IN / (if (A_IN3) 10 else 7) * 10, total = acc + dispo + abord + resil + infra,
  bas = (acc < 12.5) + (dispo < 15) + (abord < 7.5) + (resil < 10) + (infra < 5),
  classe = case_when(is.na(total) ~ "Données insuffisantes", total < 25 | bas >= 3 ~ "Problèmes graves", total < 50 | bas >= 2 ~ "Mauvaise fonctionnalité",
                     total > 80 & bas == 0 ~ "Fonctionnalité complète", TRUE ~ "Fonctionnalité limitée"))
source("scripts/mfs.R")
pipe <- suppressMessages(calculate_mfs(cd %>% mutate(admin3_label = "x"))) %>% ungroup()
jp <- inner_join(moi, pipe, by = G); e <- function(a, b) max(abs(a - b), na.rm = TRUE)
ecarts <- c(e(jp$acc, jp$mfs_accessibility_pillar_score), e(jp$dispo, jp$mfs_availability_pillar_score), e(jp$abord, jp$mfs_affordability_pillar_score),
            e(jp$resil, jp$mfs_resilience_pillar_score), e(jp$infra, jp$mfs_infrastructure_pillar_score), e(jp$total, jp$mfs_score))
chk("calcul independant = calculate_mfs() : 5 piliers et total", nrow(jp) == nrow(cer) && all(ecarts < 1e-9), paste("ecarts max :", paste(signif(ecarts, 2), collapse = " / ")))
chk("calcul independant = calculate_mfs() : classification", all(jp$classe == jp$functionality), paste(sum(jp$classe != jp$functionality), "difference(s)"))
sfm <- lire(AN, "Score de Fonctionnalité"); names(sfm)[7:13] <- c("acc", "dispo", "abord", "resil", "infra", "total", "classe")
ss <- sfm %>% filter(!is.na(Cercle)) %>% transmute(admin1_label = `Région`, admin2_label = Cercle, across(acc:total, num), classe)
js <- inner_join(pipe, ss, by = G)
chk("feuille Score de Fonctionnalite : cercles (piliers a l'unite, total en %)", nrow(js) == nrow(cer) &&
    all(js$acc == round(js$mfs_accessibility_pillar_score)) && all(js$dispo == round(js$mfs_availability_pillar_score)) && all(js$abord == round(js$mfs_affordability_pillar_score)) &&
    all(js$resil == round(js$mfs_resilience_pillar_score)) && all(js$infra == round(js$mfs_infrastructure_pillar_score)) &&
    all(abs(js$total - round(js$mfs_score / 100, 2)) < 1e-9) && all(js$classe == js$functionality))
nt <- sfm %>% filter(`Région` == "Ensemble des marchés évalués")
chk("feuille Score de Fonctionnalite : ligne nationale = medianes des cercles", nrow(nt) == 1 && num(nt$total) == round(median(pipe$mfs_score) / 100, 2) &&
    num(nt$acc) == round(median(pipe$mfs_accessibility_pillar_score)) && num(nt$dispo) == round(median(pipe$mfs_availability_pillar_score)))
fa <- lire(AN, "mfs_analysis")
f2 <- fa %>% filter(admin_level_aggregation == "admin2") %>% transmute(admin1_label, admin2_label, t = num(mfs_total_score))
f1 <- fa %>% filter(admin_level_aggregation == "admin1") %>% transmute(admin1_label, t = num(mfs_total_score))
chk("mfs_analysis : cercles et regions (mediane des cercles)", all(inner_join(f2, pipe, by = G) %>% with(t == round(mfs_score))) && nrow(f2) == nrow(cer) &&
    all(inner_join(f1, pipe %>% group_by(admin1_label) %>% summarise(m = round(median(mfs_score))), by = "admin1_label") %>% with(t == m)))
cat("  classes :", paste(names(table(pipe$functionality)), table(pipe$functionality), collapse = " ; "),
    "| medianes des piliers :", paste(round(c(median(jp$acc), median(jp$dispo), median(jp$abord), median(jp$resil), median(jp$infra)), 1), collapse = " / "), "\n")

##############################################################################################################
cat("\n== 4. Feuille « Analyse » ==\n")
a <- lire(AN, "Analyse", col_names = FALSE)
cda <- lire(DS, "clean_data", skip = 1)
sv <- lire(DS, "survey"); names(sv) <- tolower(names(sv)); ch <- lire(DS, "choices"); names(ch) <- tolower(names(ch))
typ <- setNames(sub("\\s.*$", "", sv$type), sv$name); lst <- setNames(sub("^select_(one|multiple)\\s+", "", sv$type), sv$name)
grp <- as.character(unlist(a[1, -(1:3)])); grp <- grp[!is.na(grp)]
grp_cercle <- sub("\n.*$", "", grp)   # en-tete « Cercle\n(Région) » : une colonne par cercle
chk("Analyse : une colonne par cercle evalue", setequal(grp_cercle, unique(cda$admin2_label)) && !anyDuplicated(grp_cercle), paste(length(grp), "colonnes de cercle"))
hdr_r <- which(grepl("^N=", a[[3]]) | (!is.na(a[[2]]) & a[[2]] %in% sv$name & is.na(a[[3]])))   # en-tete de bloc (N=0 : pas de « N= »)
sous <- function(j) if (j == 1) cda else cda[cda$admin2_label %in% grp_cercle[j - 1], ]
n_val <- 0; pb_val <- character(0); pb_opt <- character(0); pb_n <- 0; n_med <- 0; pb_med <- 0
for (h in hdr_r) {
  v <- a[[2]][h]; t <- typ[v]; fin <- if (any(hdr_r > h)) min(hdr_r[hdr_r > h]) - 1 else nrow(a)
  rows <- if (fin > h) (h + 1):fin else integer(0); rows <- rows[!is.na(a[[2]][rows]) | (t == "calculate" & seq_along(rows) == 1)]
  if (t == "calculate") {
    for (j in seq_len(length(grp) + 1)) { x <- num(sous(j)[[v]]); x <- x[!is.na(x)]; if (!length(x)) next
      n_med <- n_med + 1; s <- num(a[[2 + j]][h + 1]); if (is.na(s) || abs(s - median(x)) > 1e-6) pb_med <- pb_med + 1 }
    next
  }
  if (!t %in% c("select_one", "select_multiple")) next   # autres types : pas de controle des options
  codes <- ch$name[ch$list_name %in% lst[v]]
  for (r in rows) {
    o <- a[[2]][r]; if (!o %in% codes) { pb_opt <- c(pb_opt, paste0(o, " sous ", v)); next }
    for (j in seq_len(length(grp) + 1)) {
      x <- if (t == "select_multiple") num(sous(j)[[paste0(v, "/", o)]]) else sous(j)[[v]]
      x <- x[!is.na(x) & x != ""]; att <- if (!length(x)) NA else if (t == "select_multiple") mean(x == 1) else mean(x == o)
      s <- num(a[[2 + j]][r]); n_val <- n_val + 1
      if (!((is.na(att) && is.na(s)) || (!is.na(att) && !is.na(s) && abs(att - s) < 1e-9) || (!is.na(att) && att == 0 && is.na(s))))
        pb_val <- c(pb_val, paste0(v, "/", o, " [", c("Total", grp)[j], "] ", a[[2 + j]][r], " au lieu de ", signif(att, 4)))
      if (r == rows[1]) { nf <- num(sub("^[Nn]=", "", a[[2 + j]][h])); if (!is.na(nf) && nf != length(x)) pb_n <- pb_n + 1 }
    }
  }
}
chk("Analyse : chaque option sous sa question", !length(pb_opt), paste(length(hdr_r), "questions", if (length(pb_opt)) paste0("; ex. ", pb_opt[1]) else ""))
chk("Analyse : proportions recalculees (ensemble et cercles)", !length(pb_val), paste0(n_val - length(pb_val), "/", n_val, if (length(pb_val)) paste0(" ; ex. ", pb_val[1]) else ""))
chk("Analyse : effectifs N / n", pb_n == 0, paste(pb_n, "ecart(s)"))
chk("Analyse : medianes des prix (tous les prix releves)", pb_med == 0 && n_med > 0, paste0(n_med - pb_med, "/", n_med))

cat("\nBILAN :", sum(RES), "/", length(RES), "controles OK\n")
if (!all(RES)) quit(status = 1)
