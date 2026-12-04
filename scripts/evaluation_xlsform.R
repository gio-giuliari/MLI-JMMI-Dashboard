################################################################################
# ICSM MALI - RECALCUL DES CHAMPS "CALCULATE" DE L'OUTIL KOBO (prix normalises)
################################################################################
# create_clean_data() applique les corrections du journal champ par champ mais ne re-execute pas les
# formules "calculate" de l'outil : <article>_price_item garderait la valeur calculee par Kobo a la
# collecte. Les fonctions ci-dessous reevaluent les formules de l'outil lui-meme, en vectoriel, sur les
# donnees corrigees.
# L'outil Mali enchaine plusieurs champs calcules : MLI_<article>_conversion_<unite>_nt (poids, litres,
# pieces ou boites de l'unite declaree) -> <article>_price_item (prix ramene a l'unite standard). Toute la
# chaine en amont de chaque _price_item est recalculee, dans l'ordre des dependances.
# Traducteur : version vectorielle de celui des tests avant deploiement (06.scripts/ICSM_2026_outil_tests_
# deploiement.R) - sous-ensemble ODK utilise par l'outil : ${var}, if(), selected(), count-selected(),
# not(), and/or, = != < > <= >=, + - * div mod, concat(), coalesce(), int(), round(), number(),
# jr:choice-name(), '' (vide).
# Remplace translate_xlsform_formula()/recompute_price_items() du tableau de bord RCA, qui ne
# connaissaient que ${}, div, = et if().
################################################################################

xf_translate <- function(x) {
  x <- gsub("jr:choice-name\\(\\s*\\$\\{([A-Za-z0-9_]+)\\}\\s*,\\s*'[^']*'\\s*\\)", "xf_raw(\"\\1\")", x, perl = TRUE)
  # comparaison a la chaine vide : en XPath, une reponse vide est egale a '' (vrai), ce que NA == NA ne donne pas
  x <- gsub("\\$\\{([A-Za-z0-9_]+)\\}\\s*!=\\s*''", "!is.na(xf_raw(\"\\1\"))", x, perl = TRUE)
  x <- gsub("\\$\\{([A-Za-z0-9_]+)\\}\\s*=\\s*''", "is.na(xf_raw(\"\\1\"))", x, perl = TRUE)
  lit <- regmatches(x, gregexpr("'[^']*'", x))[[1]]
  for (k in seq_along(lit)) x <- sub(lit[k], sprintf("__L%d__", k), x, fixed = TRUE)
  x <- gsub("count-selected\\(\\s*\\$\\{([A-Za-z0-9_]+)\\}\\s*\\)", "xf_cntsel(xf_raw(\"\\1\"))", x, perl = TRUE)
  x <- gsub("selected\\(\\s*\\$\\{([A-Za-z0-9_]+)\\}", "xf_sel(xf_raw(\"\\1\")", x, perl = TRUE)
  x <- gsub("\\$\\{([A-Za-z0-9_]+)\\}", "xf_v(\"\\1\")", x, perl = TRUE)
  x <- gsub("\\bif\\(", "xf_if(", x, perl = TRUE)
  x <- gsub("\\bnot\\(", "!(", x, perl = TRUE)
  x <- gsub("\\bconcat\\(", "xf_cc(", x, perl = TRUE)
  x <- gsub("\\bcoalesce\\(", "xf_coalesce(", x, perl = TRUE)
  x <- gsub("\\bint\\(", "trunc(", x, perl = TRUE)
  x <- gsub("\\bnumber\\(", "xf_num(", x, perl = TRUE)
  x <- gsub("\\s+div\\s+", " / ", x, perl = TRUE)
  x <- gsub("\\s+mod\\s+", " %% ", x, perl = TRUE)
  x <- gsub("\\band\\b", "&", x, perl = TRUE)
  x <- gsub("\\bor\\b", "|", x, perl = TRUE)
  x <- gsub("(?<![<>!=])=(?!=)", "==", x, perl = TRUE)
  for (k in rev(seq_along(lit))) {
    rep_ <- if (lit[k] == "''") "NA" else lit[k]
    x <- sub(sprintf("__L%d__", k), rep_, x, fixed = TRUE)
  }
  x
}

# environnement d'evaluation : fonctions xf_* qui lisent les colonnes de .df (un data frame)
xf_make_env <- function(df, num_fields = character(0)) {
  e <- new.env(parent = baseenv())
  e$.df <- df; e$.n <- nrow(df); e$.num <- num_fields
  e$xf_raw <- function(nm) {
    x <- e$.df[[nm]]
    if (is.null(x)) return(rep(NA_character_, e$.n))
    x <- as.character(x); x[!is.na(x) & x == ""] <- NA_character_; x
  }
  e$xf_num <- function(x) suppressWarnings(as.numeric(x))
  # valeur d'une variable : toujours numerique pour les questions integer/decimal et les champs calcules de la
  # chaine (une valeur non numerique isolee devient NA au lieu de faire passer toute la colonne en texte) ;
  # pour les autres (choix), numerique si toutes les valeurs non vides le sont, sinon texte
  e$xf_v <- function(nm) {
    x <- e$xf_raw(nm); y <- suppressWarnings(as.numeric(x))
    if (nm %in% e$.num || all(is.na(y) == is.na(x))) y else x
  }
  # if() XPath : une condition vide/inevaluable vaut faux (comparaison avec une reponse vide)
  e$xf_if <- function(cond, a, b) {
    n <- e$.n; cond <- rep_len(as.logical(cond), n); cond[is.na(cond)] <- FALSE
    a <- rep_len(a, n); b <- rep_len(b, n)
    out <- b; out[cond] <- a[cond]; out
  }
  e$xf_sel <- function(a, b) {
    a <- rep_len(as.character(a), e$.n); a[is.na(a)] <- ""
    vapply(strsplit(a, " ", fixed = TRUE), function(z) as.character(b) %in% z, logical(1))
  }
  e$xf_cntsel <- function(a) {
    a <- rep_len(as.character(a), e$.n); a[is.na(a)] <- ""
    vapply(strsplit(a, " ", fixed = TRUE), function(z) sum(nzchar(z)), integer(1))
  }
  e$xf_cc <- function(...) {
    parts <- lapply(list(...), function(z) { z <- rep_len(as.character(z), e$.n); z[is.na(z)] <- ""; z })
    do.call(paste0, parts)
  }
  e$xf_coalesce <- function(a, b) { a <- rep_len(a, e$.n); b <- rep_len(b, e$.n); ifelse(is.na(a) | a == "", b, a) }
  e
}

# variables referencees par une formule
xf_vars <- function(formula) str_remove_all(unlist(str_extract_all(formula, "\\$\\{\\w+\\}")), "[${}]")

# evalue une formule sur tout le data frame ; NA partout si une variable referencee manque (l'appelant,
# recompute_price_items(), verifie avant et garde alors la valeur Kobo)
xf_eval <- function(df, formula, num_fields = character(0)) {
  if (is.na(formula) || !nzchar(formula)) return(rep(NA_real_, nrow(df)))
  if (length(setdiff(xf_vars(formula), colnames(df))) > 0) return(rep(NA_real_, nrow(df)))
  res <- eval(parse(text = xf_translate(formula)), envir = xf_make_env(df, num_fields))
  res <- rep_len(res, nrow(df))
  if (is.logical(res)) res <- as.numeric(res)
  y <- suppressWarnings(as.numeric(res))
  y[is.nan(y) | is.infinite(y)] <- NA_real_
  y
}

empty_price_recalc_log <- function() {
  tibble(uuid = character(0), question = character(0), old_value = character(0),
         change_type = character(0), new_value = character(0), issue = character(0),
         comment = character(0))
}

# une seule ligne de journal par uuid dont la valeur a reellement change (comparaison numerique a 1e-6
# pres : l'export Kobo garde toutes les decimales, sans arrondi a l'affichage)
log_recalculated_field <- function(df, fname, new_vals) {
  old_num <- suppressWarnings(as.numeric(as.character(df[[fname]])))
  changed <- (is.na(old_num) != is.na(new_vals)) |
    (!is.na(old_num) & !is.na(new_vals) & abs(old_num - new_vals) > 1e-6)
  if (!any(changed)) return(empty_price_recalc_log())
  tibble(uuid = df$uuid[changed], question = fname, old_value = as.character(df[[fname]])[changed],
         change_type = "change_response", new_value = as.character(new_vals[changed]),
         issue = paste0("Valeur recalculee automatiquement (champ \"calculate\" de l'outil kobo) suite a ",
                        "une modification d'une des variables source du bloc prix"),
         comment = NA_character_)
}

# champs calcules en amont des <article>_price_item, dans l'ordre d'evaluation (dependances d'abord)
get_price_calc_chain <- function(kobo_survey) {
  calc <- kobo_survey %>% filter(type == "calculate", !is.na(calculation))
  refs <- setNames(lapply(calc$calculation, function(f) str_remove_all(unlist(str_extract_all(f, "\\$\\{\\w+\\}")), "[${}]")),
                   calc$name)
  need <- calc$name[str_ends(calc$name, "_price_item")]
  repeat {
    add <- setdiff(intersect(unlist(refs[need]), calc$name), need)
    if (length(add) == 0) break
    need <- c(need, add)
  }
  ordered <- character(0); left <- need
  while (length(left) > 0) {
    ready <- left[vapply(left, function(nm) all(setdiff(intersect(refs[[nm]], need), nm) %in% ordered), logical(1))]
    if (length(ready) == 0) stop("Dependance circulaire entre champs calcules : ", paste(left, collapse = ", "))
    ordered <- c(ordered, ready); left <- setdiff(left, ready)
  }
  calc[match(ordered, calc$name), c("name", "calculation")]
}

# noms des champs ecrases par recompute_price_items() - exclus de create_clean_data() par 2_nettoyage_final.R
get_calculated_price_field_names <- function(kobo_survey) get_price_calc_chain(kobo_survey)$name

# recalcule toute la chaine ; renvoie list(df = ..., log = ...)
# - les intermediaires absents de l'export (ex. MLI_<article>_conversion_*_nt retire de l'export) sont calcules
#   dans une copie de travail, utilises par la suite de la chaine, puis non ajoutes aux donnees ;
# - si une variable SOURCE (question) manque dans l'export, le champ concerne n'est PAS recalcule : la valeur
#   calculee par Kobo est gardee et un avertissement nomme le champ et la variable manquante (au lieu de vider
#   toute la colonne de prix sans erreur).
recompute_price_items <- function(df, kobo_survey) {
  chain <- get_price_calc_chain(kobo_survey)
  if (nrow(chain) == 0) return(list(df = df, log = empty_price_recalc_log()))
  num_fields <- c(kobo_survey$name[kobo_survey$type %in% c("integer", "decimal")], chain$name)
  recalc_log <- empty_price_recalc_log()
  work <- df
  non_recalcules <- character(0)
  for (i in seq_len(nrow(chain))) {
    fname <- chain$name[i]
    manquantes <- setdiff(xf_vars(chain$calculation[i]), colnames(work))
    if (length(manquantes) > 0) {
      non_recalcules <- c(non_recalcules, paste0(fname, " (", paste(manquantes, collapse = ", "), " absente(s) de l'export)"))
      next   # work garde la valeur Kobo de fname si elle existe ; sinon ses dependants seront signales a leur tour
    }
    new_vals <- xf_eval(work, chain$calculation[i], num_fields)
    if (fname %in% colnames(df)) recalc_log <- bind_rows(recalc_log, log_recalculated_field(work, fname, new_vals))
    work[[fname]] <- new_vals
  }
  if (length(non_recalcules) > 0) {
    msg <- paste0("ATTENTION : ", length(non_recalcules), " champ(s) calcule(s) NON recalcule(s) - valeur Kobo gardee : ",
                  paste(head(non_recalcules, 10), collapse = " ; "), if (length(non_recalcules) > 10) " ; ..." else "")
    cat("--> ", msg, "\n", sep = "")
    warning(msg, call. = FALSE)
  }
  champs <- intersect(chain$name, colnames(df))
  df[champs] <- work[champs]
  list(df = df, log = recalc_log)
}
