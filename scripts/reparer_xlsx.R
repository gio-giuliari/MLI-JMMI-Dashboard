################################################################################
# ICSM MALI - REPARATION D'UN CLASSEUR XLSX ECRIT PAR openxlsx2 (commentaires « threaded »)
################################################################################
# Les feuilles survey/choices de l'outil Kobo portent des commentaires « threaded » (fils de discussion Excel).
# Quand openxlsx2 recharge puis reenregistre le classeur (analyse mensuelle : wb_load() du classeur nettoye),
# il DECLARE ces parties dans [Content_Types].xml sans ecrire la partie « persons » qu'Excel exige : Excel refuse
# alors d'ouvrir le fichier (meme en mode reparation). strip_threaded_comments() retire les fils de discussion
# (parties xl/threadedComments, declarations et relations) et garde les notes classiques (comments*.xml + vml).
# Appelee juste apres wb_save() dans 3_analyse_mensuelle.R ; sans effet sur un classeur sans fils de discussion.
################################################################################
strip_threaded_comments <- function(path) {
  files <- utils::unzip(path, list = TRUE)$Name
  if (!any(grepl("^xl/threadedComments/", files))) return(invisible(FALSE))
  d <- file.path(tempdir(), paste0("xlsx_fix_", as.integer(Sys.time())))
  unlink(d, recursive = TRUE); dir.create(d)
  utils::unzip(path, exdir = d)
  unlink(file.path(d, "xl", "threadedComments"), recursive = TRUE)
  ct_path <- file.path(d, "[Content_Types].xml")
  ct <- paste(readLines(ct_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  ct <- gsub("<Override[^>]*threadedComment[^>]*/>", "", ct)
  ct <- gsub("<Override[^>]*/persons/[^>]*/>|<Override[^>]*person[^>]*/>", "", ct)
  writeLines(ct, ct_path, useBytes = TRUE)
  for (r in list.files(file.path(d, "xl"), pattern = "\\.rels$", recursive = TRUE, full.names = TRUE, all.files = TRUE)) {
    x <- paste(readLines(r, warn = FALSE, encoding = "UTF-8"), collapse = "")
    y <- gsub("<Relationship[^>]*(threadedComment|/person)[^>]*/>", "", x)
    if (!identical(x, y)) writeLines(y, r, useBytes = TRUE)
  }
  fl <- list.files(d, recursive = TRUE, all.files = TRUE)
  fl <- c("[Content_Types].xml", setdiff(fl, "[Content_Types].xml"))
  tmp <- paste0(path, ".tmp.zip")
  if (file.exists(tmp)) file.remove(tmp)
  zip::zip(normalizePath(tmp, mustWork = FALSE), files = fl, root = d)
  file.copy(tmp, path, overwrite = TRUE); file.remove(tmp)
  unlink(d, recursive = TRUE)
  invisible(TRUE)
}
