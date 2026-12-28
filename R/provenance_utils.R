# provenance_utils.R
# Helpers for the manuscript provenance documents (docs/provenance/*.qmd).
# Those documents regenerate or copy every manuscript/SI figure into
# figures/manuscript/, recompute every number they can from pipeline outputs,
# and compare each number with the text currently in the Word draft, so a
# pipeline change shows exactly which figure files and sentences to update.

#' One row of the inputs table: path, size, modification time and md5
prov_file <- function(path, proj_root) {
  full <- file.path(proj_root, path)
  if (!file.exists(full)) {
    return(tibble::tibble(file = path, exists = FALSE, modified = NA_character_, md5 = NA_character_))
  }
  tibble::tibble(file = path, exists = TRUE,
                 modified = format(file.mtime(full), "%Y-%m-%d %H:%M"),
                 md5 = unname(tools::md5sum(full)))
}

#' Fail loudly when a required pipeline output is missing
prov_require <- function(paths, proj_root) {
  miss <- paths[!file.exists(file.path(proj_root, paths))]
  if (length(miss)) stop("Missing pipeline output(s): ", paste(miss, collapse = ", "),
                         ". Render R/probabilistic_risk_characterization.qmd first (AGENTS.md).", call. = FALSE)
  invisible(TRUE)
}

#' Save a manuscript figure (PNG 300 dpi) plus the data behind it (CSV)
prov_save_figure <- function(plot, name, data = NULL, width, height, proj_root, subdir = "main") {
  dir <- file.path(proj_root, "figures", "manuscript", subdir)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  png <- file.path(dir, paste0(name, ".png"))
  ggplot2::ggsave(png, plot, width = width, height = height, dpi = 300, device = ragg::agg_png)
  if (!is.null(data)) utils::write.csv(data, file.path(dir, paste0(name, "_data.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  invisible(png)
}

#' Copy a figure the pipeline already writes into figures/manuscript/<subdir>/
prov_copy_figure <- function(src, name, proj_root, subdir = "si") {
  dir <- file.path(proj_root, "figures", "manuscript", subdir)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dst <- file.path(dir, paste0(name, ".png"))
  ok <- file.copy(file.path(proj_root, src), dst, overwrite = TRUE)
  if (!ok) stop("Could not copy ", src, call. = FALSE)
  invisible(dst)
}

#' A number check: the value now (formatted as in the manuscript) vs the draft
#'
#' `draft` is the string currently in the Word draft (a snapshot typed into the
#' provenance document); `now` is formatted from pipeline outputs. `status` is
#' "match" when the strings agree after removing spaces and unifying minus signs.
prov_check <- function(item, now, draft, source) {
  norm <- function(x) gsub("[−–]", "-", gsub("\\s", "", x))
  tibble::tibble(item = item, now = now, draft = draft,
                 status = ifelse(is.na(draft), "not in draft", ifelse(norm(now) == norm(draft), "match", "UPDATE")),
                 source = source)
}

#' Render a check table with mismatches highlighted
prov_kable <- function(tbl, caption = NULL) {
  tbl$status <- ifelse(tbl$status == "UPDATE", "**UPDATE**", tbl$status)
  # "$" in source paths (json: a$b) would otherwise be read as LaTeX math by pandoc.
  tbl[] <- lapply(tbl, function(x) if (is.character(x)) gsub("$", "\\$", x, fixed = TRUE) else x)
  knitr::kable(tbl, caption = caption, col.names = c("Quantity", "Value now", "Value in draft", "Status", "Source"))
}

# Number formats used in the manuscript.
fmt_sig <- function(x, n = 2) formatC(signif(x, n), format = "fg", big.mark = ",")
fmt_d <- function(x, d = 2) sub("^-", "−", sprintf(paste0("%.", d, "f"), x))
fmt_int <- function(x) formatC(round(x), format = "d", big.mark = ",")
