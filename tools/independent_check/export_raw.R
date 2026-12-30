args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: Rscript tools/independent_check/export_raw.R OUTPUT_DIR")
# Some text (the micro sign in size_class) is stored as unmarked Latin-1. Without this conversion, writing it
# in a UTF-8 session truncates the row, so any warning here is treated as an error.
options(warn = 2)
to_utf8 <- function(x) {
  if (!is.character(x)) return(x)
  bad <- !is.na(x) & !validUTF8(x)
  x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8")
  enc2utf8(x)
}
dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
for (stem in c("Part_dets_comb", "Part_dets_summ_final")) {
  raw <- readRDS(file.path("data_input", paste0(stem, ".rds")))
  raw[] <- lapply(raw, to_utf8)
  write.csv(raw, file.path(args[1], paste0(stem, ".csv")), row.names = FALSE,
            fileEncoding = "UTF-8", na = "")
}
