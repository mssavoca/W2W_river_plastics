# compare_pipeline_runs.R
# Compare two exports of data_output/psd_rescaling_params.json (e.g. before and
# after a PSSDplusplus update) and print/write a table of risk, exposure and
# slope values with the fold change.
#
# Usage (from the project root):
#   Rscript tools/compare_pipeline_runs.R data_output/baseline_pssd036/psd_rescaling_params.json \
#           data_output/psd_rescaling_params.json [out.csv]

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("usage: compare_pipeline_runs.R old.json new.json [out.csv]")
old <- jsonlite::read_json(args[1], simplifyVector = TRUE)
new <- jsonlite::read_json(args[2], simplifyVector = TRUE)

rq_rows <- function(P, run) {
  one <- function(block, scope) {
    if (is.null(block)) return(NULL)
    do.call(rbind, lapply(names(block), function(erm) {
      b <- block[[erm]]
      data.frame(run = run, scope = scope, quantity = erm,
                 RQ_p50 = b$RQ_p50, RQ_p95 = b$RQ_p95, P_exceed = b$P_exceed)
    }))
  }
  rbind(one(P$risk_headline, "Rivers (river-specific slopes, headline)"),
        one(P$risk_pooled_slope, "Rivers (pooled slope)"),
        do.call(rbind, lapply(names(P$risk_by_river), function(r) one(P$risk_by_river[[r]], r))))
}
rq <- merge(rq_rows(old, "old"), rq_rows(new, "new"), by = c("scope", "quantity"), suffixes = c("_old", "_new"))
rq <- rq[, setdiff(names(rq), c("run_old", "run_new"))]
rq$RQ_p50_fold <- rq$RQ_p50_new / rq$RQ_p50_old
rq$P_exceed_change <- rq$P_exceed_new - rq$P_exceed_old

val <- function(P, path) {
  x <- P
  for (k in strsplit(path, "$", fixed = TRUE)[[1]]) x <- x[[k]]
  if (is.null(x)) NA_real_ else as.numeric(x)[if (length(x) == 3) 2 else 1]
}
paths <- c("meta$pssdplusplus_version", "meta$run_budget", "meta$n_boot",
           "pooled$a_diff", "fragment$a_diff", "fiber$a_diff", "fiber$n_window",
           "rescaling$C_W1_river$median_L", "rescaling$C_W1_pooled$median_L", "rescaling$CF_pooled",
           "eed_river_q50_median_L")
other <- data.frame(quantity = paths,
                    old = vapply(paths, function(p) { v <- tryCatch(val(old, p), warning = function(w) NA); format(if (is.na(v)) tryCatch(Reduce(`[[`, strsplit(p, "$", fixed = TRUE)[[1]], old), error = function(e) NA) else signif(v, 4)) }, ""),
                    new = vapply(paths, function(p) { v <- tryCatch(val(new, p), warning = function(w) NA); format(if (is.na(v)) tryCatch(Reduce(`[[`, strsplit(p, "$", fixed = TRUE)[[1]], new), error = function(e) NA) else signif(v, 4)) }, ""),
                    row.names = NULL)

options(width = 200)
cat("\n== Risk quotients (HC5) ==\n")
num <- vapply(rq, is.numeric, logical(1))
rq_print <- rq; rq_print[num] <- lapply(rq[num], signif, 3)
print(rq_print[order(rq_print$quantity, rq_print$scope), ], row.names = FALSE)
cat("\n== Run metadata, slopes and exposure ==\n")
print(other, row.names = FALSE)
hc5 <- function(P, run) {
  s <- P$fd_alignment$shape
  if (is.null(s)) return(NULL)
  data.frame(scope = paste(s$Matrix, "-", s$Alignment), FD_HC5 = s$`FD HC5 (/L)`, TT_HC5 = s$`TT HC5 (/L)`)
}
h <- merge(hc5(old), hc5(new), by = "scope", suffixes = c("_old", "_new"))
if (nrow(h)) {
  h$FD_HC5_fold <- h$FD_HC5_new / h$FD_HC5_old; h$TT_HC5_fold <- h$TT_HC5_new / h$TT_HC5_old
  cat("\n== HC5 (particles/L, median of the hazard distribution; pooled-slope alignments) ==\n")
  h[-1] <- lapply(h[-1], signif, 3); print(h, row.names = FALSE)
}
mc <- function(P) P$fd_alignment$mouth_coverage
for (env in c("Freshwater", "Marine")) {
  o <- mc(old)[[env]]; n <- mc(new)[[env]]
  if (!is.null(o) && !is.null(n))
    cat(sprintf("\n%s Food Dilution: records excluded (no mouth size) %s -> %s of %s -> %s; species excluded: %s -> %s\n", env,
                o$n_excluded_fd, n$n_excluded_fd, o$n_records, n$n_records,
                paste(o$species_excluded_fd, collapse = ", "), paste(n$species_excluded_fd, collapse = ", ")))
}
if (length(args) >= 3) utils::write.csv(rq, args[3], row.names = FALSE)
