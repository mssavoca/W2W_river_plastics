# Adapt the checked-in Figure 5 discharge series to the first-draft scripts.
source("R/storm_flux.R", local = TRUE)

read_legacy_usgs <- function(cache = "data_input/usgs") {
  windows <- storm_windows()
  gauges <- lapply(seq_len(nrow(windows)), function(i) read_storm_gauge(windows[i, ], cache))
  daily <- lapply(gauges, function(gauge) {
    dplyr::select(gauge$daily, date, Flow_cfps = flow_cfs, Flow_cd = qualifier, river)
  })
  units <- lapply(gauges, function(gauge) {
    dplyr::select(gauge$unit, site_no, date_time = time, Flow_cfs = flow_cfs,
      Flow_m3s = flow_m3s)
  })
  names(units) <- gsub(" ", "", windows$river, fixed = TRUE)
  combined <- Map(function(unit, river) dplyr::mutate(unit, river = .env$river),
                  units, windows$river)
  list(daily = dplyr::bind_rows(daily), unit = dplyr::bind_rows(combined),
       units_by_river = units)
}
