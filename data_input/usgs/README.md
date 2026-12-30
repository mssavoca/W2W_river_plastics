# USGS discharge cache for manuscript Figure 5

The public-domain USGS National Water Information System records were retrieved on 2026-12-28 with `dataRetrieval`. Parameter `00060` is discharge in cubic feet per second. The analysis converts it to cubic metres per second using `0.0283168` and runs from these files offline.

| River | Gauge | Unit-value file suffix | Unit-value coverage (inclusive, Pacific time) |
| --- | --- | --- | --- |
| San Lorenzo | `11161000` | `SanLorenzo` | 2023-12-24 through 2024-01-09 |
| Pajaro | `11159500` | `Pajaro` | 2024-01-16 through 2024-01-30 |
| Salinas | `11152500` | `Salinas` | 2024-01-30 through 2024-02-15 |
| Carmel | `11143250` | `Carmel` | 2024-01-26 through 2024-02-15 |

`uv_*.csv` contains nominal 15-minute unit values with a local timestamp and explicit UTC offset. All 6,625 unit values have qualifier `A` (approved). Each `dv_*.csv` contains 732 daily mean values from 2023-09-01 through 2025-09-01 inclusive. The daily values are approved and 44 also carry the estimated flag (`A e` in the CSV), with 2 at San Lorenzo, 4 at Pajaro, and 38 at Salinas. The calculation retains these values.

The pipeline averages the unit values available in each hour and treats the resulting mean as representative of that hour. Hours without readings stay missing. The Carmel missing-hour sensitivity uses the larger of the two adjacent hourly means and reports the potential addition to the observed-hours total. The daily-flow percentile uses all 732 days per gauge, as in `Util_MSS.R`. First daily exceedances are searched from 2023-11-01 through 2024-05-31, and first hourly runs are searched within the cached windows. The percentage of season discharge in each window uses daily means for both numerator and denominator, with 86,400 seconds per day.

Run `Rscript R/storm_flux.R` from the repository root to regenerate the five tables and the two figures with their source CSVs. Figure panel A shows daily gauge flow, sample concentration by depth, and the hard-coded window. Panel B shows hourly gauge flow in blue, cumulative particles in solid maroon, and the date-cluster percentile limits in dashed maroon. The intervals hold the measured water volumes fixed and reflect uncertainty from resampling the sampled concentration dates.

## Hourly records for the revision

`hourly_{SanLorenzo,Pajaro,Salinas,Carmel}.csv` hold hourly mean discharge (`flow_cfs`, cubic feet per second) and the number of readings per hour for the same four gauges, retrieved from USGS on 2026-12-29. Timestamps carry the UTC offset. They cover November to May of both seasons; `R/flux_scenarios.R` uses them to find the high-flow periods and calculate flux. Gaps are filled with daily means (819 hours for the Salinas in season 1, 1,234 in season 2, and 4 for the Carmel in season 1).
