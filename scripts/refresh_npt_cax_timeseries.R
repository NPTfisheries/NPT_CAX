# ------------------------
# Author(s): Mike Ackerman
# Purpose: Retrieve and cache NPT CAX records and TimeSeriesIDs
# 
# Created Date: December 18, 2026
#   Last Modified: 
#
# Notes: 

# clear environment
rm(list = ls())

# load necessary packages
library(tidyverse)
library(here)
library(rCAX)

# list of CAX high-level indicators tables
hli_names = c("NOSA", "SAR", "PNI", "PreSmolt", "JuvOut", "RperS")

# retrieve current records submitted by NPT
npt_cax = set_names(hli_names) %>%
  map(~ rcax_hli(
    hli = .x,
    flist = list(submitagency = "NPT"),
    qlist = list(limit = 10000),
    tabletype = "base"
  ))

# distinguish returned records from no-data responses
cax_inventory = imap_dfr(npt_cax, function(df, hli) {
  tibble(
    HLI = hli,
    status = case_when(
      is.data.frame(df) ~ "Retrieved",
      is.character(df) && length(df) == 1 && str_starts(df, "No data were returned") ~ "No Data Returned",
      TRUE ~ "Unexpected Response"
    ),
    n_records = if (is.data.frame(df)) nrow(df) else NA_integer_,
    n_timeseries = if (is.data.frame(df) && "timeseriesid" %in% names(df)) {
      n_distinct(df$timeseriesid, na.rm = TRUE)
    } else {
      NA_integer_
    }
  )
})
print(cax_inventory)

# check for unexpected responses or potentially truncated retrievals
stopifnot(!any(cax_inventory$status == "Unexpected response"), !any(cax_inventory$n_records >= 10000, na.rm = TRUE))

# retain tables containing records
npt_cax_tbls = keep(npt_cax, is.data.frame)

# confirm required identifier fields and submitting agency
walk(npt_cax_tbls, function(df) {
  stopifnot(
    all(c("timeseriesid", "submitagency") %in% names(df)),
    all(df$submitagency == "NPT"),
    !anyNA(df$timeseriesid)
  )
})

# common time-series metadata
ts_fields = c(
  "timeseriesid",
  "submitagency",
  "commonname",
  "run",
  "recoverydomain",
  "esudps",
  "majorpopgroup",
  "popid",
  "commonpopname",
  "methodnumber",
  "metacomments"
)

# compile agency-wide TimeSeriesID inventory
npt_cax_timeseries = imap_dfr(npt_cax_tbls, function(df, hli) {
   df %>%
    select(any_of(ts_fields)) %>%
    mutate(across(everything(), as.character)) %>%
    distinct() %>%
    mutate(HLI = hli, .before = 1)
}) %>%
  rename(TimeSeriesID = timeseriesid) %>%
  mutate(TimeSeriesID = as.integer(TimeSeriesID)) %>%
  arrange(HLI, TimeSeriesID)

# QC: TimeSeriesIDs shared across HLIs
ts_overlap = npt_cax_timeseries %>%
  distinct(HLI, TimeSeriesID) %>%
  count(TimeSeriesID) %>%
  filter(n > 1)

# QC: TimeSeriesIDs associated with differing metadata
ts_metadata_qc = npt_cax_timeseries %>%
  count(HLI, TimeSeriesID) %>%
  filter(n > 1)

print(ts_overlap)
print(ts_metadata_qc)

stopifnot(!anyNA(npt_cax_timeseries$TimeSeriesID))

# cache results and save lookup
timestamp  = format(Sys.time(), "%Y%m%d_%H%M")
cache_dir  = here("data", "cache", "CAX")
lookup_dir = here("data", "lookups")

# cache complete retrieval, including no-data responses
saveRDS(npt_cax, file.path(cache_dir, paste0("npt_all_hli_", timestamp, ".rds")))

# save current NPT TimeSeriesID lookup
write_csv(npt_cax_timeseries, file.path(lookup_dir, "npt_cax_timeseries.csv"))

### END SCRIPT