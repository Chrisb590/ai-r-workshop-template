# Plan

How did the round goby records of the USGS NAS database change over time?

## 1. Download the raw data: done

```r
download_data(
  url = "https://insileco-workshop.s3.ca-central-1.amazonaws.com/ai-r-workshop/round_goby_occurrences.csv",
  path = "data-raw/occurrences.csv"
)
```

## 2. Clean the occurrences: done

```r
clean_occurrences(
  occurrences,
  exclude_status = c("failed", "extirpated", "eradicated")
)
```

| Rule | Removed | Records left |
| --- | --- | --- |
| Dates | 0 | 13,626 |
| Provinces | 0 | 13,626 |
| Excluded statuses | 1 | 13,625 |
| Duplicates | 567 | 13,058 |

The 18 records with no watershed are kept: they are in the St. Lawrence estuary, which HydroBASINS treats as sea.

Check:

```r
message("Missing month: ", sum(is.na(occurrences$month)))
```

Missing month: 124 (the year-only dates left after cleaning).

```r
message("January records: ", sum(occurrences$month == 1, na.rm = TRUE))
```

January records: 26. If it were 150, the year-only dates were counted as January.

## 3. Analyse

```r
records <- summarise_records(occurrences)
readr::write_csv(records, "outputs/records.csv")
```

One row per year, status and record type found: `year`, `status`, `record_type`, `records`. 177 rows; the records add up to 13,058.

- [x] Number of records per year.
- [x] Where they come from: `status` and `record_type`.
- [x] Number of watersheds (`hybas_id`) covered over time.

```r
spread <- summarise_spread(occurrences)
readr::write_csv(spread, "outputs/spread.csv")
```

One row per year, ordered by time: `year`, `new_watersheds` (first reached that year, 0 when none), `watersheds` (reached so far). 37 rows, every year from 1990 to 2026 (1991 and 1992 have no records); 208 watersheds in total. The 18 records with no watershed (and any with no year) are not used, and their number is reported.

```r
parameters <- fit_spread(spread)
readr::write_csv(parameters, "outputs/parameters.csv")
```

Logistic curve of `watersheds` against `year` (`nls()` with `SSlogis()`, as in the exercise sheet). One row per parameter: `parameter`, `estimate`, `std_error`. asym ≈ 207 watersheds, xmid ≈ 2006.6, scal ≈ 5.3 years.

## 4. Plot and save the figure to `outputs/`: done

```r
spread_plot <- plot_spread(spread, parameters)
ggplot2::ggsave("outputs/spread.png", spread_plot, width = 6, height = 4)
```

Points: watersheds reached so far, each year. Line: the fitted curve `asym / (1 + exp((xmid - year) / scal))`, computed at each year.

```r
spread_map <- map_spread(occurrences, by_years = c(1995, 2005, 2015, 2026))
ggplot2::ggsave("outputs/map.png", spread_map, width = 8, height = 6)
```

One panel per year of `by_years`, each with every record up to that year. No basemap (it would need a new package). Records in no panel (after 2026, or no year): 0. `by_years` and `outputs/map.png` as in the exercise sheet.

## 5. Render the manuscript draft
