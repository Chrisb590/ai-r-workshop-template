# Run the whole analysis, from raw data to the manuscript draft.
# Run from the project root: source("analysis/run.R")

devtools::load_all()

# 1. Download the raw data into data-raw/
download_data(
  url = "https://insileco-workshop.s3.ca-central-1.amazonaws.com/ai-r-workshop/round_goby_occurrences.csv",
  path = "data-raw/occurrences.csv"
)


# 2. Clean the occurrences
# Every column is read as text, so codes such as hybas_id and key stay text,
# except the coordinates, which are numbers.
occurrences <- readr::read_csv(
  "data-raw/occurrences.csv",
  col_types = readr::cols(
    .default = readr::col_character(),
    decimalLatitude = readr::col_double(),
    decimalLongitude = readr::col_double()
  )
)
occurrences <- clean_occurrences(
  occurrences,
  exclude_status = c("failed", "extirpated", "eradicated")
)

# Check: records with a missing month in the cleaned records
message("Missing month: ", sum(is.na(occurrences$month)))

# Check: January should have 26 records; 150 would mean the year-only dates
# were counted as January
message("January records: ", sum(occurrences$month == 1, na.rm = TRUE))


# 3. Analyse
records <- summarise_records(occurrences)

# Check: the summary accounts for every cleaned record
message("Records in the summary: ", sum(records$records), " of ", nrow(occurrences))

readr::write_csv(records, "outputs/records.csv")

spread <- summarise_spread(occurrences)

# Check: the watersheds reached by the last year are all the distinct
# watersheds in the cleaned records
message(
  "Watersheds in the cleaned records: ",
  length(unique(occurrences$hybas_id[!is.na(occurrences$hybas_id)])),
  "; reached by the last year: ", spread$watersheds[nrow(spread)]
)

readr::write_csv(spread, "outputs/spread.csv")

parameters <- fit_spread(spread)
readr::write_csv(parameters, "outputs/parameters.csv")


# 4. Plot, and save the figure to outputs/
spread_plot <- plot_spread(spread, parameters)
ggplot2::ggsave("outputs/spread.png", spread_plot, width = 6, height = 4)

spread_map <- map_spread(occurrences, by_years = c(1995, 2005, 2015, 2026))
ggplot2::ggsave("outputs/spread_map.png", spread_map, width = 8, height = 6)


# 5. Render the manuscript draft
