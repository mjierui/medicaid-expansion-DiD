# Get the data: uninsured rates by state, 2010-2015, plus Medicaid expansion dates
#
# Sources
#   Uninsured rates (Census Bureau, SAHIE):
#     https://www2.census.gov/programs-surveys/sahie/datasets/time-series/estimates-acs/
#   Expansion dates (KFF):
#     https://www.kff.org/affordable-care-act/state-indicator/state-activity-around-expanding-medicaid-under-the-affordable-care-act/

folder <- "Practice_Data"
years  <- 2010:2015
dir.create(folder, showWarnings = FALSE)   # does nothing if the folder exists

# ---- 1. Download any file that is missing ----

base_url <- "https://www2.census.gov/programs-surveys/sahie/datasets/time-series/estimates-acs/"

for (y in years) {
  csv_file <- paste0(folder, "/sahie_", y, ".csv")
  if (!file.exists(csv_file)) {            # ! means "not"
    zip_file <- paste0(folder, "/sahie-", y, "-csv.zip")
    download.file(paste0(base_url, "sahie-", y, "-csv.zip"), zip_file,
                  mode = "wb")             # "wb" keeps a zip file intact
    unzip(zip_file, exdir = folder)
  }
}

# ---- 2. Read one year and keep only the rows we need ----
#year -> dataframe
read_year <- function(y) {
  csv_file <- paste0(folder, "/sahie_", y, ".csv")

  # Each file opens with a page of notes. Find the line where the table starts.
  # "^year," means "starts with year,"
  header_line <- grep("^year,", readLines(csv_file, n = 500))[1]

  d <- read.csv(csv_file, skip = header_line - 1,
                strip.white = TRUE)        # strip.white trims extra spaces

  subset(d,
         geocat  == 40 &                   # states, not counties
         agecat  == 1  &                   # ages 18 to 64
         racecat == 0  &                   # all races
         sexcat  == 0  &                   # both sexes
         iprcat  == 3,                     # income at or below 138% of poverty
         select = c(year, statefips, state_name, PCTUI, pctui_moe, NIPR))
}

#combine into 1 master df
medicaid <- do.call(rbind, lapply(years, read_year))

# Clearer column names
names(medicaid) <- c("year", "state_fips", "state",
                     "pct_uninsured",      # percent uninsured
                     "moe_90",             # its margin of error (90% level)
                     "population")         # number of people in this group


medicaid$pct_uninsured <- as.numeric(medicaid$pct_uninsured)
medicaid$moe_90        <- as.numeric(medicaid$moe_90)
medicaid$population    <- as.numeric(medicaid$population)

# ---- 3. Add the date each state expanded Medicaid ----
jan_2014 <- c("Arizona", "Arkansas", "California", "Colorado", "Connecticut",
              "Delaware", "District of Columbia", "Hawaii", "Illinois", "Iowa",
              "Kentucky", "Maryland", "Massachusetts", "Minnesota", "Nevada",
              "New Jersey", "New Mexico", "New York", "North Dakota", "Ohio",
              "Oregon", "Rhode Island", "Vermont", "Washington",
              "West Virginia")

expansion <- data.frame(
  state = c(jan_2014, "Michigan", "New Hampshire", "Pennsylvania",
            "Indiana", "Alaska"),
  date  = as.Date(c(rep("2014-01-01", length(jan_2014)),   # rep() repeats a value
                    "2014-04-01", "2014-08-15", "2015-01-01",
                    "2015-02-01", "2015-09-01"))
)

# Stop if a name above is not in the Census data (a typo, for example)
not_found <- setdiff(expansion$state, medicaid$state)
if (length(not_found) > 0) stop("No match for: ", toString(not_found))


# States not in the table get NA: not expanded by the end of 2015.
medicaid$expansion_date <- expansion$date[match(medicaid$state, expansion$state)]

# ---- 4. Save and check ----
write.csv(medicaid, paste0(folder, "/medicaid_states.csv"), row.names = FALSE)

nrow(medicaid)                # should be 306: 51 places (50 states + DC) x 6 years
table(medicaid$year)          # should be 51 in every year
colSums(is.na(medicaid))      # missing values: only expansion_date should have any
