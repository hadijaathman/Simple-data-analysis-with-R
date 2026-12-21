
# ------------------------------------------------------------------
# MOCK PRACTICE TEST 2 - data generator
# All data are invented. Run this ONCE to create practice_test_2_data.xlsx
# Do not read the code below if you want to find the errors yourself!
# ------------------------------------------------------------------
# install.packages(c("tidyverse", "writexl"))
library(tidyverse)
library(writexl)

set.seed(2026)
n <- 400
settlements <- c("Northgate", "Riverside", "Hilltop", "Eastbank")
pick <- function(k) sample(n, k)

# ---- 1. Clean "truth" ---------------------------------------------
start <- as.POSIXct("2026-11-02 07:00:00", tz = "UTC") +
  sample(0:9, n, TRUE) * 86400 + sample(0:600, n, TRUE) * 60
duration_min <- round(rlnorm(n, log(32), 0.35))
hh_size <- pmax(1, rpois(n, 5))
income  <- round(rlnorm(n, log(250), 0.6))

raw_data <- tibble(
  uuid         = sprintf("uuid-%04d", 1:n),
  enumerator   = sample(paste0("ENUM", 1:8), n, TRUE),
  settlement   = sample(settlements, n, TRUE, prob = c(.30, .25, .25, .20)),
  start        = start,
  end          = start + duration_min * 60,
  consent      = sample(c("yes", "no"), n, TRUE, prob = c(.95, .05)),
  hoh_gender   = sample(c("female", "male"), n, TRUE, prob = c(.45, .55)),
  hoh_age      = round(pmin(pmax(rnorm(n, 41, 14), 18), 85)),
  hh_size      = hh_size,
  children_u5  = rbinom(n, hh_size, 0.25),
  water_source = sample(c("piped", "borehole", "protected_well",
                          "unprotected_well", "surface_water", "other"),
                        n, TRUE, prob = c(.20, .30, .15, .10, .10, .15)),
  water_time_min = round(rgamma(n, 3, 0.1)),
  monthly_income = income,
  food_exp       = round(income * runif(n, .3, .7))
)
raw_data$water_source_other <- ifelse(
  raw_data$water_source == "other",
  sample(c("rainwater", "Rainwater", "water truck", "tanker", "River",
           "bore hole", "dont know"), n, TRUE),
  NA_character_)

# ---- 2. Plant the problems ----------------------------------------
# consent: case/space variants and missing
raw_data$consent <- ifelse(runif(n) < .10, toupper(raw_data$consent), raw_data$consent)
raw_data$consent[pick(10)] <- paste0(" ", raw_data$consent[pick(10)])
raw_data$consent[pick(4)]  <- NA

# spelling of categories
raw_data$settlement[pick(10)] <- "Riversde"
raw_data$settlement[pick(8)]  <- "north gate"
raw_data$settlement[pick(6)]  <- "HILLTOP"
raw_data$hoh_gender[pick(8)]  <- "F"
raw_data$hoh_gender[pick(8)]  <- "Male"
raw_data$hoh_gender[pick(5)]  <- "m"

# too-short interviews (< 15 min)
short <- pick(25)
raw_data$end[short] <- raw_data$start[short] + sample(3:14, 25, TRUE) * 60

# placeholder codes
raw_data$hh_size[pick(4)]        <- 99
raw_data$hoh_age[pick(5)]        <- 999
raw_data$water_time_min[pick(6)] <- 999
raw_data$monthly_income[pick(6)] <- -999
raw_data$food_exp[pick(4)]       <- 9999

# impossible values
raw_data$hoh_age[pick(3)]        <- c(7, 12, 150)
raw_data$hh_size[pick(2)]        <- c(0, 38)
raw_data$monthly_income[pick(2)] <- c(-50, 250000)

# logical inconsistencies
i <- pick(10)
raw_data$children_u5[i] <- raw_data$hh_size[i] + sample(1:3, 10, TRUE)
j <- pick(5)
raw_data$food_exp[j] <- raw_data$monthly_income[j] * 3

# missing ages
raw_data$hoh_age[pick(12)] <- NA

# duplicates (exact copies), then shuffle
raw_data <- bind_rows(raw_data, raw_data[sample(n, 9), ]) |>
  slice_sample(prop = 1)

# ---- 3. Questionnaire sheets --------------------------------------
survey <- tribble(
  ~type,                      ~name,            ~label,
  "text",                     "uuid",           "Interview ID",
  "text",                     "enumerator",     "Enumerator code",
  "select_one settlement",    "settlement",     "Settlement",
  "datetime",                 "start",          "Interview start",
  "datetime",                 "end",            "Interview end",
  "select_one yesno",         "consent",        "Does the respondent consent?",
  "select_one gender",        "hoh_gender",     "Gender of household head",
  "integer",                  "hoh_age",        "Age of household head (years)",
  "integer",                  "hh_size",        "Number of people in household",
  "integer",                  "children_u5",    "Number of children under 5",
  "select_one water",         "water_source",   "Main drinking water source",
  "text",                     "water_source_other", "Other water source (specify)",
  "integer",                  "water_time_min", "Round-trip water collection time (min)",
  "decimal",                  "monthly_income", "Household monthly income (USD)",
  "decimal",                  "food_exp",       "Monthly food expenditure (USD)"
)

choices <- tribble(
  ~list_name,  ~name,               ~label,
  "yesno",     "yes",               "Yes",
  "yesno",     "no",                "No",
  "gender",    "female",            "Female",
  "gender",    "male",              "Male",
  "settlement","Northgate",         "Northgate",
  "settlement","Riverside",         "Riverside",
  "settlement","Hilltop",           "Hilltop",
  "settlement","Eastbank",          "Eastbank",
  "water",     "piped",             "Piped water",
  "water",     "borehole",          "Borehole",
  "water",     "protected_well",    "Protected well",
  "water",     "unprotected_well",  "Unprotected well",
  "water",     "surface_water",     "River / lake / pond",
  "water",     "other",             "Other"
)

write_xlsx(list(raw_data = raw_data, survey = survey, choices = choices),
           "practice_test_2_data.xlsx")
message("Created practice_test_2_data.xlsx with ", nrow(raw_data), " rows.")