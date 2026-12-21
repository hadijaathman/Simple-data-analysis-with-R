library(tidyverse)
library(tidyr)
library(readr)
library(readxl)
library(dplyr)
library(stringr)

log_data <- read_excel("practice_test_2_data.xlsx", )

print(head(log_data))
print(summary(log_data))

# checking column names
print(names(log_data))

#CREATING A LOGGING TABLE
cleaning_log<- tibble(
    uuid = character(),
    variable = character(),
    old_value = character(),
    new_value = character(),
    issue = character(),
    action = character()

)

# checking duplicate rows
duplicats_check <-log_data|>
group_by(uuid)|>
filter(n()>1)|>
summarise(count = n())|>
ungroup()

print("CHECKING FOR DUPICATES")
print(duplicats_check)

#Extracting duplicates
dups <-which(duplicated(log_data$uuid)) # this returns a list of postions or index
dup_ids<-unique(log_data$uuid[dups]) # this returns a list of ids as strings

print(dup_ids); print(dups)

new_row<-tibble(
    uuid = log_data$uuid[dups], # or use uuid = dup_ids # passing the list of ids directly
    variable = "household_ids",
    old_value = as.character(log_data$uuid[dups]),
    new_value = "NA",
    issue = "duplicate IDs",
    action = "removed"

)

# adding that data to our cleaning log
cleaning_log<-bind_rows(cleaning_log, new_row)
print(cleaning_log)

# removing the duplicate rows
clean_log_data<-log_data|> distinct(uuid, .keep_all = TRUE)

#Checking for label inconsistency's in settlement column

settlement_check<- clean_log_data|>
group_by(settlement)|>
summarise()|>
pull(settlement)

settlement_check2<- clean_log_data|>
group_by(settlement)|>
mutate(
    settlement = str_to_lower(str_trim(str_squish(settlement))),
    settlement = str_remove_all(settlement, " ")
)|>
summarise() |>
pull(settlement)

print(settlement_check2)
#print(unique(clean_log_data$settlement))


print(settlement_check3<- clean_log_data|>count(clean_log_data$settlement))

settlement_fix<-clean_log_data|>

mutate(
    settlement = str_to_lower(str_trim(settlement)),
    settlement_new = case_when(

        str_starts(settlement, "north")~ "Northgate",
        str_starts(settlement, "river")~ "Riverside",
        str_starts(settlement, "hill")~ "Hilltop",
        str_starts(settlement, "east")~ "Eastbank",
        TRUE~settlement
    ),
    settlement = str_to_title(settlement)

)
# picking out rows that changed
changed_sett<-settlement_fix|>
filter(settlement != settlement_new)

changed<- changed_sett|>
select(uuid, settlement, settlement_new)

print(changed)
new_row3<-changed|>
transmute(
    uuid, 
    variable="settlement",
    old_value = settlement,
    new_value = settlement,
    issue = "logical inconsitency",
    action = "recoded")

cleaning_log<- bind_rows(cleaning_log, new_row3)

#print(cleaning_log)

settlement_ids<-changed|>group_by(uuid)|>pull(uuid) # ids that changed
idx <- match(settlement_ids, clean_log_data$uuid)

print(idx)

new_row3v<- tibble(
    uuid = settlement_ids,
    variable = "settlement",
    old_value = as.character(clean_log_data$settlement[idx]),
    new_value = as.character(settlement_fix$settlement_new[idx]),
    issue = "logical consistency",
    action = "recoded"
)

print(new_row3v)


# using a function instead of repeating the same table creation
print(unique(clean_log_data$settlement))

before_clean_log_data<- clean_log_data

clean_log_data<-clean_log_data|>
mutate(
    settlement = str_to_lower(str_trim(str_squish(settlement))),
    settlement_new = case_when(

        str_starts(settlement, "north")~ "Northgate",
        str_starts(settlement, "river")~ "Riverside",
        str_starts(settlement, "hill")~ "Hilltop",
        str_starts(settlement, "east")~ "Eastbank",
        TRUE~settlement
    ),
    settlement = str_to_title(settlement) 
    )

# A FUCNTION THAT FILL IN THE CLEANING LOG
log_diff <- function(before, after, var, issue, action){
    tibble(
        uuid = before$uuid,
        variable = var,
        old_value = as.character(before[[var]]),
        new_value = as.character(after[[var]]) 
    ) |>
    filter(old_value != new_value | is.na(old_value) != is.na(new_value))|>
    mutate(
        issue = issue,
        action= action
    )
}

# checking children under 5
cu5_check<-clean_log_data|>
mutate(
    children_u5 = ifelse(children_u5>=hh_size, NA_real_, children_u5)
)

cleaning_log<- bind_rows(cleaning_log, log_diff(before_clean_log_data, cu5_check, "children_u5", "children under 5 more than household size", "recoded to NA" ))

clean_log_data<-cu5_check
#print(cleaning_log, n = Inf)

# water source logging
water_source_check<- clean_log_data|>
group_by(water_source, water_source_other)|>
summarise()|>ungroup()

water_source_clean<- clean_log_data|>
mutate(
    water_source = str_to_lower(str_trim(str_squish(water_source))),
    water_source_other = str_to_lower(str_trim(str_squish(water_source_other))),
    water_source = case_when(
        water_source=="other" & str_detect(water_source_other, "bore") ~ "borehole",
        water_source=="other" & str_detect(water_source_other, "river") ~ "surface_water",
        water_source=="other" & str_detect(water_source_other, "know") ~ NA_character_,
        TRUE ~ water_source
    ),
    water_source_other = ifelse(water_source =="other", water_source_other, NA_character_)
)

water_source_check<- water_source_clean|>
group_by(water_source, water_source_other)|>
summarise(count = n())|>ungroup()
print(water_source_check)

# logging data
cleaning_log <- bind_rows(cleaning_log, log_diff(before_clean_log_data, water_source_clean, "water_source", "label inconsistency", "recoded")
)

print(cleaning_log, n = Inf)