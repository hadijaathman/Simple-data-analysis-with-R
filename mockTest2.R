library(tidyverse)
library(tidyr)
library(readr)
library(readxl)
library(dplyr)
library(stringr)

raw_data <- read_excel("practice_test_2_data.xlsx", )

print(head(raw_data))
print(summary(raw_data))

# checking column names
print(names(raw_data))

# checking duplicate rows
duplicats_check <-raw_data|>
group_by(uuid)|>
filter(n()>1)|>
summarise(count = n())|>
ungroup()

print("CHECKING FOR DUPICATES")
print(duplicats_check)

# removing duplicates
clean_new_data <- raw_data |> distinct()


duplicats_check2 <-clean_new_data|>
group_by(uuid)|>
filter(n()>1)|>
summarise(count = n())|>
ungroup()
print(duplicats_check2)

#checkinG FOR NULL IDS

null_ids <- clean_new_data|>
group_by(uuid)|>
filter(is.na(uuid))|>
summarise(count = n())|>
ungroup()

print(null_ids)

#checking for label consistency in character columns
settlement_check<- clean_new_data|>
group_by(settlement)|>
summarise()

print(settlement_check)
# inconsistency in the settlement labesl needs to be corrected
clean_new_data <- clean_new_data|>
mutate(
    settlement = str_to_lower(str_trim(settlement)),
    settlement = case_when(

        str_starts(settlement, "north")~ "Northgate",
        str_starts(settlement, "river")~ "Riverside",
        str_starts(settlement, "hill")~ "Hilltop",
        str_starts(settlement, "east")~ "Eastbank",
        TRUE~settlement
    )

)

settlement_check <-clean_new_data|>
group_by(settlement)|>
summarise(count =n())|>
ungroup()
print("CHECKING SETTLEMENT LABELS CORRECTION")
print(settlement_check)

# checking water source label consistency
water_source <- clean_new_data |>
group_by(water_source, water_source_other)|>
summarise()|> ungroup()

print(water_source)

water_source_clean <- clean_new_data|>
mutate(
    water_source = str_to_lower(str_trim(water_source)),
    water_source_other = str_to_lower(str_trim((water_source_other))),

    water_source = case_when(
        water_source=="other" & str_detect(water_source_other, "bore") ~ "borehole",
        water_source=="other" & str_detect(water_source_other, "river") ~ "surface_water",
        water_source=="other" & str_detect(water_source_other, "know") ~ NA_character_,
        TRUE ~ water_source
    ),
    
    water_source_other = if_else(water_source == "other", water_source_other, NA_character_)
)
water_source_check <-water_source_clean|>
group_by(water_source, water_source_other)|>
mutate(water_source_other=str_squish(water_source_other))|>
summarise(count =n())|>
ungroup()
print("CHECKING WATER SOURCE LABELS CORRECTION")
print(water_source_check)

clean_new_data<- water_source_clean
#CHECKING FOR HOG GENDER

hog_gender_check <- clean_new_data|>
group_by(hoh_gender)|>
summarise(count =n())|>
ungroup()

print(hog_gender_check)

#CORRECTING THE LABLES INCONSITENCY IN HOG GENDER
clean_new_data <- clean_new_data|>
mutate(
    hoh_gender = str_to_lower(str_squish(hoh_gender)),
    hoh_gender= case_when(
        is.na(hoh_gender) ~ NA_character_,
        str_starts(hoh_gender, "f") ~ "female",
        str_starts(hoh_gender, "m") ~ "male",
        .default = hoh_gender
    )
)
hog_gender_cleaned <- clean_new_data|>
group_by(hoh_gender)|>
summarise(count =n())|>
ungroup()

print(hog_gender_cleaned)

#checking logical consistency in cocent
concent_check <- clean_new_data|>
group_by(consent)|>
summarise(count =n())|> ungroup()

print(concent_check)

#correcting the concent labels and removing all rows that had concent as no and na
clean_new_data <- clean_new_data|>
mutate(consent = str_to_lower(str_trim(consent)))|>
filter(!consent =="no")

concent_clean_check <- clean_new_data|>
group_by(consent)|>
summarise(count =n())|>
ungroup()
print(concent_clean_check)

#CHECKING FOR HOH AGE WHICH SHOULD BE >18 AND <100

hoh_age_check <- clean_new_data|>
group_by(hoh_age)|>
filter(hoh_age<18 & hoh_age>90)|>
summarise()|>
ungroup()

print(hoh_age_check)

# CHECKING FOR CHILDREN UNDER 5 AGAINST HOUSE HOLD SIZE
cu5_check <- clean_new_data|>
group_by(children_u5, hh_size, uuid)|>
filter(children_u5>=hh_size)|>
summarise()|> ungroup()

print(cu5_check)

# REMOVING ROWS WHERE CHILDREN_U5 IS GREATER OR = TO HH_SIZE
clean_new_data<- clean_new_data|>
filter(children_u5<hh_size)

# checking monthly income for consistency
monthly_income_check <- clean_new_data|>
group_by(uuid, monthly_income)|>
filter(monthly_income %in% c(0, 999, -999, 9999, 99999,99999) | monthly_income> 2000)|>
summarise()

print(monthly_income_check)

Copy_clean_new_data <- clean_new_data

#MAKING THE MONTHLY INCOME CONSISTENT
clean_new_data<- clean_new_data|>
mutate(
    monthly_income = if_else(monthly_income %in% c(0, 999, 9999, 99999,99999) |monthly_income<0 | monthly_income> 2000, NA_real_, monthly_income)
)

#cCHECKING FOR WATER TIME LOGICAL CONSISTENCY
water_time_check<- clean_new_data |>
group_by(water_time_min, uuid)|>
filter(water_time_min %in% c(-999, 999, 99999))|>
summarise()|>ungroup()

print(water_time_check)

#REMOVING WATER TIME IN MINUTES LABELS THST LOOK LIKE PLACE HOLDERS

clean_new_data<- clean_new_data|>
mutate(water_time_min = if_else(water_time_min %in% c(-999, 999, 99999), NA_real_, water_time_min))

#creating a new column called duration from start and end time

clean_new_data<-clean_new_data|>
mutate(
    start = ymd_hms(start),
    end = ymd_hms(end),
    duration = as.numeric(difftime(end, start, units = "mins"))
)

print(names(clean_new_data))

#CLEARING OUT DURATIONS LESS THAN 15 MINUTES
duration_check<- clean_new_data|>
group_by(duration, uuid)|>
filter(duration<15)|>
summarise()

clean_new_data <- clean_new_data|>
filter(duration>15)


#checking for enumerator ids is null
enumerator_check <-clean_new_data|>
group_by(enumerator)|>
filter(is.na(enumerator))|>
summarise()

print(enumerator_check)

#CHECKING FOOD EXPENDITURE FOR LOGICAL CONSISTENCY
food_exp_check <- clean_new_data|>
group_by(food_exp, monthly_income)|>
filter(food_exp %in% c(0, -999, 9999) | food_exp>monthly_income | is.na(monthly_income))|>
summarise()

print(food_exp_check)

#CLEARING FOOD EXPENDITURE LABEL PLACEHOLDER
clean_new_data<- clean_new_data|>
mutate(food_exp = if_else(food_exp %in% c(0, -999, 9999) | food_exp>monthly_income, NA_real_, food_exp))


hoh_age_check <- clean_new_data|>
group_by(hoh_age, uuid)|>
filter(hoh_age<18 | hoh_age>90| is.na(hoh_age))|>
summarise()|>
ungroup()

print(hoh_age_check)

#HOH SIZE CHECK AND CLEARING INCONSISTENCIES
hh_size_check<- clean_new_data|>
group_by(hh_size,uuid)|>
filter(hh_size<0 | hh_size>15)|>
summarise(count = n())

clean_new_data <- clean_new_data|>
filter(hh_size<20)

#clearing the inconsistency in hoh age
clean_new_data <- clean_new_data|>
mutate(
    hoh_age = ifelse(hoh_age<18 | hoh_age>90| is.na(hoh_age), NA_real_, hoh_age)
)

#creating age brackets
clean_new_data<- clean_new_data|>
mutate(
    age_bracket = case_when(
        is.na(hoh_age)~"Unknown",
        hoh_age<=29 & hoh_age>=18~"18-29",
        hoh_age>=30 & hoh_age<=44~"30-40",
        hoh_age>=45 & hoh_age<=59 ~ "45-59",
        hoh_age>=60 ~ "60+"
            )
)



#CREATING SUMMARY TABLES LONG TABLES

summary_long<-bind_rows(
    clean_new_data %>% mutate(breakdown = "overall", group = "All"),
    clean_new_data %>% mutate(breakdown = "Gender", group = hoh_gender),
    clean_new_data %>% mutate(breakdown = "settlement", group = settlement),   
    clean_new_data %>% mutate(breakdown = "age_bracket", group = age_bracket),


)
households <- count(summary_long, breakdown, group, name="households")

print(households)

#CREATING A SUMMARY TABLE BY WATER SOUCRCE

water <- summary_long|>
count(breakdown, group, water_source)|>
group_by(breakdown, group)|>
mutate(
    denominator = sum(n),
    percent = round(100*n/sum(n), 1)
)|> ungroup()

print(water)

#CREATING A SUMMARY TABLE IN TERMS OF HH_SIZE, CHILDREN_U5, MONTHLY_INCOME, FOOD_EXPENDITURE, AND WATER TIME

numeric_summary<-summary_long|>
pivot_longer(
    cols =c(hh_size, children_u5, monthly_income, food_exp, water_time_min),
    names_to = "variable",
    values_to = "value"
)|>
filter(!(variable=="hoh_age" & breakdown=="age_bracket"))|>
group_by(breakdown, group, variable)|>
summarise(
    valid_n = sum(!is.na(value)),
    mean = mean(value, na.rm=TRUE),
    median = median(value, na.rm=TRUE),
    .groups = "drop"
)

print(numeric_summary)

# ploting a chart

bar_chart <- ggplot(
    filter(water, breakdown=="settlement"),
    aes(x=group, y=percent, fill = water_source))+
    labs(
        title = "A bar chart showing water source by each settlement as a percentage",
        x="settlement",
        y="percentage per water source"
    )+
    geom_col()+
    theme_gray()

#print(bar_chart)    

#ggsave("Dummy_waterSource_by_settlement.png", width = 7, height = 4, bg="white")

# saving the clean data
#write_csv(clean_new_data, "clean_dummy _data.csv"); write_csv(water, "water_source_csv")
#write_csv(numeric_summary, "numeric_summary.csv")

print(hh_size_check)
print(clean_new_data |> count(hoh_gender))
print(count(clean_new_data))