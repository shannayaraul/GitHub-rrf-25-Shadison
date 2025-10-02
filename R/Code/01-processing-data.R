# 01. Data processing

### Libraries
library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(labelled)
library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(labelled)
install.packages("rlang")
library(rlang)

### Loading data ----

# Load the dataset
data_path <- "ADD-YOUR-PATH"
getwd()
data_path <- "C:/Users/shann/OneDrive/Documents/GitHub/GitHub-rrf-25/R/DataWork/Data"
data      <- read_dta(file.path(data_path, "Raw/TZA_CCT_baseline.dta"))

View(data)

library(dplyr)
nrow(data)
data %>%
    select(hhid) %>%
    n_distinct()

### Remove duplicates based on hhid
data_dedup <- data %>%
    distinct(hhid, .keep_all = TRUE)
data_dedup <- data %>% 
    distinct(hhid, .keep_all = TRUE)



####Data Tidying

### Household (HH) level data ----

#### Tidying data for HH level
data_tidy_hh <- data_dedup %>%
    select(vid,
       hhid,
       enid,
       floor:n_elder,
       food_cons:last_col())

### Data cleaning for Household-member (HH-member) level

select_cols <- c("gender", "age", "read", "clinic_visit", "sick", "days_sick", "treat_fin",
                 "treat_cost", "ill_impact","days_impact")

data_tidy_hh_member <- data_dedup %>%
    select(vid, hhid, enid,
           starts_with(select_cols))
data_tidy_hh_member <- data_tidy_hh_member %>%
    pivot_longer(cols = -c(vid, hhid, enid),
                 names_to = c(".value", "member"),
                 names_pattern = "(.*)_(\\d+)") 
View(data_tidy_hh_member)
View(data_dedup)


#Making the data understandable

library(stringr)
library(labelled)
data_clean_hh <- data_tidy_hh %>%
    # Convert submissionday to date
    mutate(submissiondate = as.Date(submissionday, format = "%Y-%m-%d %H:%M:%S")) %>%
    mutate(duration = as.numeric(duration)) %>%
    mutate(ar_unit = as.factor(ar_farm_unit)) %>%
    mutate(ar_unit = na_if(ar_unit, "")) %>%
    mutate(crop_other = str_to_title(crop_other)) %>%
    mutate(crop = case_when(
        str_detect(crop_other, "Coconut") ~ 40,
        str_detect(crop_other, "Sesame") ~ 41,
        TRUE ~ crop)) %>%
    mutate(across(where(is.numeric), ~ replace(., . == -88, NA))) %>%
    set_variable_labels(
        duration = "Duration of the interview (minutes)",
        submissiondate = "Submission date",
        ar_unit = "Farm area unit?") 

View(data_clean_hh)


# Making the data understandable part 2
#Convert submissionday to date
mutate(...... = as.Date(......, format = "%Y-%m-%d %H:%M:%S")) %>%
    # Convert duration to numeric (if it is not already)
    mutate(......) %>%
    
    @@ -46,7 +91,19 @@ data_clean_hh <- data_tidy_hh %>%
    # Save the household data
    write_dta(data_clean_hh, file.path(data_path, "Intermediate/TZA_CCT_HH.dta"))

### Household member (HH-member) level data ----
### Household member (HH-member) level data ---- tidying
data_clean_hh_member <- data_tidy_hh_member %>%
    filter(!is.na(gender)) %>%
    set_variable_labels(
        member = "HH member ID",
        age = "Age",
        clinic_visit = "In the past 12 months, how many times has the member attended the clinic?",
        days_sick = "No. of days in the last 4 weeks the member suffered from the health problem?",
        treat_cost = "How much did the treatment cost?",
        days_impact = "No. of days member was unable to perform daily activities due to illness?"
    )

View(data_tidy_hh_member)

#### Tidying data for HH-member level
data_tidy_mem <- data_dedup 

####Tidying Data
secondary_data <- read.csv("Raw/TZA_amenity.csv")
# Tidying data
secondary_data <- secondary_data %>%
    pivot_wider(names_from = amenity,
                values_from = n,
                names_prefix = "n_")
View(secondary_data)
    

# Save the final tidy secondary data
write_dta(data_clean_hh, "Intermediate/TZA_CCT_HH.dta")
write_dta(data_clean_hh_member, "Intermediate/TZA_CCT_HH_mem.dt")
write_dta(secondary_data, file.path(data_path, "Intermediate/TZA_amenity_tidy.dta"))
