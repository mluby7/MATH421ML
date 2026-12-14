setwd("C:\\Users\\student\\OneDrive - Bryant University\\MATH421\\GitHub\\MATH421ML\\MATH421ML\\FinalProject")
library(tidyverse)
# Read all columns as text (most are codes), and remove the quotes around the column names.
df <- read_tsv("neiss2025.tsv", col_types = cols(.default = "c"), quote = "") %>%
  rename_with(~ str_remove_all(.x, '"')) %>%
  mutate(Weight = as.numeric(Weight))

#######################################Question One####################################### 
library(tidyverse)
library(lubridate)

df <- df %>%
  mutate(
    date    = mdy(Treatment_Date),
    month   = month(date, label = TRUE),
    weekday = wday(date, label = TRUE))
df <- df %>% filter(!is.na(date), !is.na(Weight))
nrow(df)
summary(df$date)
table(df$month)
table(df$weekday)


######################################Question Two#####################################

df <- df %>% mutate(
    Age = as.numeric(Age),
    age = case_when(
      Age == 0  ~ NA_real_,
      Age > 200 ~ (Age - 200) / 12,
      TRUE      ~ Age))

df <- df %>%
  mutate(age_group = cut(age, breaks = c(-Inf, 4, 14, 24, 44, 64, Inf),
                         labels = c("0-4", "5-14", "15-24", "25-44", "45-64", "65+")))

# Checks
summary(df$age)
sum(is.na(df$age))
table(df$age_group, useNA = "ifany")


####################################Question Three#####################################

library(tidyverse)

url <- "https://bryantstats.github.io/math421/data/neiss/"

body_lab    <- read_csv(paste0(url, "body_part.csv"),   col_types = cols(.default = "c"))
sex_lab     <- read_csv(paste0(url, "sex.csv"),         col_types = cols(.default = "c"))
diag_lab    <- read_csv(paste0(url, "diagnosis.csv"),   col_types = cols(.default = "c"))
dispo_lab   <- read_csv(paste0(url, "disposition.csv"), col_types = cols(.default = "c"))
loc_lab     <- read_csv(paste0(url, "location.csv"),    col_types = cols(.default = "c"))

# Check the column names first
names(sex_lab); names(diag_lab); names(dispo_lab); names(loc_lab)

# Join keys must be text in df too
df <- df %>%
  mutate(across(c(Body_Part, Sex, Diagnosis, Disposition, Location), as.character))

nrow(df)
df <- df %>%
  left_join(body_lab,  by = "Body_Part") %>%
  left_join(sex_lab,   by = "Sex") %>%
  left_join(diag_lab,  by = "Diagnosis") %>%
  left_join(dispo_lab, by = "Disposition") %>%
  left_join(loc_lab,   by = "Location")
nrow(df)   # must be the same

df %>% select(Body_Part, body_part, Sex, sex, Diagnosis, diagnosis,
              Disposition, disposition, Location, location) %>% head()

###################################Question Four######################################

df <- df %>%
  mutate(
    sex         = na_if(sex, "Not recorded"),
    Race        = na_if(as.character(Race), "0"),
    location    = na_if(location, "Not recorded"),
    disposition = na_if(disposition, "Not recorded"),
    body_part   = na_if(body_part, "Not recorded")
  )

# Check how many NAs were created
df %>%
  summarise(across(c(sex, Race, location, disposition, body_part),
                   ~ sum(is.na(.x))))

# Confirm no "Not recorded" labels remain
table(df$sex, useNA = "ifany")
table(df$disposition, useNA = "ifany")

################################Question Five############################################2
# Make sure Weight is numeric
df <- df %>% mutate(Weight = as.numeric(Weight))

# National estimate of all ER visits in 2025
sum(df$Weight)

# Formatted with commas
format(sum(df$Weight), big.mark = ",")

# Compare with the raw number of sampled cases
nrow(df)
#################################Question 6############################################
month_est <- df %>%
  group_by(month) %>%
  summarise(estimate = sum(Weight)) %>%
  arrange(desc(estimate))

month_est

# Top month
month_est %>% head(1)

###################################Question 7#############################################
df <- df %>%
  mutate(n_products = (Product_1 != "0") + (Product_2 != "0") + (Product_3 != "0"))

df %>%
  count(n_products) %>%
  mutate(percent = 100 * n / sum(n))

# Weighted version (national estimate)
df %>%
  group_by(n_products) %>%
  summarise(estimate = sum(Weight)) %>%
  mutate(percent = 100 * estimate / sum(estimate))
