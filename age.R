library(dplyr)
library(stringr)
library(tidytext)

user_age <- read.csv2("Data/age_of_users.csv", 
                           sep = ",", colClasses=c(NA))

user_age_clean = select(user_age, 4, 15)

user_age_clean$body <- gsub("[^[:digit:] ]", "", user_age_clean$body)
user_age_clean$body <- substr(user_age_clean$body, 1, 2)

user_age_clean <- unnest_tokens(user_age_clean, input = 2, output = "age")

user_age_clean <- as.numeric(user_age_clean$age) %>%
  sort()

user_df <- as.data.frame(user_age_clean)

user_sample <- user_df %>%
slice_sample(n= 1000)

boxplot(user_sample$user_age_clean)
median(user_sample$user_age_clean)
mean(user_sample$user_age_clean)
mad(user_sample$user_age_clean)
