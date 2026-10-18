library(dplyr)
library(stringr)
library(quanteda.textstats)
library(quanteda)

comments_ref <- read.csv2("Data/reference/comments/comments_reference_merged.csv", 
                                  sep = ",", colClasses=c(NA))

submissions_ref <- read.csv2("Data/reference/submissions/submissions_reference_merged.csv", 
                                     sep = ",", colClasses=c(NA))

#Filter deleted or removed comments as well as automoderation. Remove URLs. Convert string to lowercase.
comments_ref <- comments_ref %>%
  filter(author != "[deleted]") %>%
  filter(author != "[removed]") %>%
  filter(author != "AutoModerator") %>%
  mutate(body= str_replace_all(body, "(f|ht)tps?://\\S+", "")) %>%
  mutate(body = tolower(body))

submissions_ref <- submissions_ref %>%
  filter(author != "AutoModerator") %>%
  filter(author != "[deleted]") %>%
  mutate(title = tolower(title))

#Reduce to relevant columns. 
#author, body, utc, id, link_id, parent_id, permalink, subreddit
comments_ref = select(comments_ref, author, body, created_utc, id, link_id, parent_id, permalink, subreddit)
#author, utc, id, is_self, permalink, selftext, subreddit, title
submissions_ref = select(submissions_ref, author, created_utc, id, is_self, permalink, selftext, subreddit, title)

#Convert Epoch Time to Date
submissions_ref$created_utc <- as.numeric(as.character(submissions_ref$created_utc))
submissions_ref$created_utc <- as.Date(as.POSIXct(submissions_ref$created_utc, origin="1970-01-01"))

comments_ref$created_utc <- as.numeric(as.character(comments_ref$created_utc))
comments_ref$created_utc <- as.Date(as.POSIXct(comments_ref$created_utc, origin="1970-01-01"))

#Drop NA
comments_ref <- comments_ref[!is.na(comments_ref$created_utc),]

#Save clean data
write.csv2(submissions_ref,"Data/submissions_ref.csv", row.names = FALSE)
write.csv2(comments_ref,"Data/comments_ref.csv", row.names = FALSE)
