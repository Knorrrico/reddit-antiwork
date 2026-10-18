library(dplyr)
library(stringr)

comments_2019 <- read.csv2("Data/comments/2019/comments_2019_merged.csv", 
                                  sep = ",", colClasses=c(NA))
comments_2020 <- read.csv2("Data/comments/2020/comments_2020_merged.csv", 
                                  sep = ",", colClasses=c(NA))
comments_2021 <- read.csv2("Data/comments/2021/comments_2021_merged.csv", 
                                  sep = ",", colClasses=c(NA))

submissions_2019 <- read.csv2("Data/submissions/2019/submissions_2019_merged.csv", 
                                  sep = ",", colClasses=c(NA))
submissions_2020 <- read.csv2("Data/submissions/2020/submissions_2020_merged.csv", 
                                  sep = ",", colClasses=c(NA))
submissions_2021 <- read.csv2("Data/submissions/2021/submissions_2021_merged.csv", 
                                  sep = ",", colClasses=c(NA))

#Reduce to relevant columns. 
#author, body, utc, id, link_id, parent_id, permalink, subreddit
#Select by name: column positions differ between the yearly exports
comment_cols <- c("author", "body", "created_utc", "id", "link_id", "parent_id", "permalink", "subreddit")
comments_2019 = select(comments_2019, all_of(comment_cols))
comments_2020 = select(comments_2020, all_of(comment_cols))
comments_2021 = select(comments_2021, all_of(comment_cols))

#author, utc, id, is_self, permalink, selftext, subreddit, title
submission_cols <- c("author", "created_utc", "id", "is_self", "permalink", "selftext", "subreddit", "title")
submissions_2019 = select(submissions_2019, all_of(submission_cols))
submissions_2020 = select(submissions_2020, all_of(submission_cols))
submissions_2021 = select(submissions_2021, all_of(submission_cols))

#Merge annual submissions and comments into single data frames
submissions <- rbind(submissions_2019,submissions_2020,submissions_2021)
comments <- rbind(comments_2019,comments_2020,comments_2021)

#Filter deleted or removed comments as well as automoderation. Remove URLs. Convert string to lowercase.
comments <- comments %>%
  filter(author != "[deleted]") %>%
  filter(author != "[removed]") %>%
  filter(author != "AutoModerator") %>%
  mutate(body= str_replace_all(body, "(f|ht)tps?://\\S+", "")) %>%
  mutate(body= tolower(body))

#Filter automoderation. Convert string to lowercase.
submissions <- submissions %>%
  filter(author != "AutoModerator") %>%
  filter(author != "[deleted]") %>%
  mutate(title= tolower(title))

#Sort comments by "link_id
freq_comments_submissions <- comments %>%
  group_by(link_id) %>%
  summarize(count = n()) %>%
  mutate(percentage=paste0(round(count/sum(count)*100,2),"%")) %>%
  arrange(desc(count))

#Filter submissions with less than one comment by "link_id"
submissions_list <- freq_comments_submissions$link_id

submissions_list <- submissions_list %>%
  str_replace_all("t3_", "")

submissions <- submissions[submissions$id %in% submissions_list,]

#Filter comments without submission counterpart
submissions$id <- sprintf('t3_%s', submissions$id)

comments <- comments[comments$link_id %in% submissions$id,]

#Convert Epoch Time to Date
submissions$created_utc <- as.numeric(as.character(submissions$created_utc))
submissions$created_utc <- as.Date(as.POSIXct(submissions$created_utc, origin="1970-01-01"))

comments$created_utc <- as.numeric(as.character(comments$created_utc))
comments$created_utc <- as.Date(as.POSIXct(comments$created_utc, origin="1970-01-01"))

#Save clean data
write.csv2(submissions,"Data/submissions.csv", row.names = FALSE)
write.csv2(comments,"Data/comments.csv", row.names = FALSE)

