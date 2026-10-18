library(dplyr)
library(wordcloud)
library(tidyr)
library(ggplot2)
library(lubridate)
#Descriptive analysis

submissions <- read.csv2("Data/submissions.csv", sep = ";", colClasses=c(NA))
comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))

#Submissions, comments and unique user by month
comments_monthly <- comments
comments_monthly$created_utc = format(as.Date(comments_monthly$created_utc, format = "%Y-%m-%d"),"%Y-%m")
dist_comments_monthly <- comments_monthly %>%
  group_by(created_utc) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(created_utc))

submissions_monthly <- submissions
submissions_monthly$created_utc = format(as.Date(submissions_monthly$created_utc, format = "%Y-%m-%d"),"%Y-%m")
dist_submissions_monthly <- submissions_monthly %>%
  group_by(created_utc) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(created_utc)) 

#write.csv2(dist_comments_monthly,"Data/dist_comments_monthly.csv", row.names = FALSE)
#write.csv2(dist_submissions_monthly,"Data/dist_submissions_monthly.csv", row.names = FALSE)

#Users in dataset
submissions_user <- submissions %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(count)) 
submissions_user$cumulative_percentage <- cumsum(submissions_user$percentage)
plot(submissions_user$cumulative_percentage, type = "l", xlab = 'submissions by user', ylab = 'percentage')

comments_user <- comments %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(count))
comments_user$cumulative_percentage <- cumsum(comments_user$percentage)
plot(comments_user$cumulative_percentage, type = "l", xlab = 'comments by user', ylab = 'percentage')

#Distribution of user participation
dist_user_submissions <- as.data.frame(table(submissions_user$count))
dist_user_comments<- as.data.frame(table(comments_user$count))

colnames(dist_user_submissions) <- c("count","frequency")
colnames(dist_user_comments) <- c("count","frequency")

dist_user_submissions$count <- as.numeric(as.character(dist_user_submissions$count))
dist_user_comments$count <- as.numeric(as.character(dist_user_comments$count))

#Distribution of comments by submissions
dist_comments <- comments %>%
  group_by(link_id) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(count)) 

dist_comments_freq<- as.data.frame(table(dist_comments$count))
colnames(dist_comments_freq) <- c("count","frequency")
dist_comments_freq$count <- as.numeric(as.character(dist_comments_freq$count))

#Cumulative percentages
dist_user_submissions <- dist_user_submissions %>%
  mutate(absolute = count * frequency)

dist_user_comments <- dist_user_comments %>%
  mutate(absolute = count * frequency)

dist_user_submissions$cumulative <- cumsum(dist_user_submissions$absolute)
dist_user_submissions$cumulative_percentage <- dist_user_submissions$cumulative/sum(dist_user_submissions$absolute) 

dist_user_comments$cumulative <- cumsum(dist_user_comments$absolute)
dist_user_comments$cumulative_percentage <- dist_user_comments$cumulative/sum(dist_user_comments$absolute) 

#Mean, median, range and quantiles
mean(comments_user$count)
range(comments_user$count)
median(comments_user$count)
quantile((comments_user$count))
comments_user$cumulative_count <- cumsum(comments_user$count)
with(comments_user, median(rep.int(count, count)))
with(comments_user, quantile(rep.int(count, count), type = 5 ))

mean(submissions_user$count)
range(submissions_user$count)
median(submissions_user$count)
submissions_user$cumulative_count <- cumsum(submissions_user$count)
with(submissions_user, median(rep.int(count, count)))
with(submissions_user, quantile(rep.int(count, count), type = 5))

mean(dist_comments$count)
range(dist_comments$count)
median(dist_comments$count)
quantile(dist_comments$count)
dist_comments$cumulative_percentage <- cumsum(dist_comments$percentage)
dist_comments$cumulative_count<- cumsum(dist_comments$count)
with(dist_comments, median(rep.int(count, count)))
with(dist_comments, quantile(rep.int(count, count)))

#Users who together write the top n% of all comments/submissions
top_share <- 10 #percentage

#Number of top n% commentors
active_commentators <- comments_user %>%
  filter(cumulative_percentage <= top_share)
nrow(active_commentators)
sum(active_commentators$count)

#Number of top n% posters
active_posters <- submissions_user %>%
  filter(cumulative_percentage <= top_share)
nrow(active_posters)
sum(active_posters$count)

#Number of submissions that contain n% of comments 
popular_share <- 50 #percentage
dist_comments_popular <- dist_comments %>%
  filter(cumulative_percentage <= popular_share)
nrow(dist_comments_popular)
sum(dist_comments_popular$count)
#write.csv2(dist_comments_popular,"Data/dist_comments_popular.csv", row.names = FALSE)

#Comments in most pop by year
comments_pop_year <- comments %>%
  filter(link_id %in% dist_comments_popular$link_id) #
comments_pop_year$created_utc = format(as.Date(comments_pop_year$created_utc, format = "%Y-%m-%d"),"%Y")
table(comments_pop_year$created_utc)

#Proportion of submissions/comments by upper n% (n = 1%)
submissions_top_n <- submissions_user %>%
  slice_head(n = round(nrow(submissions_user) * 0.01))
comments_top_n <- comments_user %>%
  slice_head(n = round(nrow(comments_user) * 0.01))

#Active users found in popular submissions
submissions_popular <- submissions %>%
  filter(id %in% dist_comments_popular$link_id)

active_posters_pop <- submissions_popular %>%
  filter(author %in% active_posters$author)
table(active_posters_pop$author)

freq_active_posters_pop <- active_posters_pop %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(count))

#Active commentators are searched in the comments of popular submissions
active_commentators_pop <- comments %>%
  filter(link_id %in% dist_comments_popular$link_id,
         author %in% active_commentators$author)
table(active_commentators_pop$author)

freq_active_commentators_pop <- active_commentators_pop %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  mutate(percentage = count/sum(count)*100) %>%
  arrange(desc(count))

#list of active users
active_posters_pop_list <- freq_active_posters_pop$author
active_commentators_pop_list <- freq_active_commentators_pop$author
active_user_pop_list <- c(active_posters_pop_list, active_commentators_pop_list)

#Export user list for python 
capture.output(dput(active_posters_pop_list), file = "Data/active_posters_pop_list.txt")
capture.output(dput(active_commentators_pop_list), file = "Data/active_commentators_pop_list.txt")
capture.output(dput(active_user_pop_list), file = "Data/active_user_pop_list.txt")

#Proportion of text submission in total
table(submissions$is_self)
table(submissions_popular$is_self)

