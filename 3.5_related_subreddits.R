library(dplyr)
library(wordcloud)
library(tidyr)

#Import overall activity of top users on reddit
comments_related <- read.csv2("Data/comments/comments_related/comments_related_merge.csv", 
                                     sep = ",", colClasses=c(NA))

submissions_related <- read.csv2("Data/submissions/submissions_related/submissions_related_merge.csv", 
                              sep = ",", colClasses=c(NA))

#Overall activity of active users
#Frequency of subreddits interacted by comments
freq_comments_related_subreddit <- comments_related %>%
  group_by(subreddit) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

freq_comments_related_author <- comments_related %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

freq_comments_related_author_in_subreddits <- comments_related %>%
  count(author, subreddit, sort = TRUE, name = "count")

#subreddits interacted by submission
freq_submissions_related_subreddit <- submissions_related %>%
  group_by(subreddit) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

freq_submissions_related_author <- submissions_related %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

freq_submissions_related_author_in_subreddits <- submissions_related %>%
  count(author, subreddit, sort = TRUE, name = "count")

#Overall activity of users
activity_authors <- rbind(freq_comments_related_author, freq_submissions_related_author) 
activity_authors <- aggregate(activity_authors$count, by = list(activity_authors$author), FUN = sum) %>%
  arrange(desc(x))

#Portion of unique users in subreddits
freq_comments_in_subreddits = freq_comments_related_author_in_subreddits %>% 
  left_join(freq_comments_related_subreddit, by = "subreddit")
freq_comments_in_subreddits$portion = freq_comments_in_subreddits$count.x/freq_comments_in_subreddits$count.y
freq_comments_in_subreddits_sum <- freq_comments_in_subreddits %>%
  count(subreddit) %>%
  arrange(desc(n)) %>%
  slice_head(n = 100)

freq_submissions_in_subreddits = freq_submissions_related_author_in_subreddits %>% 
  left_join(freq_submissions_related_subreddit, by = "subreddit")
freq_submissions_in_subreddits$portion = freq_submissions_in_subreddits$count.x/freq_submissions_in_subreddits$count.y
freq_submissions_in_subreddits_sum <- freq_submissions_in_subreddits %>%
  count(subreddit) %>%
  arrange(desc(n)) %>%
  slice_head(n = 100)

related_subreddits_by_user <- full_join(freq_comments_in_subreddits_sum, freq_submissions_in_subreddits_sum, by = "subreddit")
related_subreddits_by_user[is.na(related_subreddits_by_user)] <- 0
related_subreddits_by_user$overall <- rowSums(related_subreddits_by_user[,c(2:3)])/2

#Wordcloud of top 100 related subreddits
wordcloud(words = related_subreddits_by_user$subreddit, freq = related_subreddits_by_user$overall, min.freq = 10, max.words = 100, scale=c(4,.5), 
          random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))

#Export related subreddits
write.csv2(related_subreddits_by_user,"Data/related_subreddits_by_user.csv", row.names = FALSE)
