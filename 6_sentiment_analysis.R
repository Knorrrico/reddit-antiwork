library(tidytext)
library(dplyr)
library(stringr)
library(textdata)
library(tidyr)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)
library(reshape2)
library(vader)

comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))

#Sentiment analysis of overall terms in comments
#Tokenize comments
sentiment_terms <- unnest_tokens(comments, output = "word", input = 2)

#Sentiment Score of terms
sentiment_score <- sentiment_terms %>%
  inner_join(get_sentiments("bing")) %>%
  count(word, sentiment) %>%
  spread(sentiment, n , fill = 0) %>%
  mutate(sentiment = positive - negative) %>%
  arrange(desc(sentiment))
  
write.csv2(sentiment_score,"Data/sentiment_score.csv", row.names = FALSE)

#plot most frequent words n=100
ggplot(sentiment_score, aes(sentiment, word)) +
  geom_col(show.legend = FALSE) +
  theme(text = element_text(size=10),
        axis.text.x = element_text(angle=90, hjust=1))
  
#pos/neg sentiment + absolut frequency
freq_sentiment_terms <- sentiment_terms %>% 
  inner_join(get_sentiments("bing")) %>%
  count(word, sentiment, sort = TRUE)  %>%
  ungroup()

#Top n (absolute) sentiment words
freq_sentiment_terms %>% 
  group_by(sentiment) %>%
  top_n(50) %>%
  ungroup %>%
  mutate(word = reorder(word, n)) %>%
  ggplot(aes(word, n, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~sentiment, scales = "free_y") +
  labs(y = "Contribute to sentiment",
       x = NULL) +
  coord_flip()

#wordcloud of sentiments
sentiment_terms %>% 
  inner_join(get_sentiments("bing")) %>%
  count(word, sentiment, sort = TRUE) %>%
  acast(word ~ sentiment, value.var = "n", fill = 0) %>%
  comparison.cloud(colors = c("red2", "green4"),max.words = 100, title.size = 1)

#term over time
term_over_time <- sentiment_terms %>%
  filter(word == "depression") %>%
  count(word, created_utc)
term_over_time$created_utc = as.numeric(time(term_over_time$created_utc))
ggplot(term_over_time, aes(created_utc, n)) +
  geom_area(colour = "black", fill = "blue", alpha = .2)

#sentiment comments/submissions
comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))
comments_word_ratio <-  read.csv2("Data/comments_word_ratio.csv", sep = ";", colClasses=c(NA))

#Filter comments 
comments <- comments %>%
  filter(link_id %in% comments_word_ratio$link_id) 

#Tokenize by unnest
comments_tf <- unnest_tokens(comments, output = "word", input = 2)

comment_sentiment <- comments_tf %>% 
  inner_join(get_sentiments("bing"))

comment_sentiment <- comment_sentiment %>%
  count(sentiment, link_id)

total_word_count <- comments_tf %>%
  count(link_id)

comment_sentiment <- comment_sentiment %>%
  right_join(total_word_count, by = "link_id") %>%
  arrange(desc(n.x))

#Sentiment difference
comment_sentiment$ratio <- comment_sentiment$n.x/comment_sentiment$n.y

comment_sentiment$sentiment[comment_sentiment$sentiment == "positive"] <- "TRUE"
comment_sentiment$sentiment[comment_sentiment$sentiment == "negative"] <- "FALSE"

comment_sentiment <- comment_sentiment %>%
  mutate(n.x = ifelse(sentiment, n.x, -n.x))

comment_sentiment_ratio <- aggregate(comment_sentiment$n.x, by = list(comment_sentiment$link_id), FUN = sum) %>%
  arrange(desc(x))

names(comment_sentiment_ratio)[1] <- "link_id"

comment_sentiment_ratio <- comment_sentiment_ratio %>%
  right_join(total_word_count, by = "link_id")

comment_sentiment_ratio$ratio <- comment_sentiment_ratio$x/comment_sentiment_ratio$n

#AFINN sentiment mean
sentiment_mean <- comments_tf %>%
  inner_join(get_sentiments("afinn")) %>%
  group_by(link_id) %>%
  summarize(sent=mean(value), n=n()) %>%
  arrange(desc(n)) %>%
  head(1500) %>%
  arrange(desc(sent))

