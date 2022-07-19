library(dplyr)
library(tidytext)
comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))
comments_word_ratio <-  read.csv2("Data/comments_word_ratio.csv", sep = ";", colClasses=c(NA))
submissions <- read.csv2("Data/submissions.csv", sep = ";", colClasses=c(NA))

#Using tf_idf to filter relevant submissions by keywords
#tf-idf for comments in top 1552 submissions
#List of codes
#Filter comments
comments <- comments %>%
  filter(link_id %in% comments_word_ratio$link_id) 

#Tokenize by unnest
comments_tf <- unnest_tokens(comments, output = "token", input = 2)

#Grouped by submissions
comments_tf_idf <- comments_tf %>%
 group_by(token, link_id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

#tf_idf of top 1552 documents
comments_tf_idf <- comments_tf_idf %>%
  bind_tf_idf(token, link_id, count) %>%
  arrange(desc(count))

write.csv2(comments_tf_idf, "Data/comments_tf_idf.csv", row.names = FALSE)

#Filter by Keywords/Count
comments_tf_idf %>%
  filter(token == "mcdonalds") %>%
  arrange(desc(tf_idf))
comments_tf %>%
  filter(link_id == "t3_du3obr")

#Export csv
write.csv2(comments_tf_idf, "Data/topic_.csv", row.names = FALSE)
