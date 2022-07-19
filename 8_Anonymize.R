library(digest)
library(dplyr)

comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))
submissions <- read.csv2("Data/submissions.csv", sep = ";", colClasses=c(NA))

#Anonymize comments by list
hash_link_id <- comments %>%
  group_by(link_id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author <- comments %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_id <- comments %>%
  group_by(id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_parent <- comments %>%
  group_by(parent_id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author$hash_auth <- sapply(hash_author$author, digest)
hash_link_id$hash_Link_id <- sapply(hash_link_id$link_id, digest)
hash_id$hash_id <- sapply(hash_id$id, digest)
hash_parent$hash_parent <- sapply(hash_parent$parent_id, digest)

comments_anonym <- inner_join(comments, hash_author, by = "author")
comments_anonym <- inner_join(comments_anonym, hash_link_id, by = "link_id")
comments_anonym <- inner_join(comments_anonym, hash_id, by = "id")
comments_anonym <- inner_join(comments_anonym, hash_parent, by = "parent_id")

comments_anonym$author <- comments_anonym$hash_auth
comments_anonym$link_id <- comments_anonym$hash_link_id
comments_anonym$id <- comments_anonym$hash_id
comments_anonym$parent_id <- comments_anonym$hash_parent
comments_anonym <- select(comments_anonym, 1, 2, 3, 4, 5, 7,)

#Anonymize submissions by list
hash_id <- submissions %>%
  group_by(id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author <- submissions %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author$hash_auth <- sapply(hash_author$author, digest)
hash_id$hash_id <- sapply(hash_id$id, digest)

submissions_anonym <- inner_join(submissions, hash_author, by = "author")
submissions_anonym <- inner_join(submissions_anonym, hash_id, by = "id")

submissions_anonym$author <- submissions_anonym$hash_auth
submissions_anonym$id <- submissions_anonym$hash_id
submissions_anonym <- select(submissions_anonym, 1, 2, 3, 4, 5, 7, 8,)

write.csv2(comments_anonym,"Data/comments_anonym.csv", row.names = FALSE)
write.csv2(submissions_anonym,"Data/submissions_anonym.csv", row.names = FALSE)
