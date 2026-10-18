library(digest)
library(dplyr)

#Pseudonymise with a secret salt, so hashes cannot be reproduced by hashing known usernames.
#Set the salt outside the code, e.g. in ~/.Renviron: ANON_SALT=<long random string>
salt <- Sys.getenv("ANON_SALT")
if (salt == "") stop("Set the environment variable ANON_SALT before running this script.")
salted_hash <- function(x) {
  vapply(x, function(v) digest(paste0(salt, v), algo = "sha256"), character(1), USE.NAMES = FALSE)
}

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

hash_author$hash_auth <- salted_hash(hash_author$author)
hash_link_id$hash_Link_id <- salted_hash(hash_link_id$link_id)
hash_id$hash_id <- salted_hash(hash_id$id)
hash_parent$hash_parent <- salted_hash(hash_parent$parent_id)

comments_anonym <- inner_join(comments, hash_author, by = "author")
comments_anonym <- inner_join(comments_anonym, hash_link_id, by = "link_id")
comments_anonym <- inner_join(comments_anonym, hash_id, by = "id")
comments_anonym <- inner_join(comments_anonym, hash_parent, by = "parent_id")

comments_anonym$author <- comments_anonym$hash_auth
comments_anonym$link_id <- comments_anonym$hash_link_id
comments_anonym$id <- comments_anonym$hash_id
comments_anonym$parent_id <- comments_anonym$hash_parent
#permalink is dropped: it contains the original submission and comment IDs
comments_anonym <- select(comments_anonym, author, body, created_utc, id, link_id, parent_id, subreddit)

#Anonymize submissions by list
hash_id <- submissions %>%
  group_by(id) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author <- submissions %>%
  group_by(author) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

hash_author$hash_auth <- salted_hash(hash_author$author)
hash_id$hash_id <- salted_hash(hash_id$id)

submissions_anonym <- inner_join(submissions, hash_author, by = "author")
submissions_anonym <- inner_join(submissions_anonym, hash_id, by = "id")

submissions_anonym$author <- submissions_anonym$hash_auth
submissions_anonym$id <- submissions_anonym$hash_id
#permalink is dropped: it contains the original submission ID
submissions_anonym <- select(submissions_anonym, author, created_utc, id, is_self, subreddit, title)

write.csv2(comments_anonym,"Data/comments_anonym.csv", row.names = FALSE)
write.csv2(submissions_anonym,"Data/submissions_anonym.csv", row.names = FALSE)
