library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(dplyr)
library(tidytext)
library(ggplot2)
library(patchwork)
library(wordcloud)
library(RColorBrewer)

comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))
comments_ref <- read.csv2("Data/comments_ref.csv", sep = ";", colClasses=c(NA))

#Subreddit specific keywords in comments
#Custom stop words
custom_stop_words <- c("#x200b","amp","gt","r","&gt;")
custom_stop_words = tokens(custom_stop_words)

#Reduce date to only year
comments_year <- comments
comments_year$created_utc = format(as.Date(comments_year$created_utc, format = "%Y-%m-%d"),"%Y")

comments_ref_year <- comments_ref
comments_ref_year$created_utc = format(as.Date(comments_ref_year$created_utc, format = "%Y-%m-%d"),"%Y")

#Create corpus and ref_corpus
comments_year <- select(comments_year, body, created_utc, id, subreddit)
comments_ref_year <- select(comments_ref_year, body, created_utc, id, subreddit)
comments_and_ref <- rbind(comments_year, comments_ref_year)
corpus_comments_and_ref <- corpus(comments_and_ref, text_field = "body", 
                                  meta = list(subreddit = "subreddit"))

#Keywords of antiwork
tokens_comments_and_ref <- tokens(corpus_comments_and_ref, remove_punct = TRUE, 
                                  remove_symbols = TRUE, remove_url = TRUE) %>%
                              tokens_remove(pattern = stopwords("en")) %>%
                              tokens_group(groups = subreddit)
tokens_comments_and_ref = tokens_remove(tokens_comments_and_ref, custom_stop_words)
tokens_comments_and_ref = tokens_wordstem(tokens_comments_and_ref, language = quanteda_options("language_stemmer"))
dfm_comments_and_ref <- dfm(tokens_comments_and_ref)
dfm_comments_and_ref <- dfm_trim(dfm_comments_and_ref, min_termfreq = 2)

key_comments_and_ref <- textstat_keyness(dfm_comments_and_ref, target = "antiwork", measure = c("lr"))
textplot_keyness(key_comments_and_ref)
textstat_summary(dfm_comments_and_ref)

#write.csv2(key_comments_and_ref,"Data/keywords.csv", row.names = FALSE)

#Exclude terms work, job for visualization
key_comments_and_ref = key_comments_and_ref %>%
  filter(!feature %in% c("work", "job"))

wordcloud(words = key_comments_and_ref$feature, freq = key_comments_and_ref$G2, scale=c(4,.5), min.freq = 100, max.words = 200, 
          random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))

#Keywords by year
corpus_comments_year <- corpus(comments_year, text_field = "body", 
                                  meta = list(created_utc = "created_utc"))

tokens_comments_year <- tokens(corpus_comments_year,remove_punct = TRUE,
                                     remove_symbols = TRUE, remove_url = TRUE) %>%
                                 tokens_remove(pattern = stopwords("en")) %>%
                                 tokens_group(groups = created_utc)
tokens_comments_year = tokens_remove(tokens_comments_year, custom_stop_words)
tokens_comments_year = tokens_wordstem(tokens_comments_year, language = quanteda_options("language_stemmer"))
dfm_comments_year <- dfm(tokens_comments_year)

key_comments_2019 <- textstat_keyness(dfm_comments_year, target = "2019", measure = c("lr"))
key_comments_2020 <- textstat_keyness(dfm_comments_year, target = "2020", measure = c("lr"))
key_comments_2021 <- textstat_keyness(dfm_comments_year, target = "2021", measure = c("lr"))

#plot top 20
key_comments_2019 <- key_comments_2019 %>%
  top_n(20, G2) %>%
  mutate(feature = reorder(feature, G2))
plot_2019 <- ggplot(key_comments_2019, aes(feature, G2))+
  geom_col() +
  coord_flip()
key_comments_2020 <- key_comments_2020 %>%
  top_n(20, G2) %>%
  mutate(feature = reorder(feature, G2))
plot_2020 <- ggplot(key_comments_2020, aes(feature, G2))+
  geom_col() +
  coord_flip()
key_comments_2021 <- key_comments_2021 %>%
  top_n(20, G2) %>%
  mutate(feature = reorder(feature, G2))
plot_2021 <- ggplot(key_comments_2021, aes(feature, G2))+
  geom_col() +
  coord_flip()

plot_yearly <- (plot_2019 + plot_2020 + plot_2021) +
  plot_annotation(title = "yearly keywords") +
  theme(plot.title = element_text(hjust = 10))
plot_yearly

write.csv2(key_comments_2019,"Data/keywords_2019.csv", row.names = FALSE)
write.csv2(key_comments_2020,"Data/keywords_2020.csv", row.names = FALSE)
write.csv2(key_comments_2021,"Data/keywords_2021.csv", row.names = FALSE)

