library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(dplyr)
library(tidytext)

comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))
comments_ref <- read.csv2("Data/comments_ref.csv", sep = ";", colClasses=c(NA))

#Custom stop words
custom_stop_words <- c("#x200b","amp","gt","r","&gt;")
custom_stop_words = tokens(custom_stop_words)

#Create Corpus
corpus_comments <- corpus(comments, docid_field = "id", text_field = "body", meta = list(link_id = "link_id"))

#Tokenization of corpora
tokens_comments <- tokens(corpus_comments, remove_punct = TRUE, remove_symbols = TRUE , remove_url = TRUE)
tokens_comments = tokens_remove(tokens_comments, custom_stop_words)

#Term frequency
tokens_comments_stem = tokens_wordstem(tokens_comments, language = quanteda_options("language_stemmer"))
dfm_comments <- dfm(tokens_comments_stem)
dfm_comments = dfm_comments %>%
  dfm_trim(min_docfreq =  2)

freq_terms <- textstat_frequency(dfm_comments)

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

keywords <- textstat_keyness(dfm_comments_and_ref, target = "antiwork", measure = c("lr"))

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

keyword_year <- "2021" #choose 2019, 2020 or 2021
keywords_year <- textstat_keyness(dfm_comments_year, target = keyword_year, measure = c("lr"))

#AFINN sentiment mean
comments_unnest <- unnest_tokens(comments, output = "word", input = body)

sentiment_mean <- comments_unnest %>%
  inner_join(get_sentiments("afinn")) %>%
  group_by(link_id) %>%
  summarize(sent=mean(value), n=n()) %>%
  arrange(desc(n)) %>%
  head(10) %>%
  arrange(desc(sent))

#n-grams
ngrams <- tokens_ngrams(tokens_comments, n = 2:3)
dfm_ngrams <- dfm(ngrams)
freq_ngrams <- textstat_frequency(dfm_ngrams)

#Keywords in context
kwic_wildcard <- kwic(tokens_comments, pattern = "ubi", valuetype = "glob", window = 50)
kwic_phrase <- kwic(tokens_comments, pattern = phrase("video game*"), valuetype = "glob", window = 80)