library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(dplyr)
library(tidytext)
library(tidyr)
library(ggplot2)
library(igraph)
library(ggraph)
library(grid)
library(stringr)

submissions <- read.csv2("Data/submissions.csv", sep = ";", colClasses=c(NA))
comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))

#Custom stop words
custom_stop_words <- c("#x200b","amp","gt","r","&gt;")
custom_stop_words = tokens(custom_stop_words)

#Create Corpus
corpus_comments <- corpus(comments, docid_field = "id", text_field = "body", meta = list(link_id = "link_id"))

#Tokenization of corpora
tokens_comments <- tokens(corpus_comments, remove_punct = TRUE, remove_symbols = TRUE , remove_url = TRUE)
tokens_comments = tokens_remove(tokens_comments, custom_stop_words)

#Keywords-in-context, correlation and n-grams
#Keywords in context
kwic_wildcard <- kwic(tokens_comments, pattern = "ubi", valuetyp = "glob", window = 50)
kwic_regex <- kwic(tokens_comments, pattern = "labor", valuetyp = "regex", window = 10)
kwic_fixed <- kwic(tokens_comments, pattern = "poverty", valuetyp = "fixed", window = 60)
kwic_phrase <- kwic(tokens_comments, pattern = phrase("video game*"), valuetyp = "glob", window = 80)

#Co-occurence of words in documents
tokens_comments = tokens_comments %>%
  tokens_remove(pattern = stopwords("en"))
dfm_comments = dfm(tokens_comments)
dfm_comments <- dfm_trim(dfm_comments, min_termfreq = 20)
fcm_comments <- fcm(dfm_comments, count = "frequency")
topfeatures(fcm_comments)

feat <- names(topfeatures(fcm_comments, 50))
fcm_comments_select <- fcm_select(fcm_comments, pattern = feat , selection = "keep")

fcm_comments_select <- as.data.frame(fcm_comments_select)
dim(fcm_comments_select)
size <- log(colSums(dfm_select(fcm_comments, feat, selection = "keep")))
set.seed(144)
textplot_network(fcm_comments_select, min_freq = 0.8, vertex_size = size / max(size)*5)

#n-grams
ngrams <- tokens_ngrams(tokens_comments, n = 2:4)
dfm_ngrams <- dfm(ngrams)
freq_ngrams <- textstat_frequency(dfm_ngrams)

#selective ngrams
tokens_comments_bigram <- tokens_compound(tokens_comments, pattern = phrase("lazy *"))
tokens_comments_bigram <- tokens_select(tokens_comments_bigram, pattern = phrase("lazy*"))
dfm_comments_bigram <- dfm(tokens_comments_bigram)
freq_bigram_select <- textstat_frequency(dfm_comments_bigram)

#Saving and trimming n-gram df
write.csv2(freq_ngrams,"Data/freq_ngrams.csv", row.names = FALSE)
freq_ngrams <- read.csv2("Data/freq_ngrams.csv", 
                                  sep = ";", colClasses=c(NA))
freq_ngrams_pop = freq_ngrams %>%
  filter(frequency >= 100)
write.csv2(freq_ngrams_pop,"Data/freq_ngrams_pop.csv", row.names = FALSE)

freq_ngrams_pop <- read.csv2("Data/freq_ngrams_pop.csv", 
                         sep = ";", colClasses=c(NA))

#tidy n-gram
comments_word_ratio <- read.csv2("Data/comments_word_ratio.csv", sep = ";", colClasses=c(NA))

comments_top <- comments %>%
  filter(link_id %in% comments_word_ratio$link_id)

tidy_bigrams <-  comments_top %>%
  group_by(id) %>%
  unnest_tokens(token = "ngrams", n = 2, output = "bigram", input = 2)

tidy_bigrams %>%
  count(bigram, sort = TRUE)

tidy_bigrams <- tidy_bigrams %>%
  separate(bigram, c("word1","word2"), sep = " ")

write.csv2(tidy_bigrams,"Data/tidy_bigrams.csv", row.names = FALSE)

data("stop_words")
stop_words <- stop_words[-c(1136), ] #remove work from dict
custom_stop_words <- c("#x200b","amp","gt","r","&gt;")
custom_stop_words <- as.data.frame(custom_stop_words)

tidy_bigrams <- tidy_bigrams %>%
  filter(!word1 %in% stop_words$word) %>%
  filter(!word2 %in% stop_words$word)

tidy_bigrams <- tidy_bigrams %>%
  filter(!word1 %in% custom_stop_words$custom_stop_words) %>%
  filter(!word2 %in% custom_stop_words$custom_stop_words)

tidy_bigrams_count <- tidy_bigrams %>%
  count(word1, word2, sort = TRUE)

tidy_bigrams_count <- tidy_bigrams_count %>%
  drop_na()

#Bigram Network
tidy_bigrams_graph <- tidy_bigrams_count %>%
  filter(n > 200,
         !str_detect(word1, "\\d"),
         !str_detect(word2, "\\d")) %>%
  graph_from_data_frame()

set.seed(144)

a <- grid::arrow(type = "closed", length = unit(.05, "inches"))

ggraph(tidy_bigrams_graph, layout = "fr") +
  geom_edge_link(aes(edge_alpha = n ), show.legend = FALSE, 
                 arrow = a, end_cap = circle( 0.1, 'inches')) +
  geom_node_point(color = "lightblue", size = 1) +
  geom_node_text(aes(label = name), size = 3) +
  theme_void()

#Collocation
collocation_comments <- tokens_select(tokens_comments, 
                                valuetype = "regex", 
                                case_insensitive = FALSE, 
                                padding = TRUE) %>% 
  textstat_collocations(min_count = 100)
