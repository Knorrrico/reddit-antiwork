library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(dplyr)
library(tidytext)

submissions <- read.csv2("Data/submissions.csv", sep = ";", colClasses=c(NA))
comments <- read.csv2("Data/comments.csv", sep = ";", colClasses=c(NA))

#Word Frequency
#Only text submissions
submissions_selftext = submissions %>%
  filter(is_self == "True")

#Custom stop words
custom_stop_words <- c("#x200b","amp","gt","r","&gt;")
custom_stop_words = tokens(custom_stop_words)

#Creating a corpus for titles,comments and text submissions
corpus_submissions_titel <- corpus(submissions, docid_field = "id", text_field = "title", meta = "link_id")
corpus_submissions_selftext <- corpus(submissions_selftext, docid_field = "id", text_field = "selftext", meta = "link_id")
corpus_comments <- corpus(comments, docid_field = "id", text_field = "body", meta = "link_id")

#Tokenization of corpora
tokens_submissions_title <- tokens(corpus_submissions_titel, remove_punct = TRUE,
                                   remove_symbols = TRUE, remove_url = TRUE)
tokens_submissions_selftext <- tokens(corpus_submissions_selftext, remove_punct = TRUE, 
                                     remove_symbols = TRUE, remove_url = TRUE )
tokens_comments <- tokens(corpus_comments, remove_punct = TRUE, 
                          remove_symbols = TRUE , remove_url = TRUE)

#Clean remaining Unicode errors
tokens_submissions_title = tokens_remove(tokens_submissions_title, custom_stop_words)
tokens_submissions_selftext = tokens_remove(tokens_submissions_selftext, custom_stop_words)
tokens_comments = tokens_remove(tokens_comments, custom_stop_words)

#Number of submissions that contain n% of tokens
dfm_comments <- dfm(tokens_comments)
dfm_comments_grouped <- dfm_comments %>%
  dfm_group(link_id)
tokens_in_post<- ntoken(dfm_comments_grouped)
tokens_in_post <- as.data.frame(tokens_in_post)
tokens_in_post <- tokens_in_post %>%
  arrange(desc(tokens_in_post))
tokens_in_post$cumulative <- cumsum(tokens_in_post$tokens_in_post)
tokens_in_post$cumulative_percentage <- tokens_in_post$cumulative/sum(tokens_in_post$tokens_in_post) 
tokens_in_post$percentage <- tokens_in_post$tokens_in_post/sum(tokens_in_post$tokens_in_post)
tokens_in_post = tibble::rownames_to_column(tokens_in_post, "link_id")

#Keep submissions which make 50% overall by comments/tokens
dist_comments_popular <- read.csv2("Data/dist_comments_popular.csv", sep = ";", colClasses=c(NA))

table(tokens_in_post$cumulative_percentage<=.5)
tokens_in_post_top <- tokens_in_post %>%
  slice_head(n = 1836)
comments_word_ratio <- tokens_in_post_top %>% 
  inner_join(dist_comments_popular, by = "link_id")
comments_word_ratio$ratio <- comments_word_ratio$tokens_in_post/comments_word_ratio$count
comments_word_ratio$ratio_percentage <- (comments_word_ratio$cumulative_percentage.x-comments_word_ratio$cumulative_percentage.y)*100

write.csv2(comments_word_ratio,"Data/comments_word_ratio.csv", row.names = FALSE)

#Remove stop words
tokens_submissions_title = tokens_remove(tokens_submissions_title, pattern = stopwords("en"))
tokens_submissions_selftext = tokens_remove(tokens_submissions_selftext, pattern = stopwords("en"))
tokens_comments = tokens_remove(tokens_comments, pattern = stopwords("en"))

#Wordstemms
tokens_submissions_title = tokens_wordstem(tokens_submissions_title, language = quanteda_options("language_stemmer"))
tokens_submissions_selftext = tokens_wordstem(tokens_submissions_selftext, language = quanteda_options("language_stemmer"))
tokens_comments = tokens_wordstem(tokens_comments, language = quanteda_options("language_stemmer"))

#Create a document feature matrix
dfm_submissions_title <- dfm(tokens_submissions_title)
dfm_submissions_title = dfm_submissions_title

dfm_submissions_selftext <- dfm(tokens_submissions_selftext)
dfm_submissions_selftext = dfm_submissions_selftext 

dfm_comments <- dfm(tokens_comments)
dfm_comments = dfm_comments %>%
  dfm_trim(min_docfreq =  2)

#Get overall word frequencies
freq_terms_title <- textstat_frequency(dfm_submissions_title)
freq_terms_selftext <- textstat_frequency(dfm_submissions_selftext)
freq_terms_comments <- textstat_frequency(dfm_comments)

write.csv2(freq_terms_comments,"Data/term_frequency.csv", row.names = FALSE)

#Wordcloud Top 100
wordcloud(words = freq_terms_comments$feature, freq = freq_terms_comments$frequency, min.freq = 100, max.words = 100, 
          random.order = FALSE, rot.per = 0.35, colors = brewer.pal(8, "Dark2"))

textplot_wordcloud(dfm_comments, min_count = 20, max_words = 100, color = rev(RColorBrewer::brewer.pal(10, "RdBu")))
