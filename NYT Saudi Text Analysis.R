
setwd("~/Desktop/Dissertation/R Code")
nyt_sa_data_clean <- read.csv("nyt_sa_data_clean.csv")

#Plotting a histogram to observe the distribution of articles across time
nyt_sa_data_clean$web_publication_date <- 
  as.Date(nyt_sa_data_clean$web_publication_date,
          format = "%b %d, %Y")

hist(nyt_sa_data_clean$web_publication_date, 
     breaks = "months", 
     freq = TRUE,            
     col = "brown1",     
     border = "white",
     format = "%m-%y",
     main = "Articles Published by Month (Saudi Arabia, NYT)",
     xlab = "Publication Date",
     ylab = "Number of Articles",
     xlim = as.numeric(c(as.Date("2021-07-03"), as.Date("2025-09-20"))))

#Inspecting article titles to gain insight in the increase of articles 
#published in May 2023 as a race did not take place then
nyt_sa_data_clean$web_title[
  nyt_sa_data_clean$web_publication_date >= as.Date("2023-05-01") &
    nyt_sa_data_clean$web_publication_date <= as.Date("2023-07-01")]

#Converting to corpus
nyt_sa_corpus <- corpus(nyt_sa_data_clean, text_field = "body_text")

head(docvars(gu_sa_corpus))

#Tokenizing
nyt_sa_tokens <- nyt_sa_corpus %>% 
  tokens(remove_punct = T,
         remove_symbols = T,
         remove_url = T,
         remove_numbers = T)

head(nyt_sa_tokens)

#Converting to a data frame
nyt_sa_dfm <- nyt_sa_tokens %>% 
  dfm() %>%
  dfm_remove(stopwords("en")) %>%
  dfm_trim(min_docfreq = .05,
           max_docfreq = .9,
           docfreq_type = "prop")

#Removing noise by identifying commonly used words without substantive meaning
topfeatures(nyt_sa_dfm, n=200)

custom_noise <- c("said", "it’s", "can", "just", "also", "now", "like", "says",
                  "get", "going", "go","goes","made", "make", "since", "don’t", 
                  "i’ll","really", "i’m", "that’s", "he’s", "say", "may", "you’re",
                  "though", "there’s", "told", "we’re", "yet", "v", "didn’t",
                  "can’t", "we’ve", "i’ve", "thing", "think", "here’s", "come",
                  "something", "maybe","i’d", "want", "one", "still", "much", 
                  "came", "coming", "know", "might", "they’re", "already", "got", 
                  "seen", "see", "comes", "things", "everyone", "always", 
                  "someone", "anyone", "people", "way", "website","daily", 
                  "day", "quote", "year", "new", "sometimes", "guardian’s", 
                  "guardian","crossword", "crosswords", "puzzle", "puzzles", 
                  "ios", "android","newsletters", "newsletter", "app", "roundup", 
                  "nimo", "mr", "ms", "whether", "back", "bit", "lot", "little", 
                  "enough", "almost", "every", "even", "far", "least", "never",
                  "ago", "around", "another", "today", "including", "without", 
                  "everything", "nothing", "probably", "however", "doesn’t")

nyt_sa_nn_dfm <- nyt_sa_tokens %>% 
  dfm() %>%
  dfm_remove(pattern=c(stopwords("en"), custom_noise)) %>%
  dfm_trim(min_docfreq = .05,
           max_docfreq = .9,
           docfreq_type = "prop")

#Filtering the dfm to only keep articles that have 
#at least 1 word left after removing noise
nyt_sa_nn_dfm_clean<- dfm_subset(nyt_sa_nn_dfm, ntoken(nyt_sa_nn_dfm) > 0)

#Calculating the number of articles in the final cleaned dataset
ndoc(nyt_sa_nn_dfm_clean)

#Converting the date variable into a continuous timeline anchored at 0
nyt_sa_meta_df <- docvars(nyt_sa_nn_dfm_clean)
nyt_sa_meta_df$date_numeric <- as.numeric(
  difftime(nyt_sa_meta_df$web_publication_date, 
           min(nyt_sa_meta_df$web_publication_date), 
           units = "days"))

#Checking the most robust number of topics
nyt_sa_ktest <- convert(nyt_sa_nn_dfm_clean, to = "stm")
nyt_sa_ktest$meta$date_numeric <- nyt_sa_meta_df$date_numeric

#Because the NYT Saudi corpus is relatively smaller, 
#lower topic numbers are tested
nyt_sa_k_search <- searchK(nyt_sa_ktest$documents,
                          vocab = nyt_sa_ktest$vocab,
                          K = c(3, 5, 7, 10),
                          prevalence = ~s(date_numeric),
                          data = nyt_sa_ktest$meta,
                          seed = 12345)
plot(nyt_sa_k_search)

#Running structured topic modeling
nyt_sa_stm_nn_out <- stm(documents = nyt_sa_nn_dfm_clean,
                        prevalence = ~s(date_numeric),
                        data = nyt_sa_meta_df,
                        K = 5,
                        seed = 12345)

plot(nyt_sa_stm_nn_out)

#Inspecting representative words per topic
labelTopics(nyt_sa_stm_nn_out)

#Findings excerpts from articles best representing the human rights focus topic
colnames(nyt_sa_meta_df)
nyt_sa_aligned_texts <- as.character(nyt_sa_corpus)[docnames(nyt_sa_nn_dfm_clean)]

findThoughts(nyt_sa_stm_nn_out,
             texts = nyt_sa_aligned_texts,
             topics = 5,
             n = 5)

#Assigning custom labels per topic
nyt_sa_custom_labels <- c(
  "Race Spectacle",
  "Saudi Sports Investments",
  "Middle East Politics",
  "General Sports Coverage",
  "LIV Golf")

#Plotting STM outcomes
plot(nyt_sa_stm_nn_out,
     custom.labels = nyt_sa_custom_labels,
     main = "Topic Proportions (Saudi Arabia, NYT)",
     xlab = "Expected Topic Proportion")

par(mfrow = c(1,1))

#Observing respective topic proportions
nyt_sa_topic_props <- colMeans(nyt_sa_stm_nn_out$theta)

data.frame(
  Topic = 1:5,
  Label = nyt_sa_custom_labels,
  Proportion = nyt_sa_topic_props) %>%
  arrange(desc(Proportion))

#Visualising results
nyt_sa_topic_data <- make.dt(nyt_sa_stm_nn_out, meta = nyt_sa_meta_df)

ggplot(gu_sa_topic_data, aes(x = web_publication_date)) +
  
  #Topic 1 (F1 Focus) - Bold Blue Line with Blue Shading
  geom_smooth(aes(y = Topic1, fill = "F1 Focus (Topic 1)"), 
              method = 'loess', span = 0.4,
              se = TRUE, 
              color = "navy",
              alpha = 0.2,          
              linewidth = 1) + 
  
  #Topic 2 (Human Rights) - Bold Red Line with Red Shading
  geom_smooth(aes(y = Topic2, fill = "Human Rights Focus (Topic 2)"), 
              method = 'loess', span = 0.4,
              se = TRUE,
              color = "maroon",
              alpha = 0.2,
              linewidth = 1) +
  
  #Adding the Saudi Arabia Grand Prix Dates
  geom_vline(xintercept = as.Date("2021-12-05"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2022-03-27"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2023-03-19"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2024-03-09"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2025-04-20"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  
  #Cleaning up the details and adding labels
  scale_fill_manual(values = c("Human Rights Focus (Topic 2)" = "maroon", 
                               "F1 Focus (Topic 1)" = "navy")) +
   theme_minimal() +
  labs(title = "Media Coverage Shift (Saudi Arabia, NYT)",
       x = "Timeline",
       y = "Topic Proportion",
       fill = "Topic") +
  theme(legend.position = "bottom",
        text = element_text(size = 12),
        plot.title = element_text(face = "bold"))

#Sentiment Analysis

#Tokenising the text so that there is one row per word per article
nyt_sa_tidy_articles <- nyt_sa_data_clean %>%
  mutate(web_publication_date = as.Date(web_publication_date)) %>%
  unnest_tokens(word, body_text)

#Creating sentiment scores using two dictionaries
nyt_sa_compare_sentiments <- bind_rows(
  
  #AFINN (numeric scoring)
  nyt_sa_tidy_articles %>% 
    inner_join(get_sentiments("afinn"), by = "word") %>% 
    group_by(web_publication_date) %>% 
    summarise(net_sentiment = mean(value),
              method = "AFINN"),
  
  #Bing (binary scoring)
  nyt_sa_tidy_articles %>% 
    inner_join(get_sentiments("bing"), by = "word",
               relationship = "many-to-many") %>%
    count(web_publication_date, sentiment) %>%
    pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>% 
    mutate(net_sentiment = (positive - negative) / (positive + negative),
           method = "Bing et al.") %>%
    select(web_publication_date, net_sentiment, method))


#Visualising the results
ggplot(nyt_sa_compare_sentiments, aes(x = web_publication_date, 
                                     y = net_sentiment)) +
  geom_hline(yintercept = 0, 
             linetype = "solid", color = "darkgray", linewidth = 1) +
  geom_point(color = "orange", alpha = 0.3, size = 0.75) +
  geom_smooth(se = TRUE, 
              color = "darkorange",
              fill = "darkorange",
              alpha = 0.2, 
              linewidth = 1) +
  
  #Splitting the graph into separate AFINN and Bing panels
  facet_wrap(~ method, ncol = 1, scales = "free_y") +
  
  #Adding Saudi Arabia Grand Prix dates
  geom_vline(xintercept = as.Date("2021-12-05"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2022-03-27"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2023-03-19"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2024-03-09"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  geom_vline(xintercept = as.Date("2025-04-20"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  
  #Cleaning up the details and adding labels
  theme_minimal() +
  labs(title = "Sentiment Scores Over Time (Saudi Arabia, NYT)",
       x = "Date",
       y = "Net Sentiment Score") +
  theme(plot.title = element_text(face = "bold"), 
        strip.text = element_text(face = "bold"), 
        text = element_text(size = 12))
