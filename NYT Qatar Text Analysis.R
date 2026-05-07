setwd("~/Desktop/Dissertation/R Code")
nyt_q_data_clean <- read.csv("nyt_q_data_clean.csv")

#Creating a phase variable to categorise articles into distinct 
#phases based on the World Cup dates
nyt_q_data_clean$web_publication_date <- 
  as.Date(nyt_q_data_clean$web_publication_date)

nyt_q_data_clean <- nyt_q_data_clean %>%
  mutate(tournament_phase = ifelse(web_publication_date < 
                                     as.Date("2022-11-20"), 
                                   "1_Pre-Tournament",
                                   ifelse(web_publication_date <= 
                                            as.Date("2022-12-18"), 
                                          "2_During Tournament", 
                                          "3_Post-Tournament")))

#Converting it to a factor so that R treats it as a categorical variable
nyt_q_data_clean$tournament_phase <- as.factor(nyt_q_data_clean$tournament_phase)

#Plotting a histogram to observe the distribution of articles across time
hist(nyt_q_data_clean$web_publication_date, 
     breaks = "months",
     freq = TRUE,
     col = "darkblue",
     border = "white",
     format = "%m-%y",
     main = "Articles Published by Month (Qatar, NYT)",
     xlab = "Publication Date",
     ylab = "Number of Articles")

#Number of articles published per phase
nrow(nyt_q_data_clean[nyt_q_data_clean$tournament_phase == "1_Pre-Tournament", ])
nrow(nyt_q_data_clean[nyt_q_data_clean$tournament_phase == "2_During Tournament", ])
nrow(nyt_q_data_clean[nyt_q_data_clean$tournament_phase == "3_Post-Tournament", ])

#Inspecting article titles to gain insight in the increase of articles 
#published in February 2023, outside of the tournament period
nyt_q_data_clean$web_title[
  nyt_q_data_clean$web_publication_date >= as.Date("2023-02-01") &
    nyt_q_data_clean$web_publication_date <= as.Date("2023-02-28")]

#Converting to corpus
nyt_q_corpus <- corpus(nyt_q_data_clean, text_field = "body_text")
head(docvars(nyt_q_corpus))

#Tokenizing
nyt_q_tokens <- nyt_q_corpus %>% 
  tokens(remove_punct = T,
         remove_symbols = T,
         remove_url = T,
         remove_numbers = T)

head(nyt_q_tokens)

#Converting to a data frame
nyt_q_dfm <- nyt_q_tokens %>% 
  dfm() %>%
  dfm_remove(stopwords("en")) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Removing noise by identifying commonly used words without substantive meaning
topfeatures(nyt_q_dfm, n = 200)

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

nyt_q_nn_dfm <- nyt_q_tokens %>% 
  dfm() %>%
  dfm_remove(pattern=c(stopwords("en"), custom_noise)) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Filtering the dfm to only keep articles that have 
#at least 1 word left after removing noise
nyt_q_nn_dfm_clean <- dfm_subset(nyt_q_nn_dfm, ntoken(nyt_q_nn_dfm) > 0)

#Calculating the number of articles in the final cleaned dataset
ndoc(nyt_q_nn_dfm_clean)

#Converting the date variable into a continuous timeline anchored at 0
nyt_q_meta_df <- docvars(nyt_q_nn_dfm_clean)
nyt_q_meta_df$date_numeric <- as.numeric(
  difftime(nyt_q_meta_df$web_publication_date, 
           min(nyt_q_meta_df$web_publication_date), 
           units = "days"))

#Running a k-test to determine the appropriate number of topics for 
#structured topic modeling
nyt_q_ktest <- convert(nyt_q_nn_dfm_clean, to = "stm")
nyt_q_ktest$meta$date_numeric <- nyt_q_meta_df$date_numeric

nyt_q_k_search <- searchK(nyt_q_ktest$documents,
                          vocab = nyt_q_ktest$vocab,
                          K = c(5, 10, 15, 20),
                          prevalence = ~s(date_numeric),
                          data = nyt_q_ktest$meta,
                          seed = 12345)
plot(nyt_q_k_search)

#Running structured topic modeling
nyt_q_stm_nn_out <- stm(documents = nyt_q_nn_dfm_clean,
                        prevalence = ~s(date_numeric),
                        data = nyt_q_meta_df,
                        K = 15,
                        seed = 12345)

plot(nyt_q_stm_nn_out)

#Inspecting representative words per topic
labelTopics(nyt_q_stm_nn_out)

#Findings excerpts from articles best representing the human rights focus topic
colnames(nyt_q_meta_df)
nyt_q_aligned_texts <- as.character(nyt_q_corpus)[docnames(nyt_q_nn_dfm_clean)]

findThoughts(nyt_q_stm_nn_out,
             texts = nyt_q_aligned_texts,
             topics = 6,
             n = 5)

#Assigning custom labels per topic
nyt_q_custom_labels <- c(
  "American National Team", 
  "Tournament Recap", 
  "Gulf Nations at FWC",
  "Qatari Foreign Politics",
  "Workers' Rights",
  "Middle East Politics",
  "Match Coverage",
  "Hosting Focus",
  "Tournament Atmosphere",
  "Women's Football",
  "Moroccan National Team",
  "Qatargate Corruption", 
  "FIFA Institutional Politics",
  "Club Football", 
  "Popular Culture")

#Plotting STM outcomes
plot(nyt_q_stm_nn_out,
     custom.labels = nyt_q_custom_labels,
     main = "Topic Proportions (Qatar, NYT)",
     xlab = "Expected Topic Proportion")

par(mfrow = c(1,1))

#Observing respective topic proportions
nyt_q_topic_props <- colMeans(nyt_q_stm_nn_out$theta)

data.frame(
  Topic = 1:15,
  Label = nyt_q_custom_labels,
  Proportion = nyt_q_topic_props) %>%
  arrange(desc(Proportion))

#Visualising results
nyt_q_topic_data <- make.dt(nyt_q_stm_nn_out, meta = nyt_q_meta_df)

ggplot(nyt_q_topic_data, aes(x = web_publication_date)) +
  
  #Topic 2 (World Cup Focus): Blue Line with Blue Shading
  geom_smooth(aes(y = Topic2, fill = "World Cup Focus (Topic 2)"), 
              se = TRUE, 
              color = "navy",
              alpha = 0.2,          
              linewidth = 1) +  
  
  #Topic 5 (Human Rights Focus): Red Line with Red Shading
  geom_smooth(aes(y = Topic5, fill = "Human Rights Focus (Topic 5)"), 
              se = TRUE,
              color = "maroon",
              alpha = 0.2,
              linewidth = 1) +
  
  #The World Cup Start and End Date Lines
  geom_vline(xintercept = as.Date("2022-11-20"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  annotate("text", x = as.Date("2022-11-20"), y = Inf, label = "Start Date", 
           vjust = 1.8, hjust = -0.1, size = 2.5, color = "darkgray") +
  
  geom_vline(xintercept = as.Date("2022-12-18"), 
             linetype = "dashed", color = "darkgray", linewidth = 1)+
  annotate("text", x = as.Date("2022-12-18"), y = Inf, label = "End Date", 
           vjust = 1.8, hjust = -0.1, size = 2.5, color = "darkgray") +
  
  #Cleaning up the details and adding labels
  theme_minimal() +
  labs(title = "Topic Prevalence Over Time (Qatar, NYT)",
       x = "Date",
       y = "Predicted Topic Proportion",
       fill = "Topic") +
  theme(legend.position = "bottom",
        text = element_text(size = 12),
        plot.title = element_text(face = "bold"))


#Estimating the significance of the phases
nyt_q_phase_effects <- estimateEffect(
  formula = 1:15 ~ tournament_phase, 
  stmobj = nyt_q_stm_nn_out,
  metadata = nyt_q_meta_df)

summary(nyt_q_phase_effects, topics=5)

#Sentiment Analysis

#Tokenising the text so that there is one row per word per article
nyt_q_tidy_articles <- nyt_q_data_clean %>%
  mutate(web_publication_date = as.Date(web_publication_date)) %>%
  unnest_tokens(word, body_text)

#Creating sentiment scores using two dictionaries
nyt_q_compare_sentiments <- bind_rows(
  
  #AFINN (numeric scoring)
  nyt_q_tidy_articles %>% 
    inner_join(get_sentiments("afinn"), by = "word") %>% 
    group_by(web_publication_date) %>% 
    summarise(net_sentiment = mean(value),
              method = "AFINN"),
  
  #Bing (binary scoring)
  nyt_q_tidy_articles %>% 
    inner_join(get_sentiments("bing"), by = "word",
               relationship = "many-to-many") %>%
    count(web_publication_date, sentiment) %>%
    pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>% 
    mutate(net_sentiment = (positive - negative) / (positive + negative),
           method = "Bing et al.") %>%
    select(web_publication_date, net_sentiment, method))

#Calculating mean sentiment score per phase
nyt_q_compare_sentiments <- nyt_q_compare_sentiments %>%
  mutate(tournament_phase = ifelse(web_publication_date < 
                                     as.Date("2022-11-20"), 
                                   "1_Pre-Tournament",
                                   ifelse(web_publication_date <= 
                                            as.Date("2022-12-18"), 
                                          "2_During Tournament", 
                                          "3_Post-Tournament")))

nyt_q_compare_sentiments %>%
  group_by(tournament_phase, method) %>%
  summarise(mean = round(mean(net_sentiment), 3))


#Visualising the results
ggplot(nyt_q_compare_sentiments, aes(x = web_publication_date, 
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
  
  #Adding World Cup start and end date lines
  geom_vline(xintercept = as.Date("2022-11-20"), 
             linetype = "dashed", color = "darkgray", linewidth = 1) +
  geom_vline(xintercept = as.Date("2022-12-18"), 
             linetype = "dashed", color = "darkgray", linewidth = 1) +
  annotate("text", x = as.Date("2022-11-20"), y = Inf, label = "Start Date", 
           vjust = 1.8, hjust = -0.1, size = 2.5, color = "darkgray") +
  annotate("text", x = as.Date("2022-12-18"), y = Inf, label = "End Date", 
           vjust = 1.8, hjust = -0.1, size = 2.5, color = "darkgray") +
  
  #Cleaning up the details and adding labels
  theme_minimal() +
  labs(title = "Sentiment Scores Over Time (Qatar, NYT)",
       x = "Date",
       y = "Net Sentiment Score") +
  theme(plot.title = element_text(face = "bold"), 
        strip.text = element_text(face = "bold"), 
        text = element_text(size = 12))
