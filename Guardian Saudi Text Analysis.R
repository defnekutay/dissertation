
#Creating a dataset for Qatar World Cup (5 months before and after)
gu_api_key()
gu_out_sagp <- gu_content(
  query='"saudi" AND ("grand prix" OR "formula one" OR "formula 1" OR "F1" OR "fia")',
  from_date="2021-07-03",
  to_date="2025-09-20")

#Streamlining the dataset with only the essential variables 
#to help reduce processing times
gu_out_sagp_clean <- gu_out_sagp %>%
  select(
    id, 
    type,
    web_publication_date,
    section_name,
    web_title,
    headline,
    trail_text,
    byline,
    wordcount,
    body_text)
gu_out_sagp_clean$web_publication_date <- 
  as.Date(gu_out_sagp_clean$web_publication_date)

glimpse(gu_out_sagp_clean)

par(mfrow=c(2,1))

#Plotting a histogram to observe the distribution of articles across time
hist(gu_out_sagp_clean$web_publication_date, 
     breaks = "months",   
     freq = TRUE,           
     col = "firebrick",     
     border = "white",
     format = "%m-%y",
     main = "Articles Published by Month (Saudi Arabia, The Guardian)",
     xlab = "Publication Date",
     ylab = "Number of Articles")

#Inspecting article titles to gain insight in the increase of articles 
#published in May 2023 as a race did not take place then
gu_out_sagp_clean$web_title[
  gu_out_sagp_clean$web_publication_date >= as.Date("2023-05-01") &
    gu_out_sagp_clean$web_publication_date <= as.Date("2023-07-01")]

#Converting to corpus
gu_sa_corpus <- corpus(gu_out_sagp_clean, text_field = "body_text")
head(docvars(gu_sa_corpus))

#Tokenizing
gu_sa_tokens <- gu_sa_corpus %>% 
  tokens(remove_punct = T,
         remove_symbols = T,
         remove_url = T,
         remove_numbers = T)

head(gu_sa_tokens)

#Converting to a data frame
gu_sa_dfm <- gu_sa_tokens %>% 
  dfm() %>%
  dfm_remove(stopwords("en")) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Removing noise by identifying commonly used words without substantive meaning
topfeatures(gu_sa_dfm, n=200)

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

gu_sa_nn_dfm <- gu_sa_tokens %>% 
  dfm() %>%
  dfm_remove(pattern=c(stopwords("en"), custom_noise)) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Filtering the dfm to only keep articles that have 
#at least 1 word left after removing noise
gu_sa_nn_dfm_clean<- dfm_subset(gu_sa_nn_dfm, ntoken(gu_sa_nn_dfm) > 0)

#Calculating the number of articles in the final cleaned dataset
ndoc(gu_sa_nn_dfm_clean)

#Converting the date variable into a continuous timeline of numbers
gu_sa_meta_df <- docvars(gu_sa_nn_dfm_clean)
gu_sa_meta_df$web_publication_date <- as.Date(gu_sa_meta_df$web_publication_date)
gu_sa_meta_df$date_numeric <- as.numeric(
  difftime(gu_sa_meta_df$web_publication_date, 
           min(gu_sa_meta_df$web_publication_date), 
           units = "days"))

#Running a k-test to determine the appropriate number of topics for 
#structured topic modeling
gu_sa_ktest <- convert(gu_sa_nn_dfm_clean, to = "stm")
gu_sa_ktest$meta$date_numeric <- gu_sa_meta_df$date_numeric

gu_sa_k_search <- searchK(gu_sa_ktest$documents,
                         vocab = gu_sa_ktest$vocab,
                         K = c(5, 10, 15, 20),
                         prevalence = ~s(date_numeric),
                         data = gu_sa_ktest$meta,
                         seed = 12345)
plot(gu_sa_k_search)

#Running structured topic modeling
gu_sa_stm_nn_out <- stm(documents = gu_sa_nn_dfm_clean,
                       prevalence = ~s(date_numeric),
                       data = gu_sa_meta_df,
                       K = 10,
                       seed = 12345)

plot(gu_sa_stm_nn_out)

#Inspecting representative words per topic
labelTopics(gu_sa_stm_nn_out)

#Findings excerpts from articles best representing the human rights focus topic
colnames(gu_sa_meta_df)
gu_sa_aligned_texts <- as.character(gu_sa_corpus)[docnames(gu_sa_nn_dfm_clean)]

findThoughts(gu_sa_stm_nn_out,
             texts = gu_sa_aligned_texts,
             topics = 7,
             n = 5)

#Assigning custom labels per topic
gu_sa_custom_labels <- c(
  "Saudi Football Involvement",
  "Race Spectacle",
  "Covid Coverage",
  "Global Conflicts",
  "Mercedes-Kingspan Deal",
  "General Sports Coverage",
  "F1 & Human Rights",
  "F1 Updates",
  "Sportswashing Discourse",
  "Saudi Sporting Investments")

#Plotting STM outcomes
par(mfrow = c(1,2))

plot(gu_sa_stm_nn_out,
     custom.labels = gu_sa_custom_labels,
     main = "Topic Proportions (Saudi Arabia, The Guardian)",
     xlab = "Expected Topic Proportion")

#Observing respective topic proportions
gu_sa_topic_props <- colMeans(gu_sa_stm_nn_out$theta)

data.frame(
  Topic = 1:10,
  Label = gu_sa_custom_labels,
  Proportion = gu_sa_topic_props) %>%
  arrange(desc(Proportion))

#Visualising results
gu_sa_topic_data <- make.dt(gu_sa_stm_nn_out, meta = gu_sa_meta_df)

ggplot(gu_sa_topic_data, aes(x = web_publication_date)) +
  
  #Topic 8 (F1 Focus) - Bold Blue Line with Blue Shading
  geom_smooth(aes(y = Topic8, fill = "F1 Focus (Topic 8)"), 
              method = 'loess', span = 0.4,
              se = TRUE, 
              color = "navy",
              alpha = 0.2,          
              linewidth = 1) +
  
  #Topic 7 (Human Rights) - Bold Red Line with Red Shading
  geom_smooth(aes(y = Topic7, fill = "Human Rights Focus (Topic 7)"), 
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
  scale_fill_manual(values = c("Human Rights Focus (Topic 7)" = "maroon", 
                               "F1 Focus (Topic 8)" = "navy")) +
  theme_minimal() +
  labs(title = "Media Coverage Shift (Saudi Arabia, The Guardian)",
       x = "Date",
       y = "Topic Proportion",
       fill = "Topic") +
  theme(legend.position = "bottom",
        text = element_text(size = 12),
        plot.title = element_text(face = "bold"))

#Sentiment Analysis

#Tokenising the text so that there is one row per word per article
gu_sa_tidy_articles <- gu_out_sagp_clean %>%
  mutate(web_publication_date = as.Date(web_publication_date)) %>%
  unnest_tokens(word, body_text)

#Creating sentiment scores using two dictionaries
gu_sa_compare_sentiments <- bind_rows(
  
  #AFINN (numeric scoring)
  gu_sa_tidy_articles %>% 
    inner_join(get_sentiments("afinn"), by = "word") %>% 
    group_by(web_publication_date) %>% 
    summarise(net_sentiment = mean(value),
              method = "AFINN"),
  
  #Bing (binary scoring)
  gu_sa_tidy_articles %>% 
    inner_join(get_sentiments("bing"), by = "word",
               relationship = "many-to-many") %>%
    count(web_publication_date, sentiment) %>%
    pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>% 
    mutate(net_sentiment = (positive - negative) / (positive + negative),
           method = "Bing et al.") %>%
    select(web_publication_date, net_sentiment, method))

#Visualising the results
ggplot(gu_sa_compare_sentiments, aes(x = web_publication_date, 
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
  labs(title = "Sentiment Scores Over Time (Saudi Arabia, The Guardian)",
       x = "Date",
       y = "Net Sentiment Score") +
  theme(plot.title = element_text(face = "bold"), 
        strip.text = element_text(face = "bold"), 
        text = element_text(size = 12))
