#Accessing necessary packages
library(tidyverse)
library(quanteda)
library(guardianapi)
library(stm)
library(dplyr)
library(ggplot2)
library(ggraph)
library(tidytext)

#Creating a dataset for Qatar World Cup (5 months before and after)
gu_api_key()
gu_out_qatar <- gu_content(query='"qatar" AND ("world cup" OR "fifa")',
           from_date="2022-06-20",
           to_date="2023-05-18")

glimpse(gu_out_qatar)
names(gu_out_qatar)

#Streamlining the dataset with only the essential variables 
#to help reduce processing times
gu_out_qatar_clean <- gu_out_qatar %>%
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

glimpse(gu_out_qatar_clean)

#Creating a phase variable to categorise articles into distinct 
#phases based on the World Cup dates
gu_out_qatar_clean <- gu_out_qatar_clean %>%
  mutate(tournament_phase = ifelse(as.Date(web_publication_date) < 
                                     as.Date("2022-11-20"), 
                                   "1_Pre-Tournament",
                                   ifelse(as.Date(web_publication_date) <= 
                                            as.Date("2022-12-18"), 
                                          "2_During Tournament", 
                                          "3_Post-Tournament")))

#Converting it to a factor so that R treats it as a categorical variable
gu_out_qatar_clean$tournament_phase <- as.factor(gu_out_qatar_clean$tournament_phase)

#Plotting a histogram to observe the distribution of articles across time
hist(gu_out_qatar_clean$web_publication_date, 
     breaks = "months",  
     freq = TRUE,           
     col = "dodgerblue",      
     border = "white",
     format = "%m-%y",
     main = "Articles Published by Month (Qatar, The Guardian)",
     xlab = "Publication Date",
     ylab = "Number of Articles")

par(mfrow = c(1,2))

#Number of articles published per phase
nrow(gu_out_qatar_clean[gu_out_qatar_clean$tournament_phase == "1_Pre-Tournament", ])
nrow(gu_out_qatar_clean[gu_out_qatar_clean$tournament_phase == "2_During Tournament", ])
nrow(gu_out_qatar_clean[gu_out_qatar_clean$tournament_phase == "3_Post-Tournament", ])

#Inspecting article titles to gain insight in the increase of articles 
#published in February 2023, outside of the tournament period
gu_out_qatar_clean$date <- as.Date(gu_out_qatar_clean$web_publication_date)
gu_out_qatar_clean$web_title[
  gu_out_qatar_clean$date >= as.Date("2023-02-01") &
    gu_out_qatar_clean$date <= as.Date("2023-02-28")]
    
#Converting to corpus
gu_q_corpus <- corpus(gu_out_qatar_clean, text_field = "body_text")
head(docvars(gu_q_corpus))

#Tokenizing
gu_q_tokens <- gu_q_corpus %>% 
  tokens(remove_punct = T,
         remove_symbols = T,
         remove_url = T,
         remove_numbers = T)

head(gu_q_tokens)

#Converting to a data frame
gu_q_dfm <- gu_q_tokens %>% 
  dfm() %>%
  dfm_remove(stopwords("en")) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Removing noise by identifying commonly used words without substantive meaning
topfeatures(gu_q_dfm, n = 200)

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

gu_q_nn_dfm <- gu_q_tokens %>% 
  dfm() %>%
  dfm_remove(pattern=c(stopwords("en"), custom_noise)) %>%
  dfm_trim(min_docfreq = .01,
           max_docfreq = .9,
           docfreq_type = "prop")

#Filtering the dfm to only keep articles that have 
#at least 1 word left after removing noise
gu_q_nn_dfm_clean <- dfm_subset(gu_q_nn_dfm, ntoken(gu_q_nn_dfm) > 0)

#Calculating the number of articles in the final cleaned dataset
ndoc(gu_q_nn_dfm_clean)

#Converting the date variable into a continuous timeline of numbers
gu_q_meta_df <- docvars(gu_q_nn_dfm_clean)
gu_q_meta_df$web_publication_date <- as.Date(gu_q_meta_df$web_publication_date)
gu_q_meta_df$date_numeric <- as.numeric(
  difftime(gu_q_meta_df$web_publication_date, 
           min(gu_q_meta_df$web_publication_date), 
           units = "days"))

#Running a k-test to determine the appropriate number of topics for 
#structured topic modeling
gu_q_ktest <- convert(gu_q_nn_dfm_clean, to = "stm")
gu_q_ktest$meta$date_numeric <- gu_q_meta_df$date_numeric

gu_q_k_search <- searchK(gu_q_ktest$documents,
                         vocab = gu_q_ktest$vocab,
                         K = c(5, 10, 15, 20),
                         prevalence = ~s(date_numeric),
                         data = gu_q_ktest$meta,
                         seed = 12345)
plot(gu_q_k_search)


#Running structured topic modeling
gu_q_stm_nn_out <- stm(documents = gu_q_nn_dfm_clean,
                       prevalence = ~s(date_numeric),
                       data = gu_q_meta_df,
                       K = 15,
                       seed = 12345)

plot(gu_q_stm_nn_out)

#Inspecting representative words per topic
labelTopics(gu_q_stm_nn_out)

#Findings excerpts from articles best representing the human rights focus topic
colnames(gu_q_meta_df)
gu_q_aligned_texts <- as.character(gu_q_corpus)[docnames(gu_q_nn_dfm_clean)]

findThoughts(gu_q_stm_nn_out,
             texts = gu_q_aligned_texts,
             topics = 15,
             n = 5)

#Assigning custom labels per topic
gu_q_custom_labels <- c(
  "American Soccer",        
  "Match Play-by-Play",   
  "Popular Culture",      
  "Australian Soccer",   
  "Economic Focus",      
  "Russia-Ukraine Conflict",
  "Human Rights Abuses",  
  "Welsh & English Football",
  "British Politics",     
  "World Cup Spectacle",
  "Premier League",      
  "Iran & OneLove Protests",
  "English National Team", 
  "Global Teams",         
  "Australian Politics")

#Plotting STM outcomes
par(mfrow = c(1,2))

plot(gu_q_stm_nn_out,
     custom.labels = gu_q_custom_labels,
     main = "Topic Proportions (Qatar, The Guardian)",
     xlab = "Expected Topic Proportion")

#Observing respective topic proportions
gu_q_topic_props <- colMeans(gu_q_stm_nn_out$theta)

data.frame(
  Topic = 1:15,
  Label = gu_q_custom_labels,
  Proportion = gu_q_topic_props) %>%
  arrange(desc(Proportion))


#Visualising results
gu_q_topic_data <- make.dt(gu_q_stm_nn_out, meta = gu_q_meta_df)

ggplot(gu_q_topic_data, aes(x = web_publication_date)) +

  #Topic 10 (World Cup Focus): Blue Line with Blue Shading
  geom_smooth(aes(y = Topic10, fill = "World Cup Focus (Topic 10)"), 
              se = TRUE, 
              color = "navy",
              alpha = 0.2,          
              linewidth = 1) +  
  
  #Topic 7 (Human Rights Focus): Red Line with Red Shading
  geom_smooth(aes(y = Topic7, fill = "Human Rights Focus (Topic 7)"), 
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
  labs(title = "Topic Prevalence Over Time (Qatar, The Guardian)",
       x = "Date",
       y = "Predicted Topic Proportion",
       fill = "Topic") +
  theme(legend.position = "bottom",
        text = element_text(size = 12),
        plot.title = element_text(face = "bold"))

#Estimating the significance of the phases
gu_q_phase_effects <- estimateEffect(
  formula = 1:15 ~ tournament_phase, 
  stmobj = gu_q_stm_nn_out,
  metadata = gu_q_meta_df)

summary(gu_q_phase_effects, topics =7, 10)

#Sentiment Analysis

#Tokenising the text so that there is one row per word per article
gu_q_tidy_articles <- gu_out_qatar_clean %>%
  mutate(web_publication_date = as.Date(web_publication_date)) %>%
  unnest_tokens(word, body_text)

#Creating sentiment scores using two dictionaries
gu_q_compare_sentiments <- bind_rows(
  
  #AFINN (numeric scoring)
  gu_q_tidy_articles %>% 
    inner_join(get_sentiments("afinn"), by = "word") %>% 
    group_by(web_publication_date) %>% 
    summarise(net_sentiment = mean(value),
              method = "AFINN"),
  
  #Bing (binary scoring)
  gu_q_tidy_articles %>% 
    inner_join(get_sentiments("bing"), by = "word",
               relationship = "many-to-many") %>%
    count(web_publication_date, sentiment) %>%
    pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>% 
    mutate(net_sentiment = (positive - negative) / (positive + negative),
           method = "Bing et al.") %>%
    select(web_publication_date, net_sentiment, method))

#Calculating mean sentiment score per phase
gu_q_compare_sentiments <- gu_q_compare_sentiments %>%
  mutate(tournament_phase = ifelse(web_publication_date < 
                                     as.Date("2022-11-20"), 
                                   "1_Pre-Tournament",
                                   ifelse(web_publication_date <= 
                                            as.Date("2022-12-18"), 
                                          "2_During Tournament", 
                                          "3_Post-Tournament")))

gu_q_compare_sentiments %>%
  group_by(tournament_phase, method) %>%
  summarise(mean = round(mean(net_sentiment), 3))


#Visualising the results
ggplot(gu_q_compare_sentiments, aes(x = web_publication_date, 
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
  labs(title = "Sentiment Scores Over Time (Qatar, The Guardian)",
       x = "Date",
       y = "Net Sentiment Score") +
  theme(plot.title = element_text(face = "bold"), 
        strip.text = element_text(face = "bold"), 
        text = element_text(size = 12))
