library(tidyverse)
setwd("~/Downloads")

library(stringr)
library(dplyr)

#Uploading the raw ProQuest text data to R
nyt_sa_raw_text <- readLines("NYT Saudi ProQuest.txt", encoding = "UTF-8")
nyt_sa_raw_text <- paste(nyt_sa_raw_text, collapse = "\n")

#The text data contains each article back to back.
#Therefore, articles need to be split into separate chunks:
nyt_sa_articles <- unlist(strsplit(nyt_sa_raw_text,
  "____________________________________________________________"))

#Checking whether the number of articles found by the code 
#matches the dataset provided
length(nyt_sa_articles)

#Extracting the necessary fields from each article entry
nyt_sa_data <- data.frame(
  
  #Extracting the title:
  web_title = sapply(nyt_sa_articles, function(x) {
    m <- str_match(x, regex("\\nTitle:\\s*(.*)"))
    ifelse(is.na(m[1,2]), NA, m[1,2]) 
    }),
  
  #Extracting the date:
  web_publication_date = sapply(nyt_sa_articles, function(x) {
    m <- str_match(x, regex("\\nPublication date:\\s*(.*)"))
    ifelse(is.na(m[1,2]), NA, m[1,2]) 
    }),
  
  #Extracting URLs:
  url = sapply(nyt_sa_articles, function(x) {
    m <- str_match(x, regex("\\nURL:\\s*(.*)"))
    ifelse(is.na(m[1,2]), NA, m[1,2]) 
    }),
  
  #Extracting ProQuest IDs:
  proquest_id = sapply(nyt_sa_articles, function(x) {
    m <- str_match(x, regex("\\nProQuest document ID:\\s*(.*)"))
    ifelse(is.na(m[1,2]), NA, m[1,2]) 
    }),
  
  #Extracting full body text:
  body_text = sapply(nyt_sa_articles, function(x) {
    m <- str_match(x,regex(
      "Full text:\\s*(.*?)(?:\\n\\s*(?:Subject\\s*:|ON THE COVER\\s*:|Photograph\\s*:?)|$)",
        dotall = TRUE, ignore_case = TRUE))
    if (is.na(m[1, 2])) {NA} 
    else {str_squish(str_remove_all(m[1, 2],
                                    regex("\\bEnlarge this image\\.?\\b", 
                                          ignore_case = TRUE)))}
  }))

#Filtering the dataset to ensure that only full articles are included 
nyt_sa_data_clean <- nyt_sa_data %>%
  filter(!is.na(body_text), nchar(body_text) > 100)

nyt_sa_data_clean$web_publication_date <- as.Date(
  nyt_sa_data_clean$web_publication_date,
  format = "%b %d, %Y")

#Exporting the file
write.csv(nyt_sa_data_clean, "nyt_sa_data_clean.csv", row.names = FALSE)
