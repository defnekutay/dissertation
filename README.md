# Dissertation R Code Repository
### _Just Sports? A Quantitative Text Analysis of Human Rights Media Coverage Surrounding the Qatar 2022 World Cup and Saudi Arabia’s Formula 1 Grand Prix_

This repository contains the R scripts used for the quantitative text analysis in the dissertation.

## Data Sources:
The Guardian: Articles were directly accessed via "guardianapi" R package. A free API key was obtained through https://open-platform.theguardian.com/
Full corpus construction is included in R script files. 

NYT: Articles were collected via ProQuest as raw text and converted into an appropriate data format using R.
See NYT Qatar Data Extraction.R and NYT Saudi Data Extraction.R for the exact scripts.

## Search Strings for Corpus Construction
Qatar: "qatar" AND ("world cup" OR "fifa")

Saudi Arabia: "saudi" AND ("grand prix" OR "formula one" OR "formula 1" OR "F1" OR "fia")

## Running the Scripts
Data extraction scripts should be run prior to text analysis. The four text analysis scripts have no interdependencies and can be run in any order.
