# load required library
library(tidyverse)   # For data manipulation and visualization
library(ggplot2)     # For creating plots
library(dplyr)       # For data manipulation
library(skimr)       # For data summarization
library(lubridate)   # For date manipulation

# Load movie dataset
moviedb <- read.csv("D:\\Docs\\Project\\data analysis movie\\tmdb_5000_movies.csv")
View(moviedb)

# Parse JSON columns in movie dataset
#install.packages("jsonlite")
library(jsonlite)  # For handling JSON data

# Apply from JSON to each element in the 'genres' column
moviedb$genres_parsed <- lapply(moviedb$genres, fromJSON)
# Extract genre names from the parsed JSON
moviedb$genre_names <- sapply(moviedb$genres_parsed, function(x) {
  paste(x$name, collapse = ", ")
})

# Parse the JSON column
moviedb$parsed_keywords <- lapply(moviedb$keywords, fromJSON)

# Extract keywords from parsed JSON
moviedb$extracted_keywords <- sapply(moviedb$parsed_keywords, function(x) {
  # Convert the list of keywords to a single string
  paste(sapply(x$name, as.character), collapse = ", ")
})

# Parse the JSON column
moviedb$parsed_production_companies <- lapply(moviedb$production_companies, fromJSON)

# Extract production companies from parsed JSON
moviedb$extracted_production_companies <- sapply(moviedb$parsed_production_companies, function(x) {
  # Convert the list of companies to a single string
  paste(sapply(x$name, as.character), collapse = ", ")
})

#parse the json column

moviedb$parsed_production_countries <- lapply(moviedb$production_countries,fromJSON)

# Extract production countries from parsed json
moviedb$extracted_production_countries <- sapply(moviedb$parsed_production_countries,function(x){
  #convert the list of countries to single string
  paste(sapply(x$name,as.character),collapse=",")
})


#parse the json column

moviedb$parsed_spoken_languages <- lapply(moviedb$spoken_languages,fromJSON)

# Extract production countries from parsed json
moviedb$extracted_spoken_languages <- sapply(moviedb$parsed_spoken_languages,function(x){
  #convert the list of countries to single string
  paste(sapply(x$name,as.character),collapse=",")
})


# Remove unnecessary column
moviedb <- moviedb %>%
  select(-c(genres,keywords,production_companies,production_countries,spoken_languages ,genres_parsed,
            parsed_keywords,parsed_production_companies,parsed_production_countries,
            parsed_spoken_languages))

# Renaming column name
moviedb <- moviedb %>%
  rename(
    genres= genre_names,
    keywords= extracted_keywords,
    production_companies= extracted_production_companies,
    production_countries =extracted_production_countries,
    spoken_languages =extracted_spoken_languages 
  ) 

# check for null values
sum(is.na(moviedb))

colSums(is.na(moviedb))

# Calculate mean runtime excluding NAs
mean_runtime <- mean(moviedb$runtime, na.rm = TRUE)

# Replace missing runtime values with the mean
moviedb$runtime[is.na(moviedb$runtime)] <- mean_runtime

# confirming null values
colSums(is.na(moviedb))

# check for duplicate value
# counting duplicate value 
moviedb %>%
  count(across(everything())) %>%
  filter(n > 1)

# removing duplicate 
moviedb <- distinct(moviedb)

# check structure of dataset
str(moviedb)

# converting datatype of date as date
moviedb$release_date <- as.Date(moviedb$release_date)

#confirming structure
str(moviedb)

# load csv file
movie_cast <- read.csv("D:\\Docs\\Project\\data analysis movie\\tmdb_5000_credits.csv")
View(movie_cast)

##parse the json column
movie_cast$parsed_cast <- lapply(movie_cast$cast,fromJSON)
# Extract production countries from parsed json
movie_cast$extracted_cast <- sapply(movie_cast$parsed_cast,function(x){
  #convert the list of countries to single string
  paste(sapply(x$name,as.character),collapse=",")
})

# parse the json column
movie_cast$parsed_crew <- lapply(movie_cast$crew,fromJSON)
# Extract production countries from parsed json
movie_cast$extracted_crew <- sapply(movie_cast$parsed_crew,function(x){
  #convert the list of countries to single string
  paste(sapply(x$name,as.character),collapse=",")
})

# Remove unnecessary column
movie_cast <- movie_cast %>%
  select(-c(cast,crew,parsed_cast,parsed_crew))

# Renaming column name
movie_cast <- movie_cast %>%
  rename(
    id = movie_id,
    cast = extracted_cast,
    crew = extracted_crew
  ) 

# check for null values
sum(is.na(movie_cast))
colSums(is.na(movie_cast))

# check for duplicate value
movie_cast %>%
  count(across(everything())) %>%
  filter(n > 1)

# remove duplicate value
movie_cast <- distinct(movie_cast)

# checking structure of dataset 
str(movie_cast)

# merging both dataset
movie_analysis <- merge(moviedb,movie_cast)

View(movie_analysis)
str(movie_analysis)

# data cleaning
# check for null value
sum(is.na(movie_analysis))

# Count the number of NA values in each column
colSums(is.na(movie_analysis))

# imputation missing data 

# Convert release_date to numeric (days since a reference date)
reference_date <- as.Date("2000-01-01")
numeric_dates <- as.numeric(movie_analysis$release_date - reference_date)

# Compute median date
median_date <- reference_date + median(numeric_dates, na.rm = TRUE)

# Replace missing dates with median date
movie_analysis$release_date[is.na(movie_analysis$release_date)] <- median_date


# Impute missing values in the 'budget' column with the median
movie_analysis$budget[is.na(movie_analysis$budget)] <- median(movie_analysis$budget, na.rm = TRUE)

# Impute missing values in the 'revenue' column with the median
movie_analysis$revenue[is.na(movie_analysis$revenue)] <- median(movie_analysis$revenue, na.rm = TRUE)

# Impute missing values in the 'popularity' column with the mean
movie_analysis$popularity[is.na(movie_analysis$popularity)] <- mean(movie_analysis$popularity, na.rm = TRUE)


# Confirm that missing values are handled
summary(df)

# Confirming the NA value
colSums(is.na(movie_analysis))

# Analysis
#  Descriptive Statistics

# Analyze the distribution of movie budgets
movie_analysis %>% filter(budget>0) %>% summarise(avg_budget=mean(budget),highest_budget=max(budget),lowest_budget=min(budget),
                             sd_budget=sd(budget))

# 10 highest budget movie
movie_analysis %>% group_by(title) %>% summarise(highest_budget=max(budget)) %>% 
  arrange(desc(highest_budget)) %>% slice_head(n=10)

# Plot 10 highest budget movie
movie_analysis %>% group_by(title) %>% summarise(highest_budget=max(budget)) %>% 
  arrange(desc(highest_budget)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=highest_budget))+geom_col(fill='#1f77b4')+coord_flip()+
  labs(x="Movie Title",y="Budget",title="Top 10 Highest Budget Movies")+
  theme_classic()

# 10 lowest budget movie
movie_analysis %>%filter(budget>0) %>%  group_by(title) %>%  summarise(lowest_budget=min(budget)) %>% 
  arrange(lowest_budget) %>% slice_head(n=10)

# Plot 10 lowest budget movie
movie_analysis %>%filter(budget>0) %>%  group_by(title) %>%  summarise(lowest_budget=min(budget)) %>% 
  arrange(lowest_budget) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=lowest_budget))+geom_col(fill='#ff7f0e')+coord_flip()+
  labs(x="Movie Title",y="Budget",title="Top 10 Highest Budget Movies")+
  theme_classic()


# Examine the distribution of revenues
movie_analysis %>% filter(revenue>0) %>% 
  summarise(highest_revenue=max(revenue),lowest_revenue=min(revenue),average_revenue=mean(revenue))

# 10 highest revenue generated movie
movie_analysis %>% group_by(title) %>% summarise(highest_revenue=max(revenue)) %>% 
  arrange(desc(highest_revenue)) %>% slice_head(n=10)

# Plot 10 highest revenue generated movie
movie_analysis %>% group_by(title) %>% summarise(highest_revenue=max(revenue)) %>% 
  arrange(desc(highest_revenue)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=highest_revenue))+geom_col(fill='#2ca02c')+coord_flip()+
  labs(x="Movie Title",y="Revenue",title="Top 10 Highest Reveneu Generated Movies")+
  theme_classic()

# 10 lowest revenue generated movie
movie_analysis %>% filter(revenue>0) %>%  group_by(title)%>% summarise(lowest_revenue=min(revenue)) %>% 
  arrange(lowest_revenue) %>% slice_head(n=10)

# Plot 10 lowest revenue generated movie
movie_analysis %>% filter(revenue>0) %>%  group_by(title)%>% summarise(lowest_revenue=min(revenue)) %>% 
  arrange(lowest_revenue) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=lowest_revenue))+geom_col(fill='#d62728')+coord_flip()+
  labs(x="Movie Title",y="Revenue",title="10 Lowest Reveneu Generated Movies")+
  theme_classic()


# Analyze Popularity 
movie_analysis %>%filter(popularity>0) %>% 
  summarise(max_popularity=max(popularity),min_popularity=min(popularity),avg_popularity=mean(popularity))

# 10 highest popular movies
movie_analysis %>% group_by(title) %>% summarise(max_popularity=max(popularity)) %>% 
  arrange(desc(max_popularity)) %>% slice_head(n=10)

# Plot 10 highest popular movies
movie_analysis %>% group_by(title) %>% summarise(max_popularity=max(popularity)) %>% 
  arrange(desc(max_popularity)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=max_popularity))+geom_col(fill='#9467bd')+coord_flip()+
  labs(x="Movie Title",y="Popularity",title="Top 10 Highest Popular Movies")+
  theme_classic()

# 10 lowest popular movies
movie_analysis %>% filter(revenue>0) %>%  group_by(title)%>% summarise(min_popularity=min(revenue)) %>% 
  arrange(min_popularity) %>% slice_head(n=10)

# 10 lowest popular movies
movie_analysis %>% filter(revenue>0) %>%  group_by(title)%>% summarise(min_popularity=min(revenue)) %>% 
  arrange(min_popularity) %>% slice_head(n=10) %>% 
  ggplot(aes(x=title,y=min_popularity))+geom_col(fill='#8c564b')+coord_flip()+
  labs(x="Movie Title",y="Popularity",title="10 Lowest Popular Movies")+
  theme_classic()

# run time (in minute)
movie_analysis %>% filter(runtime>0) %>% 
  summarise(max_runtime=max(runtime),min_runtime=min(runtime),avg_runtime=mean(runtime))

# no of movie by year
movie_analysis$year <- as.numeric(format(movie_analysis$release_date, "%Y"))

# Summary of Movie Data by Year
movie_analysis %>%
  group_by(year) %>%
  summarise(
    total_movie = n(),
    avg_revenue = mean(revenue),
    avg_popularity = mean(popularity)
  )
# Plot total revenue over time
movie_analysis%>%
  group_by(year) %>%
  summarize(total_revenue = sum(revenue))%>% 
  ggplot(aes(x = year, y = total_revenue)) +
  geom_line() +
  geom_point() +
  labs(title = "Total Revenue by Year", x = "Year", y = "Total Revenue") +
  theme_minimal()

# Plot average revenue over time
movie_analysis %>%
  group_by(year) %>%
  summarize(avg_revenue = mean(revenue)) %>% 
  ggplot(aes(x = year, y = avg_revenue)) +
  geom_line() +
  geom_point() +
  labs(title = "Average Revenue by Year", x = "Year", y = "Average Revenue") +
  theme_minimal()

# Plot popularity by genre over time
movie_analysis %>%separate_rows(genres, sep = ",\\s*") %>%
  mutate(keywords = trimws(genres)) %>% filter(genres!="") %>% 
  group_by(year, genres) %>%
  summarize(avg_popularity = mean(popularity)) %>% 
  ggplot(aes(x = year, y = avg_popularity, fill = genres)) +
  geom_col()+
  labs(title = "Average Popularity by Genre and Year", x = "Year", y = "Average Popularity") +
  theme_minimal() +
  theme(legend.position = "bottom")
     

# Analyze genres by revenue
movie_analysis %>% 
  # This assumes each keyword entry is a comma-separated list
  separate_rows(genres,sep = ",\\s*") %>% 
  # Remove any leading or trailing spaces from keywords
  mutate(keywords = trimws(genres)) %>% 
  # Summarize total revenue by each individual keyword
  filter(revenue>0) %>%filter(genres!="") %>%  group_by(genres) %>%
  summarise(total_revenue=sum(revenue)) %>% arrange(desc(total_revenue))

# Plot genres by revenue
movie_analysis %>% 
  separate_rows(genres,sep = ",\\s*") %>% 
  mutate(keywords = trimws(genres)) %>% 
  filter(revenue>0) %>% filter(genres!="") %>%  group_by(genres) %>%
  summarise(total_revenue=sum(revenue)) %>% arrange(desc(total_revenue)) %>% 
  ggplot(aes(x=genres,y=total_revenue))+ geom_col(fill = "#2ca02c") +
  labs(x="Genres",y="Total Reveneu",title = "Genres by Revenue")+
  theme(axis.text.x = element_text(angle=50,hjust = 1))

# Analyze genres by budget
movie_analysis %>% 
  # This assumes each keyword entry is a comma-separated list
  separate_rows(genres,sep = ",\\s*") %>% 
  # Remove any leading or trailing spaces from keywords
  mutate(keywords = trimws(genres)) %>% 
  filter(budget>0) %>%  filter(genres!="") %>% group_by(genres) %>%
  summarise(total_budget=sum(budget)) %>% arrange(desc(total_budget))

# Plot genres by budget
movie_analysis %>% 
  separate_rows(genres,sep = ",\\s*") %>% 
  mutate(keywords = trimws(genres)) %>% 
  filter(budget>0) %>% filter(genres!="") %>% group_by(genres) %>%
  summarise(total_budget=sum(budget)) %>% arrange(desc(total_budget)) %>% 
  ggplot(aes(x=genres,y=total_budget))+geom_col(fill="#d62728")+
  labs(x="Genres", y="Total Budget", title="Genres by Budget") +
  theme(axis.text.x = element_text(angle = 50,hjust = 1))


# analyze genres by popularity
movie_analysis %>% 
  # This assumes each keyword entry is a comma-separated list
  separate_rows(genres,sep = ",\\s*") %>% 
  # Remove any leading or trailing spaces from keywords
  mutate(keywords = trimws(genres)) %>% 
  filter(popularity>0) %>%filter(genres!="") %>%  group_by(genres) %>%
  summarise(avg_popularity=mean(popularity)) %>% arrange(desc(avg_popularity))

# Plot genres by popularity
movie_analysis %>% 
  separate_rows(genres,sep = ",\\s*") %>% 
  mutate(keywords = trimws(genres)) %>% 
  filter(popularity>0) %>% filter(genres!="") %>%  group_by(genres) %>%
  summarise(avg_popularity=mean(popularity)) %>% arrange(desc(avg_popularity)) %>% 
  ggplot(aes(x=genres,y=avg_popularity)) + geom_col(fill="#1f77b4")+
  labs(x="Genres",y="Average Popularity",title="Genres by Popularity")+
  theme(axis.text.x = element_text(angle = 50,hjust = 1))

# Analyze keyword by revenue
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
  mutate(keywords = trimws(keywords)) %>%
  group_by(keywords) %>%
  summarise(total_revenue = sum(revenue)) %>%
  arrange(desc(total_revenue))

# Plot keyword by revenue
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
    mutate(keywords = trimws(keywords)) %>%
    group_by(keywords) %>%
    summarise(total_revenue = sum(revenue)) %>%
    arrange(desc(total_revenue))  %>%slice_head(n=10) %>% 
    ggplot(aes(x=total_revenue,y=keywords))+geom_col(fill="#1f77b4")+
    labs(x="Total Revenue",y="Keywords",title="Top 10 Keyword by Revenue")+
    theme_minimal() 
    
# Analyze keyword by budget
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
    mutate(keywords = trimws(keywords)) %>%
    group_by(keywords) %>%
    summarise(total_budget = sum(budget)) %>%
    arrange(desc(total_budget))
    
# Plot keyword by budget
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
    mutate(keywords = trimws(keywords)) %>%
    group_by(keywords) %>%
    summarise(total_budget = sum(budget)) %>%
    arrange(desc(total_budget)) %>%slice_head(n=10) %>% 
    ggplot(aes(x=total_budget,y=keywords))+geom_col(fill="#1f77b4")+
    labs(x="Total Budget",y="Keywords",title="Top 10 Keyword by Budget")+
    theme_minimal()
  
  
# Analyze keyword by popularity
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
    mutate(keywords = trimws(keywords)) %>%
    group_by(keywords) %>%
    summarise(avg_popularity= mean(popularity)) %>%
    arrange(desc(avg_popularity))
  
# Plot keyword by popularity
  movie_analysis %>% separate_rows(keywords, sep = ",\\s*") %>%
    mutate(keywords = trimws(keywords)) %>%
    group_by(keywords) %>%
    summarise(avg_popularity= mean(popularity)) %>%
    arrange(desc(avg_popularity)) %>%slice_head(n=10) %>% 
    ggplot(aes(x=avg_popularity,y=keywords))+geom_col(fill="#1f77b4")+
    labs(x="Average Popularity",y="Keywords",title="Top 10 Keyword by Popularity")+
    theme_minimal() 
 
  # calculating profit 
  # create a profit column
  movie_analysis$profit <- movie_analysis$revenue - movie_analysis$budget  

  summary(movie_analysis$profit)
  
  # Top 10 Most Profitable Movies
  movie_analysis %>% filter(profit>0) %>% group_by(title) %>% 
    summarise(profit=max(profit)) %>% arrange(desc(profit)) %>% 
    slice_head(n=10)
  
  # Top 10 Least Profitable Movies: 
  movie_analysis %>% filter(profit>0) %>% group_by(title) %>% 
    summarise(profit=max(profit)) %>% arrange(profit) %>% 
    slice_head(n=10)  
   
# Analyze production companies by budget
  movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
    mutate(keywords = trimws(production_companies)) %>%
    group_by(production_companies) %>% summarise(total_budget=sum(budget)) %>% 
    arrange(desc(total_budget))
  
# Plot Top 10 production companies by budget
  movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
    mutate(keywords = trimws(production_companies)) %>%
    group_by(production_companies) %>% summarise(total_budget=sum(budget)) %>% 
    arrange(desc(total_budget)) %>% slice_head(n=10) %>% 
    ggplot(aes(x=reorder(production_companies,total_budget),y=total_budget))+geom_col()+
    labs(x="Production Companies",y="Total Budget",title="Top 10 Production Companies by Budget")+
    theme_classic()+
    theme(axis.text.x = element_text(angle = 45,hjust=1))  
  
  
# Analyze production companies by revenue
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(total_revenue=sum(revenue)) %>% 
  arrange(desc(total_revenue))

# Plot Top 10 production companies by revenue
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(total_revenue=sum(revenue)) %>% 
  arrange(desc(total_revenue)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=production_companies,y=total_revenue))+geom_col()+
  labs(x="Production Companies",y="Total Revenue",title="Top 10 Production Companies by Revenue")+theme_classic()+
  theme(axis.text.x = element_text(angle = 45,hjust=1))


# Analyze production companies by popularity
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(avg_popularity=mean(popularity)) %>% 
  arrange(desc(avg_popularity))

# Plot Top 10 production companies by popularity
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(avg_popularity=mean(popularity)) %>% 
  arrange(desc(avg_popularity)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=production_companies,y=avg_popularity))+geom_col()+
  labs(x="Production Companies",y="Average Popularity",title="Top 10 Production Companies by Popularity")+
  theme_classic()+
  theme(axis.text.x = element_text(angle=45,hjust = 1))

# Analyze production companies by Profit
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(total_profit=sum(profit)) %>% 
  arrange(desc(total_profit))

# Plot production companies by Profit
movie_analysis %>% separate_rows(production_companies, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_companies)) %>%
  group_by(production_companies) %>% summarise(total_profit=sum(profit)) %>% 
  arrange(desc(total_profit)) %>% slice_head(n=10) %>% 
  ggplot(aes(x = reorder(production_companies, total_profit), y = total_profit )) +
  geom_bar(stat = "identity", fill = "steelblue") + coord_flip() + 
  labs( x = "Production Companies",y = "Total Profit",
        title = "Top 10 Production Companies by Profit Gained") +
  theme_minimal()


# Analyze Production Countries by Revenue
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_revenue=sum(revenue)) %>% 
  arrange(desc(total_revenue))

# Plot Top 10 Production Countries by Revenue
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_revenue=sum(revenue)) %>% 
  arrange(desc(total_revenue)) %>% slice_head(n=10) %>% 
  ggplot(aes(x = reorder(production_countries, total_revenue), y = total_revenue)) +
  geom_bar(stat = "identity", fill = "steelblue") +coord_flip() + 
  labs( x = "Production Country",y = "Total Revenue",
        title = "Top 10 Production Countries by Total Revenue") +
  theme_minimal()


# Analyze production countries by Budget
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_budget=sum(budget)) %>% 
  arrange(desc(total_budget))

# Plot production countries by Budget
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_budget=sum(budget)) %>% 
  arrange(desc(total_budget)) %>% slice_head(n=10) %>% 
  ggplot(aes(x = reorder(production_countries, total_budget), y = total_budget)) +
  geom_bar(stat = "identity", fill = "steelblue") + coord_flip() + 
  labs( x = "Production Country",y = "Total Revenue",
        title = "Top 10 Production Countries by Total Budget") +
  theme_minimal()

# Analyze production countries by Popularity
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(avg_popularity=mean(popularity)) %>% 
  arrange(desc(avg_popularity))

# Plot production countries by Budget
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(avg_popularity=mean(popularity)) %>% 
  arrange(desc(avg_popularity)) %>% slice_head(n=10) %>% 
  ggplot(aes(x = reorder(production_countries, avg_popularity), y = avg_popularity )) +
  geom_bar(stat = "identity", fill = "steelblue") + coord_flip() + 
  labs( x = "Production Country",y = "Total Revenue",
        title = "Top 10 Production Countries by Average Popularity") +
  theme_minimal()

# Analyze production countries by Profit
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_profit=sum(profit)) %>% 
  arrange(desc(total_profit))

# Plot production countries by Profit
movie_analysis %>% separate_rows(production_countries, sep = ",\\s*") %>%
  mutate(keywords = trimws(production_countries)) %>%
  group_by(production_countries) %>% summarise(total_profit=sum(profit)) %>% 
  arrange(desc(total_profit)) %>% slice_head(n=10) %>% 
  ggplot(aes(x = reorder(production_countries, total_profit), y = total_profit )) +
  geom_bar(stat = "identity", fill = "steelblue") + coord_flip() + 
  labs( x = "Production Country",y = "Total Profit",
        title = "Top 10 Production Countries by Profit Gained") +
  theme_minimal()

# Analyze movie by voting
movie_analysis %>% 
  arrange(desc(vote_average)) %>% 
  select(title, vote_average) %>% as_tibble()

# text analysis

# install.packages("textdata")
# install.packages("syuzhet")

# For sentiment analysis
library(textdata)
library(syuzhet)

# Clean the 'overview' and 'tagline' columns
df <- movie_analysis %>%
  mutate(
    overview_clean = str_to_lower(overview),
    overview_clean = str_replace_all(overview_clean, "[^[:alnum:] ]", ""),
    tagline_clean = str_to_lower(tagline),
    tagline_clean = str_replace_all(tagline_clean, "[^[:alnum:] ]", "")
  )
# Perform sentiment analysis using syuzhet
df <- df %>%
  mutate(
    sentiment_overview = get_sentiment(overview_clean, method = "syuzhet"),
    sentiment_tagline = get_sentiment(tagline_clean, method = "syuzhet")
  )

# Plot sentiment distribution for 'overview'
ggplot(df, aes(x = sentiment_overview)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  labs(title = "Sentiment Distribution of Film Overviews", x = "Sentiment Score", y = "Frequency")


# Plot sentiment distribution for 'tagline'
ggplot(df, aes(x = sentiment_tagline)) +
  geom_histogram(binwidth = 0.1, fill = "lightgreen", color = "black") +
  labs(title = "Sentiment Distribution of Film Taglines", x = "Sentiment Score", y = "Frequency")

# correlation with revenue
cor(df$sentiment_overview, df$revenue, use = "complete.obs")
cor(df$sentiment_tagline, df$revenue, use = "complete.obs")

# Plot Sentiment of Overviews vs. Revenue
ggplot(df, aes(x = sentiment_overview, y = revenue)) +
  geom_point() +
  labs(title = "Sentiment of Overviews vs. Revenue", x = "Sentiment Score (Overview)", y = "Revenue")

# Plot Sentiment of Taglines vs. Revenue 
ggplot(df, aes(x = sentiment_tagline, y = revenue)) +
  geom_point() +
  labs(title = "Sentiment of Taglines vs. Revenue", x = "Sentiment Score (Tagline)", y = "Revenue")

# Language by Revenue
movie_analysis %>% separate_rows(spoken_languages, sep = ",\\s*") %>%
  mutate(keywords = trimws(spoken_languages)) %>%
  group_by(spoken_languages) %>% 
  summarise(total_revenue=sum(revenue)) %>% arrange(desc(total_revenue))

# Plot Top Language by Revenue
movie_analysis %>% separate_rows(spoken_languages, sep = ",\\s*") %>%
  mutate(keywords = trimws(spoken_languages)) %>%
  group_by(spoken_languages) %>% 
  summarise(total_revenue=sum(revenue)) %>% arrange(desc(total_revenue)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=spoken_languages,y=total_revenue))+geom_col()+
  labs(x="Language",y="Total Revenue",title = "Top 10 Language by Reveneu")+ theme_classic()

# analyze language by budget 
movie_analysis %>% separate_rows(spoken_languages, sep = ",\\s*") %>%
  mutate(keywords = trimws(spoken_languages)) %>%
  group_by(spoken_languages) %>% 
  summarise(total_budget=sum(budget)) %>% arrange(desc(total_budget))

# plot language by budget 
movie_analysis %>% separate_rows(spoken_languages, sep = ",\\s*") %>%
  mutate(keywords = trimws(spoken_languages)) %>%
  group_by(spoken_languages) %>% 
  summarise(total_budget=sum(budget)) %>% arrange(desc(total_budget)) %>% slice_head(n=10) %>% 
  ggplot(aes(x=spoken_languages,y=total_budget))+geom_col()+
  labs(x="Language",y="Total Budget",title = "Top 10 Language by Budget")+ theme_classic()

# analyze language average by rating 
movie_analysis %>% separate_rows(spoken_languages,sep = ",\\s*") %>% 
  mutate(keywords = trimws(spoken_languages)) %>% 
  filter(vote_average>0)%>% filter(keywords != "No Language") %>% group_by(spoken_languages) %>% 
  summarise(avg_rating=mean(vote_average)) %>% arrange(desc(avg_rating))

# Plot language average by rating 
movie_analysis %>% separate_rows(spoken_languages,sep = ",\\s*") %>% 
  mutate(keywords = trimws(spoken_languages)) %>% 
  filter(vote_average>0)%>% filter(keywords != "No Language") %>% group_by(spoken_languages) %>% 
  summarise(avg_rating=mean(vote_average)) %>% arrange(desc(avg_rating))%>% slice_head(n=10) %>% 
  ggplot(aes(x=spoken_languages,y=avg_rating))+geom_col()+
  labs(x="Language",y="Average Rating",title = "Top 10 Language by Rating")+ theme_classic()+
  theme(axis.text.x = element_text(angle = 45,hjust = 1))

#correlation analysis
# budget vs revenue 
cor(movie_analysis$budget, movie_analysis$revenue, method = "pearson")

# Relationship between budget and revenue
plot(movie_analysis$budget, movie_analysis$revenue,
     main = "Relationship between Budget and Revenue",
     xlab = "Budget",
     ylab = "Revenue",
     pch = 19, col = "dodgerblue")

# Add a regression line to visualize the trend
abline(lm(revenue ~ budget, data = movie_analysis), col = "red", lwd = 2)

# Pearson Correlation Coefficient (r):
#   1 or -1: Perfect positive or negative linear relationship.
# 0: No linear relationship.
# Values between 0 and 1 (or -1 and 0) indicate the strength of the relationship.

# Rating vs Popularity
cor(movie_analysis$vote_average, movie_analysis$popularity, method = "pearson")

# Rating vs revenue
cor(movie_analysis$vote_average, movie_analysis$revenue, method = "pearson")

# 
# Separate actor names into individual rows
actors_long <- movie_analysis %>%
  separate_rows(cast, sep = ", ") %>%
  select(id, cast) 

# Separate crew names into individual rows
crew_long <- movie_analysis %>%
  separate_rows(crew, sep = ", ") %>%
  select(id, crew) 

# Aggregate success metrics by cast
cast_success <- actors_long %>%
  inner_join(movie_analysis %>% select(id, revenue, vote_average), by = "id") %>%
  group_by(cast) %>%
  summarise(
    mean_revenue = mean(revenue),
    mean_rating = mean(vote_average),
    n_movies = n()
  )

# Aggregate success metrics by crew
crew_success <- crew_long %>%
  inner_join(movie_analysis %>% select(id, revenue, vote_average), by = "id") %>%
  group_by(crew) %>%
  summarise(
    mean_revenue = mean(revenue),
    mean_rating = mean(vote_average),
    n_movies = n()
  )

# Correlation for cast and crew
cor(cast_success$mean_revenue, cast_success$n_movies, method = "pearson")
cor(crew_success$mean_rating, crew_success$n_movies, method = "pearson")

# summary:
#   Cast Success:
#   There is almost no relationship between the average revenue and the number of movies. This means that having more movies doesn’t seem to affect the average revenue much.
# Crew Success:
#   There is a very weak negative relationship between the average rating and the number of movies. This suggests that, very slightly, more movies might be associated with slightly lower average ratings, but the effect is minimal.
  


# Top 10 Flop Movies (Least Profitable or Non-Profitable)
movie_analysis %>% filter(profit<=0) %>% group_by(title) %>% 
  summarise(profit=max(profit)) %>% arrange(profit) %>% 
  slice_head(n=10)

# Define the Hypotheses:
# Null Hypothesis (H0): There is no significant difference in revenue between movies with high and low budgets.
# Alternative Hypothesis (H1): Movies with higher budgets have significantly higher revenues.

# Define high and low budget groups using the median
median_budget <- median(df$budget)
high_budget <- df %>% filter(budget > median_budget) %>% pull(revenue)
low_budget <- df %>% filter(budget <= median_budget) %>% pull(revenue)

# Perform t-test
t.test(high_budget, low_budget)

#Define the Hypotheses:
# Null Hypothesis (H0): There is no significant difference in average ratings or revenue between different genres.
# Alternative Hypothesis (H1): There are significant differences in average ratings or revenue between genres.
# We'll split it into separate rows for each genre
df_genres <- movie_analysis %>%
  separate_rows(genres, sep = '\\|')

# ANOVA for revenue
anova_revenue <- aov(revenue ~ genres, data = df_genres)
summary(anova_revenue)

# ANOVA for ratings
anova_ratings <- aov(vote_average ~ genres, data = df_genres)
summary(anova_ratings)

# Split the production companies and count the number of companies for each movie
movie_analysis$num_companies <- sapply(strsplit(movie_analysis$production_companies, ","), length)

# Now plot the number of production companies against popularity
plot(movie_analysis$num_companies, movie_analysis$popularity,
     main = "Number of Production Companies vs. Popularity",
     xlab = "Number of Production Companies",
     ylab = "Popularity",
     pch = 19, col = "orange")

# Fit a linear model using the numeric count of production companies
model <- lm(popularity ~ num_companies, data = movie_analysis)

# Add the regression line to the plot
abline(model, col = "red", lwd = 2)

# Correlation between number of production companies and popularity
cor(movie_analysis$num_companies, movie_analysis$popularity)

