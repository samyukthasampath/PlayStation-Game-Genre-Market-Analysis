# ================================================================= #
#  1. SETUP: LOAD LIBRARIES
# ================================================================= #
install.packages('randomForest')

library(tidyverse)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(ipred)
library(caret)
library(stringr)
library(lubridate)
library(rpart.plot)
library(rpart)


# ================================================================= #
#  2. DATA CLEANING (Revised and Streamlined)
# ================================================================= #

# Load the dataset, replacing blanks and "--" with NA
# Note: Update the file path to match the location on your computer.
games <- read_csv("/Users/retajmuhsen/Desktop/masters/fall 25/MSBX 5415 (R class)/project/game_details.csv", na = c("", "--"))

# --- DEBUGGING STEP ---
# The following line will print the exact column names from your CSV file.
cat("\n--- Column Names Read from CSV ---\n")
print(colnames(games))
cat("---------------------------------\n\n")


games <- games %>%
  mutate(
    highest_price = str_replace_all(highest_price, "€", "") %>% as.numeric(),
    release_date = as.Date(release_date, format = "%b %d, %Y"),
    only_year = lubridate::year(release_date)
  ) %>%
  dplyr::filter(only_year >= 2007)


cat("--- Missing Values Per Column After Cleaning ---\n")
print(colSums(is.na(games)))
cat("\nNumber of rows after initial cleaning:", nrow(games), "\n")

games_train <- games %>%
  filter(only_year >= 2007 & only_year <= 2021)
games_test  <- games %>% 
  filter(only_year >= 2022 & only_year <= 2025)

#we removed the 'Puzzle / Role playing games / Adventure' genre from the test data because it kept giving us an error even after 
#doing "games_test$genre <- factor(games_test$genre, levels = levels(games_train$genre))". You will see this line of code
#for question 2. Even AI could not help with this error
games_test <- games_test[games_test$genre != 'Puzzle / Role playing games / Adventure', ]

#removing games from 1970, the data set has wrong information. The games with year '1970' werent actually released on 1970.
games <- games %>%
  filter(only_year != 1970)

# ================================================================= #
#  3. EXPLORATORY ANALYSIS & VISUALIZATION
# ================================================================= #

# --- Question 1: What are the most popular game genres? ---

# Split genres like "Action / Shooter" into separate rows
split_genres <- games %>%
  filter(!is.na(genre)) %>%
  separate_rows(genre, sep = "\\s*/\\s*")

# Get a count of unique individual genres
total_unique_genres <- split_genres %>%
  summarise(unique_genre_count = n_distinct(genre))
cat("\nThe total unique number of individual genres is:", total_unique_genres$unique_genre_count, "\n")

# Plot the Top 10 Most Common Game Genres
top_10_genres_plot <- split_genres %>%
  count(genre, sort = TRUE) %>%
  slice_head(n = 10) %>%
  ggplot(aes(x = n, y = reorder(genre, n), fill = genre)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Top 10 Most Common Game Genres",
    subtitle = "Counts are based on splitting combined genre strings",
    x = "Number of Games",
    y = "Genre"
  ) +
  theme_minimal() +
  guides(fill = "none")

print(top_10_genres_plot)



# --- Question 2: Is there a relationship between a game's genre and its price? ---
#WE DID IT A DIFFERENT WAY AT THE END IF THE SCRIPT BELOW

cat("\n--- 2. Relationship Between Genre and Price (Linear Regression) ---\n")

price_genre_model <- lm(highest_price ~ genre, data = games_train)
print(summary(price_genre_model))

#no logistical regression  
#no classification tree either, because classification tree is for trying to predict categorical stuff.
#(and this is NOT categorical)

library(ggplot2)

# Histogram. looks off so we have ti log it
ggplot(games_train, aes(x = highest_price)) +
  geom_histogram(bins = 30, fill = "blue", color = "white") +
  labs(title = "Distribution of Game Prices", x = "Price", y = "Count")

#this looks more symmetrical 
ggplot(games_train, aes(x = log(highest_price + 1))) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Log-Transformed Game Prices",
    x = "Log(Highest Price + 1)",
    y = "Count"
  )

#factoring
games_train$genre <- factor(games_train$genre)
games_test$genre <- factor(games_test$genre, levels = levels(games_train$genre))


#model we are using for predictions 
log_model <- lm(log(highest_price + 1) ~ genre, data = games_train)
summary(log_model)


#predictions
pred_log<-predict(log_model, newdata=games_test) 
predicted_price <- exp(pred_log) - 1
print(pred_log)
print(predicted_price)

#we cant use confusion matrix because this is a regression model
#we created a scatter plot showing predicted vs actual price (using the log model)
#the red line shows how accurate the predicted vs actual prices are
games_test$predicted_price <- predicted_price
ggplot() +
  geom_point(data = games_test, aes(x = highest_price, y = predicted_price), color = "steelblue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Actual vs Predicted Prices",
       x = "Actual Price (€)",
       y = "Predicted Price (€)")

#Residual
#In the summary for 'log_model' it shows us the Residual standard error: 0.594
residuals_log <- residuals(log_model)
residuals_log

#Creating a column for the residuals
#games_train$model_residuals <-residuals_log
#^^^^this gave us the error 'replacement has 2143 rows, data has 2369' so created a model with
#the same number of rows as residuals
log_model_fixed <- lm( log(highest_price + 1) ~ genre, data = games_train,na.action = na.exclude)

residuals_column <- residuals(log_model_fixed)

games_train$residuals <- residuals_column



#TRYING REGRESSION A DIFFERENT WAY
#Trying to do regression while using 'step' function
games_train_complete <- na.omit(games_train)


# 3. Fit the initial model using the *cleaned* data frame
# The number of rows used will now be the same as the number of rows in the data frame.
price_genre_model_step <- lm(highest_price ~ genre + only_year , data = games_train_complete)
print(summary(price_genre_model_step))


# 4. Run the stepwise selection on the consistent data
stepmodel <- step(price_genre_model_step, direction = "backward")
summary(stepmodel)
#Doing it this way (with step) didn't show a different outcome from the first regression we did
#Both showed a weak relationship between price and genre. even after including the different variables in
#the 'games' data set, the outcome was still weak. We believe this is because of to many rows were removed
#because they had NAs. Most of the NAs were in the score related columns/variables.


#BOOTSTRAPING THIS MODEL
#To see if the bagging model made correct predictions, we categorized a game as either 'high', 'low','medium'
# for price. since there are many variations of prices.
#add the 'price_category' target variable to the main dataframe.


price_breaks <- quantile(games$highest_price, probs = c(0, 0.33, 0.66, 1.0), na.rm = TRUE)

games_train <- games_train %>%
  mutate(price_category = cut(
    highest_price,
    breaks = price_breaks,
    labels = c("Low", "Medium", "High"),
    include.lowest = TRUE
  ))

games_test <- games_test %>%
  mutate(price_category = cut(
    highest_price,
    breaks = price_breaks,   # use same quantile cutoffs
    labels = c("Low", "Medium", "High"),
    include.lowest = TRUE
  ))

#  select  predictor variables (only_year, playstation_score, genre) and our target (price_category).
# split multi-genre games and remove any rows with missing data to ensure the models run correctly.
#we split the rows into separate genres so the bagging could work. 
train_data_class <- games_train %>%
  select(game_name ,only_year, genre, price_category) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  na.omit()


test_data_class <- games_test %>%
  select(game_name, only_year, genre, price_category) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  na.omit()


# convert 'genre' to a factor in both sets, ensuring they use the same levels.
# uses information from the test set to define factor levels, which introduces mild data leakage.
#I changed imas factoring here cuz of this^^

train_levels <- unique(train_data_class$genre)
train_levels

train_data_class$genre <- factor(train_data_class$genre)
test_data_class$genre  <- factor(test_data_class$genre, levels = levels(train_data_class$genre))


#can bag the categorical prices (high, low, medium)
cat("\n--- Training Bagging Classification Model ---\n")
set.seed(123) # for reproducibility
bagging_model <- bagging(price_category ~ genre, 
                         data = train_data_class,
                         nbagg = 50)
print(bagging_model)

cat("\n--- Evaluating Bagging Model Performance ---\n")
predictions_bagging <- predict(bagging_model, newdata = test_data_class)
results_bagging <- confusionMatrix(predictions_bagging, test_data_class$price_category)
print(results_bagging)


#The previous bagging model getting predicitions that no game had a price that fell under 'medium'
#SO WE ARE TRYING A DIFFERENT WAY
#  BAGGING MODEL WITH TWO PRICE CATEGORIES (LOW/HIGH)


# split point as the median (0.5) to create two groups.
price_breaks_2 <- quantile(games_train$highest_price, probs = c(0, 0.5, 1.0), na.rm = TRUE)

#two-category classification (high and low) to the training data
games_train_2 <- games_train %>%
  mutate(price_category = cut(
    highest_price,
    breaks = price_breaks_2,
    labels = c("Low", "High"), # FIX 2: Update labels to match the two categories
    include.lowest = TRUE
  ))

# Do the same classification to the test data
games_test_2 <- games_test %>%
  mutate(price_category = cut(
    highest_price,
    breaks = price_breaks_2,   # Use the same cutoffs as the training set
    labels = c("Low", "High"), # FIX 2: Update labels here as well
    include.lowest = TRUE
  ))

# Select variables and split multi-genre rows
train_data_class_2 <- games_train_2 %>%
  select(game_name, only_year, genre, price_category) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  na.omit()

test_data_class_2 <- games_test_2 %>%
  select(game_name, only_year, genre, price_category) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  na.omit()

# Ensure genre factor levels are consistent
train_data_class_2$genre <- factor(train_data_class_2$genre)
test_data_class_2$genre  <- factor(test_data_class_2$genre, levels = levels(train_data_class_2$genre))

# --- Train and Evaluate the Bagging Model ---

cat("\n--- Training Bagging Model (Low/High Categories) ---\n")
set.seed(123) # for reproducibility
bagging_model_binary <- bagging(price_category ~ genre, 
                                data = train_data_class_2,
                                nbagg = 25)

print(bagging_model_binary)

cat("\n--- Evaluating Bagging Model Performance (Low/High Categories) ---\n")
predictions_bagging_binary <- predict(bagging_model_binary, newdata = test_data_class_2)
results_bagging_binary <- confusionMatrix(predictions_bagging_binary, test_data_class_2$price_category)
print(results_bagging_binary)




#Classification Tree
#We did this to just look at tree. decided to use bagging and regression

cat("\n--- Training Single Decision Tree Model ---\n")
set.seed(123)
#classic classification model "without bagging".
tree_model <- rpart(price_category ~ genre,
                    data = train_data_class,
                    method = "class") # Specify 'class' for classification

cat("\n--- Visualizing the Decision Tree ---\n")
rpart.plot(tree_model)

cat("\n--- Evaluating Decision Tree Model Performance ---\n")
predictions_tree <- predict(tree_model, newdata = test_data_class, type = "class")
results_tree <- confusionMatrix(predictions_tree, test_data_class$price_category)
print(results_tree)



# --- Question 3: How has the distribution of genres on PlayStation changed over time? ---
cat("\n--- 3. Distribution of Genres Over Time ---\n")
genre_trends <- games %>%
  filter(!is.na(only_year)) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  mutate(
    genre = str_to_title(str_trim(genre)),
    genre = case_when( #had to ask AI because it wasn't showing one specific genre
      str_detect(genre, "Role.?Playing|Rpg") ~ "Role Playing Game",
      TRUE ~ genre
    )
  ) %>%
  count(only_year, genre) %>%
  group_by(genre) %>%
  filter(sum(n) > 20) %>%
  ungroup()

top_10_genres <- c("Action", "Adventure", "Role Playing Game", "Shooter", "Puzzle",
                   "Arcade", "Strategy", "Unique", "Horror", "Racing")

genre_trends_top10 <- genre_trends %>%
  filter(genre %in% top_10_genres)

# Create and print the plots
plot1 <- ggplot(filter(genre_trends_top10, genre %in% top_10_genres[1:5]),
                aes(x = only_year, y = n, group = genre, color = genre)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ genre, scales = "free_y", ncol = 2) +
  labs(title = "PlayStation Game Releases Over Time (Group 1)", y = "Number of Games Released", x = "Year") +
  theme_light() + theme(legend.position = "none")

plot2 <- ggplot(filter(genre_trends_top10, genre %in% top_10_genres[6:10]),
                aes(x = only_year, y = n, group = genre, color = genre)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ genre, scales = "free_y", ncol = 2) +
  labs(title = "PlayStation Game Releases Over Time (Group 2)", y = "Number of Games Released", x = "Year") +
  theme_light() + theme(legend.position = "none")

print(plot1)
print(plot2)


# ================================================================= #
#  4. STATISTICAL INFERENCE (ANOVA TESTS)
# ================================================================= #


#ANOVA MODEL FOR QUESTION 1

# --- Find the 10 most common genres (as defined in your script) ---
# This part of your code creates the 'top_10_genres' data frame
top_10_genres <- split_genres %>%
  count(genre, sort = TRUE) %>%
  top_n(10, n)

cat("--- Top 10 Most Common Genres ---\n")
print(top_10_genres)

# --- Question 1: Are there significant differences in user ratings across the top 10 genres? ---
cat("\n--- ANOVA Test: Ratings vs. Top 10 Genres ---\n")

# Prepare the data for the ANOVA test
ratings_df <- games %>%
  filter(!is.na(playstation_score), !is.na(genre), playstation_score > 0) %>%
  separate_rows(genre, sep = "\\s*/\\s*") %>%
  # FIX: Filter the data to include ONLY the top 10 most common genres
  filter(genre %in% top_10_genres$genre)

# Perform the ANOVA test
anova_ratings <- aov(playstation_score ~ genre, data = ratings_df)
p_value_ratings <- summary(anova_ratings)[[1]][["Pr(>F)"]][1]

# Print the results
cat("P-value:", p_value_ratings, "\n")
if (p_value_ratings < 0.05) {
  cat("Result: Reject H0 — There are significant differences in ratings among the top 10 genres.\n")
} else {
  cat("Result: Fail to reject H0 — No significant differences found.\n")
}

summary(anova_ratings)





# ================================================================= #
#  ALTERNATE WAY OF DOING REGRESSION FOR QUESTION 2 : Relationship Between Genre and Price
#        Using SPLIT GENRES data 
#   Testing to see if its better to do a regression on the original 'games' data set
#.  or the split_genres data set
# ================================================================= #


cat("\n--- 2. Relationship Between Genre and Price (Linear Regression) ---\n")

# Create train/test from split_genres
games_train_genre <- split_genres %>%
  filter(only_year >= 2007 & only_year <= 2021)

games_test_genre <- split_genres %>%
  filter(only_year >= 2022 & only_year <= 2025)

# Factor 
games_train_genre$genre <- factor(games_train_genre$genre)
games_test_genre$genre <- factor(games_test_genre$genre, levels = levels(games_train$genre))

#  Build regression model 
price_genre_model_split <- lm(log(highest_price + 1) ~ genre, data = games_train_genre)
summary(price_genre_model_split)

# Predictions
pred_log_split <- predict(price_genre_model_split, newdata = games_test_genre)
predicted_price_split <- exp(pred_log_split) - 1
games_test_genre$predicted_price_split <- predicted_price_split

# Scatter plot: predicted vs actual prices
ggplot(games_test_genre, aes(x = highest_price, y = predicted_price_split)) +
  geom_point(color = "steelblue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(
    title = "Actual vs Predicted Prices (Split Genres)",
    x = "Actual Price (€)",
    y = "Predicted Price (€)"
  )