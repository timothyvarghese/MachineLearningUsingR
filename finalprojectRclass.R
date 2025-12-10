
# Part 1, Reading in the Data
housing <- read.csv("C:/Users/tv855/Downloads/housing.csv")
housing$ocean_proximity <- as.factor(housing$ocean_proximity)

# Part 2, EDA and Daata Visualization 

head (housing)
# longitude latitude housing_median_age total_rooms total_bedrooms population
# 1   -122.23    37.88                 41         880            129        322
# 2   -122.22    37.86                 21        7099           1106       2401
# 3   -122.24    37.85                 52        1467            190        496
# 4   -122.25    37.85                 52        1274            235        558
# 5   -122.25    37.85                 52        1627            280        565
# 6   -122.25    37.85                 52         919            213        413
# households median_income median_house_value ocean_proximity
# 1        126        8.3252             452600        NEAR BAY
# 2       1138        8.3014             358500        NEAR BAY
# 3        177        7.2574             352100        NEAR BAY
# 4        219        5.6431             341300        NEAR BAY
# 5        259        3.8462             342200        NEAR BAY
# 6        193        4.0368             269700        NEAR BAY
> tail (housing)
tail (housing)
# longitude latitude housing_median_age total_rooms total_bedrooms
# 20635   -121.56    39.27                 28        2332            395
# 20636   -121.09    39.48                 25        1665            374
# 20637   -121.21    39.49                 18         697            150
# 20638   -121.22    39.43                 17        2254            485
# 20639   -121.32    39.43                 18        1860            409
# 20640   -121.24    39.37                 16        2785            616
# population households median_income median_house_value ocean_proximity
# 20635       1041        344        3.7125             116800          INLAND
# 20636        845        330        1.5603              78100          INLAND
# 20637        356        114        2.5568              77100          INLAND
# 20638       1007        433        1.7000              92300          INLAND
# 20639        741        349        1.8672              84700          INLAND
# 20640       1387        530        2.3886              89400          INLAND

summary (housing)

numeric_housing <- housing[, sapply(housing, is.numeric)]
housingcorrelation_matrix <- cor(numeric_housing)
print(housingcorrelation_matrix)
# Highest Correlation is Median Income but that may be an effect not a cause
# Next Highest is Lattitude (Negative), Total Rooms, Housing Median Age,

# Histograms
hist(housing$median_income)
hist(housing$median_house_value)
hist(housing$latitude)
hist(housing$longitude)
hist(housing$total_rooms)
hist(housing$total_bedrooms)
hist(housing$housing_median_age)
hist(housing$population)

# Boxplots
boxplot(housing$median_house_value, main = "Boxplot of median house price")
boxplot(housing$median_income, main = "Boxplot of median income")
boxplot(housing$latitude, main = "Boxplot of latitude")
boxplot(housing$longitude, main = "Boxplot of longitude")
boxplot(housing$total_rooms, main = "Boxplot of total rooms")
boxplot(housing$total_bedrooms, main = "Boxplot of total bedrooms")
boxplot(housing$housing_median_age, main = "Boxplot of median age")
boxplot(housing$population, main = "Boxplot of population")


# Part 3, Data Transformation 
# Median Imputation for total Bedrooms
median_bedrooms <- median(housing$total_bedrooms, na.rm = TRUE)
# Replace NA values with the calculated median
housing$total_bedrooms[is.na(housing$total_bedrooms)] <- median_bedrooms

install.packages("fastDummies") # Uncomment and run if you don't have it
library(fastDummies)
# Create dummy variables
housing_with_dummies_fast <- dummy_cols(housing, select_columns = "ocean_proximity")

#remove ocean proximity
install.packages("dplyr") # Uncomment and run if you don't have it
library(dplyr)

housing_new <-  housing_with_dummies_fast %>%
  select(-ocean_proximity) 
housing_renamed<- housing_new %>%
  rename("1H OCEAN" = "ocean_proximity_<1H OCEAN", "INLAND" = "ocean_proximity_INLAND",
        "ISLAND" = "ocean_proximity_ISLAND", "NEAR BAY" = 
        "ocean_proximity_NEAR BAY",  "NEAR OCEAN" =  
        "ocean_proximity_NEAR OCEAN")

housing_renamed$mean_bedrooms <- housing_renamed$total_bedrooms  / 
                 housing_renamed$households
housing_renamed$mean_rooms <- housing_renamed$total_rooms  / 
                 housing_renamed$households
housing_final <-  housing_renamed %>%
  select(-total_bedrooms, -total_rooms)
head(housing_final)

#Normalize data set. will do this after 
min_max_scale <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}
# Apply min-max scaling to numerical columns except median_house_value
cleaned_housing <- housing_final %>%
  mutate(across(where(is.numeric) & !median_house_value, min_max_scale))

#Part 4, Creating Training and Test sets
library(caTools)
library (dplyr)

set.seed(123) # for reproducibility
train_index <- sample(1:nrow(cleaned_housing), 0.7 * nrow(cleaned_housing))
train_data <- cleaned_housing [train_index, ]
test_data <- cleaned_housing[-train_index, ]

#Part 5 Create Regression Model using Random Forest
train_x <- train_data %>%
  select(-median_house_value) 
train_y <- train_data$median_house_value

install.packages("randomForest") # Uncomment and run if you don't have it
library(randomForest)

rf = randomForest(x=train_x, y=train_y ,
 ntree=500, importance=TRUE)
names (rf)

#Part 6 Evaluating Model Performance 
#6A RMSE for Trained MOdel
last_element <- rf$mse[length(rf$mse)]
print (last_element) 
#
print (sqrt(last_element))

# [1] 49469.74

# 6B Split Test Data
test_x <- test_data %>%
  select(-median_house_value) 
test_y <- test_data$median_house_value

# 6C RMSE for Test Data
predictions <- predict(rf, newdata = test_x)
rmse <- sqrt(mean((predictions - test_y)^2))
print(paste("RMSE for test data:", rmse))
# [1] "RMSE for test data: 49138.1892857294"


#6D, Comparing RMSE
#Roughly the same RMSE of around 49,000 so no overfit and good predictions

#6E Importance Plots
varImpPlot(rf)


