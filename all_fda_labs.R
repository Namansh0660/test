## Namansh Singh Maurya
## 22MIA1034
## Lab Assignment - 1



## 1. Getting Started and Basic Operations

# a. Start an R session and perform the following calculations
7+5
6-3*(8/2-1)

# b. Use log(), exp(), and sqrt() functions on appropriate inputs 
log(10)
exp(7)
sqrt(25)

# c.Calculate factorial of 5
factorial(5)

# d. Computes the number of ways to choose 3 items from 5
choose(5,3)

# e. Define a constant pi and compute cos(pi), sin(pi/2)
pi = 22/7
cos(pi)
sin(pi/2)

# f. Assign value 10 to a variable using both <- and =. Print the variable.
x <- 10
y = 10
print(x)
print(y)


## 2. Variables and Data Types

# a. Create integer, numeric, logical, complex, and character variables. Use class() and mode() to inspect them
int_var <- 5L
num_var <- 3.14
log_var <- TRUE
comp_var <- 1 + 24
char_var <- "Hello World"
class(int_var); mode(int_var)
class(num_var); mode(num_var)
class(log_var); mode(log_var)
class(comp_var); mode(comp_var)
class(char_var); mode(char_var)

# b. Assign NA to a variable. Use is.na() to test it.
value <- NA
is.na(value)

# c. Compare a variable with a negative number (e.g., x < -3 vs x<-3) and understand the difference.
x <- 5
x < 3
x < -3

# d. Demonstrate case sensitivity by creating a <- 5 and A <- 10.
a <- 5
A <- 10
print(a)
print(A)

# e. Use LETTERS, letters, month.abb, and month.name to print predefined constants.
LETTERS
letters
month.abb
month.name


## 3. Vectors

# a. Create a numeric vector using c() and 5:15.
vec1 <- c(1,2,3,4,5)
print(vec1)
vec2 <- 5:15
print(vec2)

# b. Use seq() to generate a vector from -1.1 to 0.5 in steps of 0.2.
vector <- seq(-1.1 , 0.5 , by=0.2)
vector

# c. Create a logical vector and perform slicing (e.g., x[2:5], x[x > 4]).
x <- c(2,4,6,8,10)
x[2:5]
x[x > 4]

# d. Perform vector math: Add, subtract, multiply, divide two vectors.
v1 <- c(1,2,3)
v2 <- c(4,5,6)
v1 + v2
v1 - v2
v1 * v2
v1 / v2

# e. Find mean, median, sum, standard deviation, IQR of a numeric vector.
nums <- c(10,20,30,40,50,60,70,80,90,100)
mean(nums)
median(nums)
sum(nums)
sd(nums)
IQR(nums)


## 4. Handling Missing Values

# a. Create a vector with NA values. Use mean(x, na.rm=TRUE), is.na(), which(is.na(x)).
x <- c(1,2,NA,4,NA,5)
mean(x, na.rm=TRUE)
is.na(x)
which(is.na(x))

# b. Replace NA values with 0 in a vector.
x[is.na(x)] <- 0
print(x)


## 5. Matrices

# a. Create a matrix using matrix() and fill it by row and by column.
mat <- matrix(seq(1:21), nrow=7,byrow=TRUE)
mat

# b. Use dim(), nrow(), ncol() to inspect matrix dimensions.
dim(mat)
nrow(mat)
ncol(mat)

# c. Perform matrix transpose and multiplication (%*%).
t(mat)
mat %*% t(mat)

# d. Create an identity matrix using diag() and compute the determinant using det().
id <- diag(7)
id
det(id)


## Challenging Question

# Sales Data
shoes_sold <- c(12, 15, 13, 10, 17, 20, 16)
shirts_sold <- c(20, 22, 19, 18, 24, 26, 25)
hats_sold <- c(8, 7, 10, 9, 6, 11, 10)
days <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")


# a. Total units sold for each product during the week
total_shoes <- sum(shoes_sold)
total_shirts <- sum(shirts_sold)
total_hats <- sum(hats_sold)

cat("Total Shoes Sold:", total_shoes, "\n")
cat("Total Shirts Sold:", total_shirts, "\n")
cat("Total Hats Sold:", total_hats, "\n\n")


# b. Average Daily Sales for Each Product
avg_shoes <- mean(shoes_sold)
avg_shirts <- mean(shirts_sold)
avg_hats <- mean(hats_sold)

cat("Average Shoes Sold per Day:", avg_shoes, "\n")
cat("Average Shirts Sold per Day:", avg_shirts, "\n")
cat("Average Hats Sold per Day:", avg_hats, "\n\n")


# c. Day with Highest Overall Sales
total_daily_sales <- shoes_sold + shirts_sold + hats_sold
max_day_index <- which.max(total_daily_sales)
cat("Day with Highest Overall Sales:", days[max_day_index], "\n\n")


# d. Best Sales Day for Each Product
best_day_shoes <- days[which.max(shoes_sold)]
best_day_shirts <- days[which.max(shirts_sold)]
best_day_hats <- days[which.max(hats_sold)]

cat("Best Day for Shoes:", best_day_shoes, "\n")
cat("Best Day for Shirts:", best_day_shirts, "\n")
cat("Best Day for Hats:", best_day_hats, "\n\n")


# e. Percentage Contribution of Each Product to total weekly sales
total_all_sales <- total_shoes + total_shirts + total_hats
perc_shoes <- (total_shoes / total_all_sales) * 100
perc_shirts <- (total_shirts / total_all_sales) * 100
perc_hats <- (total_hats / total_all_sales) * 100

cat("Shoes Contribution (%):", round(perc_shoes, 2), "\n")
cat("Shirts Contribution (%):", round(perc_shirts, 2), "\n")
cat("Hats Contribution (%):", round(perc_hats, 2), "\n")





## Namansh Singh Maurya
## 22MIA1034
## Lab Assignment - 2

# Q1.
sum_of_parts <- function(v) {
  n <- length(v)
  sums <- numeric(n)
  for (i in 1:n) {
    total <- 0
    for (j in i:n) {
      total <- total + v[j]
    }
    sums[i] <- total
  }
  return(sums)
}
v <- c(1, 2, 3, 4, 5)
sum_of_parts(v)


# Q2.
custom_shift <- function(v, k) {
  n <- length(v)
  result <- rep(NA, n)
  for (i in 1:n) {
    shift <- if (v[i] %% 2 == 0) 2 * k else k
    new_index <- i + shift
    if (new_index <= n) {
      result[new_index] <- v[i]
    }
  }
  return(result)
}
v <- c(4,3,11,2,1,5)
k <- 1
custom_shift(v, k)


# Q3.
prices <- matrix(c(
  100, 200, 150, 120, 180,
  110, 195, 145, 130, 175,
  105, 198, 148, 125, 170
), nrow = 3, byrow = TRUE)
prices
discounts <- c(0.1, 0.05, 0.2, 0, 0.15)
discounted_prices <- prices * (1 - discounts)
discounted_prices
total_costs <- rowSums(discounted_prices)
total_costs
cheapest_shop <- which.min(total_costs)
cheapest_shop


# Q4.
df <- data.frame(
  Name = c("Alice", "Bob", "Carol", "David", "Eva"),
  Math = c(85, 56, 90, 45, 75),
  Science = c(78, 67, 95, 50, 85),
  English = c(92, 72, 88, 60, 80)
)
# Add Total column
df$Total <- df$Math + df$Science + df$English
# Add Average column
df$Average <- df$Total / 3
# Add Grade column
df$Grade <- with(df, ifelse(Average >= 85, "A",
                            ifelse(Average >= 70, "B",
                                   ifelse(Average >= 50, "C", "F"))))

# Sort in descending order of Total
df <- df[order(-df$Total),]
df
# Filter students with Grade "A"
df_A <- subset(df, Grade == "A")
df_A



# Q5.
employees <- data.frame(
  EmpID = 1:6,
  Department = c("IT", "HR", "Finance", "IT", "HR", "Finance"),
  Salary = c(60000, 52000, 58000, 62000, 50000, 59000),
  Experience = c(2, 5, 4, 3, 6, 2),
  Rating = c(3, 4, 5, 2, 5, 4)
)
# a) Department with highest avg salary for Experience > 3
exp_gt3 <- subset(employees, Experience > 3)
avg_salary_by_dept <- aggregate(Salary ~ Department, data=exp_gt3, FUN=mean)
highest_avg_salary_dept <- avg_salary_by_dept$Department[which.max(avg_salary_by_dept$Salary)]
highest_avg_salary_dept
# b) EmpID(s) with second highest salary
sorted_salaries <- sort(unique(employees$Salary), decreasing=TRUE)
second_highest_salary <- sorted_salaries[2]
emp_second_highest <- employees$EmpID[employees$Salary == second_highest_salary]
emp_second_highest
# c) Add Promotion Eligible column
employees$PromotionEligible <- ifelse(employees$Experience > 3 & employees$Rating >= 4, "Yes", "No")
emp_second_highest
employees





## Namansh Singh Maurya
## 22MIA1034
## Lab Assignment - 3


## Q1: Extract Border Elements in Clockwise Order from Matrix

mat <- matrix(1:25, nrow = 5, ncol = 5, byrow = TRUE)
get_border_elements <- function(mat) {
  n <- nrow(mat)
  m <- ncol(mat)
  border <- c()
  border <- c(border, mat[1, ])
  border <- c(border, mat[2:(n), m])
  border <- c(border, rev(mat[n, 1:(m-1)]))
  border <- c(border, rev(mat[2:(n-1), 1]))
  return(border)
}
border_elements <- get_border_elements(mat)
cat("Border elements in clockwise order:\n", border_elements, "\n")


## Q2: Employee DataFrame Operations

install.packages("dplyr")
library(dplyr)

employee_df <- data.frame(
  emp_id = c(101, 102, 103, 104, 105),
  name = c("Amit", "Sneha", "Rahul", "Divya", "Kiran"),
  department = c("HR", "IT", "Finance", "IT", "HR"),
  experience = c(5, 3, 7, 2, 4),
  rating = c(4.2, 4.7, 3.8, 4.9, 4.1)
)

# Display basic info
glimpse(employee_df)

# Rows where rating >= 4.5
high_rating <- employee_df %>% filter(rating >= 4.5)
print(high_rating)

# Add bonus_eligible column
employee_df <- employee_df %>%
  mutate(bonus_eligible = ifelse(rating >= 4, "Yes", "No"))

# Average experience per department
avg_experience <- employee_df %>%
  group_by(department) %>%
  summarise(avg_experience = mean(experience))
print(avg_experience)

# Remove employee with emp_id 104
employee_df <- employee_df %>% filter(emp_id != 104)
print(employee_df)

## Q3: Sales DataFrame Operations

Sales <- data.frame(
  Region = c("Mumbai", "Chennai", "Cochin", "Hyderabad", "Delhi", "Chennai"),
  Product = c("Laptop", "Mouse", "Keyboard", "Laptop", "Mouse", "Keyboard"),
  Sales = c(1200, 50, 80, 1500, 60, 90),
  Units = c(5, 10, 8, 6, 12, 9),
  Date = as.Date(c("2023-01-15", "2023-01-16", "2023-01-15", 
                   "2023-01-17", "2023-01-18", "2023-01-19"))
)

# a) Display first 6 rows
head(Sales)

# b) Summary of the dataframe
summary(Sales)

# c) Select Region, Product, and Sales
Sales %>% select(Region, Product, Sales)

# d) Filter where Units > 8
Sales %>% filter(Units > 8)

# e) Total Sales per Region
Sales %>%
  group_by(Region) %>%
  summarise(total_sales = sum(Sales))

# f) Average Units sold per Product
Sales %>%
  group_by(Product) %>%
  summarise(avg_units = mean(Units))





## Namansh Singh Maurya
## 22MIA1034
## Lab Assignment - 4

# PART A. Use Only Vectors,Lists
# a 
day_names <- paste("Day", 1:10)
temperature_celsius <- c(32, 34, 36, 33, 38, 35, 31, 37, 30, 29)
rainfall_mm <- c(0, 5, 0, 10, 0, 2, 15, 0, 20, 12)
weather_condition <- c("Sunny", "Cloudy", "Sunny", "Rainy", "Sunny", "Cloudy", "Rainy", "Sunny", "Rainy", "Rainy")

# b
convert_to_fahrenheit <- function(celsius_vec) {
  return (celsius_vec * 9/5 + 32)
}
temperature_fahrenheit <- convert_to_fahrenheit(temperature_celsius)

# c
# Average temperature
average_temp <- function(temp_c) {
  temp_f <- convert_to_fahrenheit(temp_c)
  cat("Average Temperature (C):", mean(temp_c), "\n")
  cat("Average Temperature (F):", mean(temp_f), "\n")
}
# Total and average rainfall
rainfall_stats <- function(rain_vec) {
  cat("Total Rainfall (mm):", sum(rain_vec), "\n")
  cat("Average Rainfall (mm):", mean(rain_vec), "\n")
}
# Max and Min temperature
temp_range <- function(temp_c) {
  cat("Maximum Temperature (C):", max(temp_c), "\n")
  cat("Minimum Temperature (C):", min(temp_c), "\n")
}
# Count weather conditions
count_conditions <- function(condition_vec) {
  tbl <- table(condition_vec)
  print(tbl)
}

# d
get_hot_days <- function(temp_c, days) {
  return (days[temp_c > 35])
}

# e
rainfall_by_condition <- function(condition_vec, rainfall_vec) {
  tapply(rainfall_vec, condition_vec, sum)
}

# f
most_frequent_condition <- function(condition_vec) {
  tbl <- table(condition_vec)
  return (names(tbl)[which.max(tbl)])
}

# g
plot(rainfall_mm, temperature_celsius,
     main = "Rainfall vs Temperature",
     xlab = "Rainfall (mm)",
     ylab = "Temperature (°C)",
     pch = 12,
     col = "blue")
abline(lm(temperature_celsius ~ rainfall_mm), col = "red")


average_temp(temperature_celsius)
rainfall_stats(rainfall_mm)
temp_range(temperature_celsius)
count_conditions(weather_condition)
print(get_hot_days(temperature_celsius, day_names))
print(rainfall_by_condition(weather_condition, rainfall_mm))
cat("Most Frequent Weather Condition:", most_frequent_condition(weather_condition), "\n")


# PART B. Use DataFrames
#a
weather_df <- data.frame(
  day = day_names,
  temperature_celsius = temperature_celsius,
  rainfall_mm = rainfall_mm,
  weather_condition = weather_condition,
  stringsAsFactors = FALSE
)

#b
str(weather_df)
summary(weather_df)

#c
weather_df$temperature_fahrenheit <- convert_to_fahrenheit(weather_df$temperature_celsius)

#d
hot_days_df <- weather_df[weather_df$temperature_celsius > 35, ]
print(hot_days_df)

#e
sorted_rainfall_df <- weather_df[order(-weather_df$rainfall_mm), ]
print(sorted_rainfall_df)

#f
aggregate(cbind(temperature_celsius, rainfall_mm) ~ weather_condition, 
          data = weather_df, 
          FUN = function(x) c(avg_temp = mean(x), total_rain = sum(x)))

#g
table(weather_df$weather_condition)["Rainy"]






# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 5
# Date: 06/08/2025


# Q1. Cricket analytics
cricket_df <- data.frame(
  Player_Name = c("Virat Kohli", "Joe Root", "Steve Smith", "Babar Azam", "Kane Williamson",
                  "Ben Stokes", "Pat Cummins", "Ravindra Jadeja", "Rashid Khan", "Jasprit Bumrah"),
  Runs = c(12000, 10500, 9500, 8000, 7500, 5000, 1000, 3000, 1500, 800),
  Batting_Average = c(57.5, 52.3, 54.6, 50.2, 49.8, 40.1, 15.3, 32.4, 21.6, 12.5),
  Wickets = c(4, 5, 10, 0, 3, 50, 250, 190, 300, 210),
  Balls_Faced = c(13000, 12000, 11000, 9000, 8500, 7000, 1500, 4000, 2000, 1000)
)
print(cricket_df)

# 1. Who has the highest batting average among all players? 
highest_avg <- cricket_df[which.max(cricket_df$Batting_Average), ]
print(highest_avg$Player_Name)

# 2. What is the total number of runs scored by each player? 
print(cricket_df[, c("Player_Name", "Runs")])

# 3. Which bowler has taken the maximum number of wickets?
top_bowler <- cricket_df[which.max(cricket_df$Wickets), ]
print(top_bowler$Player_Name)

# 4. What is the strike rate of players who scored more than 1000 runs? 
strikers <- subset(cricket_df, Runs > 1000)
strikers$Strike_Rate <- (strikers$Runs / strikers$Balls_Faced) * 100
print(strikers[, c("Player_Name", "Strike_Rate")])



# Q2. Basketball Analytics
# install.packages("readxl")  # Run this only once
library(readxl)
basketball_df <- read_excel("~/Downloads/basketball.xlsx")

# 1. Print columns of the data set. 
colnames(basketball_df)

# 2. Print summary of the data set. 
summary(basketball_df)

# 3. Who has the highest points per game?
basketball_df$Points_Per_Game <- basketball_df$Points / basketball_df$Games_Played
top_scorer <- basketball_df[which.max(basketball_df$Points_Per_Game), ]
print(top_scorer$Player_Name)

# 4. Find players with field goal percentage above 50%. (use subset function)
high_fg <- subset(basketball_df, Field_Goal_Percentage > 50)
print(high_fg$Player_Name)

# 5. Calculate average assists per game for each player.
basketball_df$Assists_Per_Game <- basketball_df$Assists / basketball_df$Games_Played
print(basketball_df[, c("Player_Name", "Assists_Per_Game")])

# 6. Identify the player with the most double-doubles (assume data provided). 
top_doubledouble <- basketball_df[which.max(basketball_df$Double_Doubles), ]
print(top_doubledouble$Player_Name)







train <- read.csv("C:/Users/naman/Downloads/train.csv")
test  <- read.csv("C:/Users/naman/Downloads/test.csv")



# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 6
# Date: 13/08/2025


#Q1. Clean the basket ball dataset which contains NA values for some places.
library(readxl)
basketball_df <- read_excel("/home/ex5/Downloads/BasketBall_NA.xlsx")

# 1. Print number of NA values per row
na_per_row <- apply(basketball_df, 1, function(x) sum(is.na(x)))
print("Number of NA values per row:")
print(na_per_row)

numeric_cols <- sapply(basketball_df, is.numeric)

# 2. Use mean of all non-NA values to impute NA values.
basketball_df[numeric_cols] <- lapply(basketball_df[numeric_cols], function(x) {
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  return(x)
})

# 3. Print the dataset after imputation.
print("Dataset after imputation:")
print(basketball_df)





# Q2. Consider the dataset “sample.txt”. you need to clean the dataset as follows:
# 1. Read comma-separated text file into dataframe
df <- read.csv("/home/ex5/Downloads/sample.txt", header = FALSE, sep = ",", strip.white = TRUE)
df
colnames(df) <- c("ID", "Name", "Product_Review","Review")
df[df == "" | df == " "] <- NA
get_mode <- function(x) {
  freq_val <- names(sort(table(x), decreasing = TRUE))[1]
  return(freq_val)
}

# 2. Impute missing values with mode for each column
df[] <- lapply(df, function(col) {
  col[is.na(col)] <- get_mode(col[!is.na(col)])
  return(col)
})

# 3. Remove all spaces from text fields (using sapply for character cols)
df[] <- lapply(df, function(col) {
  if (is.character(col)) {
    return(gsub(" ", "", col))
  } else {
    return(col)
  }
})
print(df)























x <- c(1,2,3,NA,5)
y <- c(2,4,6,8,10)
cor(x,y, use="complete.obs")







# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 7
# Date: 03/09/2025

#install.packages("dplyr")

# a) Load the dataset and print dimensions
df <- read.csv("/home/ex5/Downloads/Patient.csv", stringsAsFactors = FALSE)
cat("Original dataset dimensions:", dim(df), "\n")

# b) Print dependent and independent variables
cat("Dependent variable: BloodPressure\n")
independent_vars <- names(df)[!names(df) %in% c("ID", "Name", "BloodPressure")]
cat("Independent variables:", paste(independent_vars, collapse = ", "), "\n")

# c) Remove duplicate rows (considering feature vector only)
# Create a subset without ID and Name for duplicate checking
feature_cols <- c("Age", "Gender", "Height_cm", "Weight_kg")
df_features <- df[, feature_cols]
duplicate_rows <- duplicated(df_features)
df_no_duplicates <- df[!duplicate_rows, ]
cat("Dimensions after removing duplicates:", dim(df_no_duplicates), "\n")


# d) Handle outliers (age > 100 OR height > 200cm)
outlier_condition <- (df_no_duplicates$Age > 100 | df_no_duplicates$Height_cm > 200)
outlier_condition[is.na(outlier_condition)] <- FALSE  # Handle NA values
outliers <- df_no_duplicates[outlier_condition, ]
cat("Number of outliers found:", nrow(outliers), "\n")
df_no_outliers <- df_no_duplicates[!outlier_condition, ]
cat("Dimensions after removing outliers:", dim(df_no_outliers), "\n")


# e) Handle missing values
# Check for missing values
missing_counts <- sapply(df_no_outliers, function(x) sum(is.na(x)))
print("Missing values per column:")
print(missing_counts)

# Mean/median imputation for numeric columns
numeric_cols <- c("Age", "Height_cm", "Weight_kg", "BloodPressure")
for(col in numeric_cols) {
  if(sum(is.na(df_no_outliers[[col]])) > 0) {
    mean_val <- mean(df_no_outliers[[col]], na.rm = TRUE)
    df_no_outliers[[col]][is.na(df_no_outliers[[col]])] <- mean_val
    cat("Imputed", sum(is.na(df_no_outliers[[col]])), "missing values in", col, "with mean:", round(mean_val, 2), "\n")
  }
}

# Mode imputation for categorical columns
mode_function <- function(x) {
  ux <- unique(x[!is.na(x)])
  if(length(ux) == 0) return(NA)
  ux[which.max(tabulate(match(x, ux)))]
}

if(sum(is.na(df_no_outliers$Gender)) > 0) {
  mode_gender <- mode_function(df_no_outliers$Gender)
  df_no_outliers$Gender[is.na(df_no_outliers$Gender)] <- mode_gender
  cat("Imputed missing Gender values with mode:", mode_gender, "\n")
}


# f) Convert Gender to factor
df_no_outliers$Gender <- as.factor(df_no_outliers$Gender)
cat("Gender converted to factor with levels:", levels(df_no_outliers$Gender), "\n")


# g) Create BMI column
df_no_outliers$BMI <- df_no_outliers$Weight_kg / ((df_no_outliers$Height_cm / 100)^2)
df_no_outliers$BMI <- round(df_no_outliers$BMI, 2)
print(df_no_outliers$BMI)


# h) Categorize BMI using WHO classification
df_no_outliers$BMI_Category <- cut(df_no_outliers$BMI,
                                   breaks = c(-Inf, 18.5, 25, 30, Inf),
                                   labels = c("Underweight", "Normal", "Overweight", "Obese"),
                                   right = FALSE)
print(df_no_outliers$BMI_Category)


# i) Print first 10 records and save to new CSV
cat("\nFirst 10 records of processed dataset:\n")
print(head(df_no_outliers, 10))

# Save the processed dataset to a new CSV file
write.csv(df_no_outliers, "processed_patient_data.csv", row.names = FALSE)
cat("\nProcessed dataset saved as 'processed_patient_data.csv'\n")

# Summary statistics
cat("\nFinal dataset dimensions:", dim(df_no_outliers), "\n")
cat("\nBMI Category distribution:\n")
print(table(df_no_outliers$BMI_Category))

# Display structure of final dataset
cat("\nDataset structure:\n")
str(df_no_outliers)







# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 8
# Date: 17/09/2025

# Q1. Consider mtcars dataset, which comes preloaded in R. It contains real-world data about fuel consumption and performance of different car models.
## a. Load the dataset and show first 5 records.
data(mtcars)
print("First 5 records of the mtcars dataset:")
head(mtcars, 5)

## b. Calculate Covariance of the following variables. Interpret the covariance values.\n i. mpg – Miles per gallon (fuel efficiency)\nii. hp – Horsepower\niii. wt – Weight of the car\niv. qsec – 1/4 mile time
mtcars_subset <- mtcars[, c("mpg", "hp", "wt", "qsec")]
covariance_matrix <- cov(mtcars_subset)
print("Covariance Matrix:")
print(covariance_matrix)

## c. Similarly, calculate Correlation of the above variables. Interpret the correlation values. 
correlation_matrix <- cor(mtcars_subset)
print("Correlation Matrix:")
print(correlation_matrix)
# # Interpretation
# Interpretation of Correlation Values
# Correlation standardizes covariance, providing a value between -1 and +1 that indicates the strength and direction of a linear relationship.
# Strongest Positive Correlation: The strongest positive correlation is between wt and hp (0.66). This indicates a moderately strong positive linear relationship: heavier cars tend to have more horsepower.
# Strongest Negative Correlation: The strongest negative correlation is between mpg and wt (-0.87). This signifies a very strong negative linear relationship: as car weight increases, fuel efficiency decreases significantly.
# Other Relationships: mpg and hp also have a strong negative correlation (-0.78), while hp and qsec have a moderately strong negative correlation (-0.71), suggesting cars with more horsepower are faster (have a lower 1/4 mile time).

## d. Compute Correlation matrix. Identify the two strongest correlations (positive & negative)
correlation_matrix
which(correlation_matrix == max(correlation_matrix[correlation_matrix != 1]), arr.ind = TRUE)
which(correlation_matrix == min(correlation_matrix), arr.ind = TRUE)
# Interpretation (for mtcars):
# Strongest Positive Correlation: wt and hp (0.65) or others depending.
# Strongest Negative Correlation: mpg and wt (-0.86).

## e. Draw the Correlation heatmap using corrplot
#install.packages("corrplot")
library(corrplot)
# Plot correlation heatmap
corrplot(correlation_matrix, method = "color", type = "full", 
         tl.col = "black", tl.srt = 45, addCoef.col = "black")


# Q2. Consider public weather dataset (e.g., daily temperature, humidity, rainfall). Download the dataset from Kaggle.
## a. Load the dataset and answer the following:\n i. How many rows and columns does the dataset contain?\n ii. Which variables are numeric and suitable for covariance/correlation analysis?\n iii. Are there any missing values?
# install.packages("readr")
library(readr)
weather_data <- read.csv("/home/ex5/Downloads/weather.csv")
# (i) Dimensions
dim(weather_data)
# (ii) Identify numeric variables
sapply(weather_data, is.numeric)
# (iii) Check missing values
colSums(is.na(weather_data))

## b. Print the minimum, maximum, and mean values of temperature
min(weather_data$Temp)
max(weather_data$Temp)
mean(weather_data$Temp)

## c. Pre-process : omit any null values (use na.omit())
weather_data <- na.omit(weather_data)
weather_data

## d. Compute covariance matirx and find out which variable pair has the highest covariance
numeric_vars <- weather_data[, c("Temp", "Humidity", "Rainfall")]
cov_matrix <- cov(numeric_vars)
cov_matrix
which(cov_matrix == max(cov_matrix[lower.tri(cov_matrix)]), arr.ind = TRUE)

## e. Draw a scatter plot to describe the relationship between Rainfall and Humidity. pairs(weather_data, main="Weather Variables Scatter Plot")
## Do you see any linear trends in the scatter plots? Which variables show the clearest trend?
plot(weather_data$Humidity, weather_data$Rainfall,
     xlab = "Humidity", ylab = "Rainfall",
     main = "Scatter plot: Rainfall vs Humidity",
     col = "blue", pch = 19)

pairs(numeric_vars, main = "Weather Variables Scatter Plot")
# Interpretation
# Temp vs Humidity → clear negative trend (as temperature rises, humidity decreases).
# Humidity vs Rainfall → positive trend (higher humidity → more rain).

## f. Write your inference on Temperature vs Humidity, Humidity vs Rainfall.
# Temperature vs Humidity: Inverse relationship. Hotter days are drier.
# Humidity vs Rainfall: Positive relationship. Rainfall occurs on days with higher humidity.








# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 9
# Date: 24/09/2025


# -----------------------
# Load libraries
# -----------------------
library(tidyverse)
library(caret)
library(corrplot)
library(Metrics)


# -----------------------
# 1. Load datasets
# -----------------------
train <- read.csv("C:/Users/naman/Downloads/train.csv")
test  <- read.csv("C:/Users/naman/Downloads/test.csv")
str(train)
summary(train)


# -----------------------
# 2. Variables
# -----------------------
target <- "SalePrice"
predictors <- setdiff(names(train), target)
cat("Target variable:", target, "\n")
cat("Number of predictors:", predictors, "\n")


# -----------------------
# 3. Correlation (numeric vars only)
# -----------------------
numeric_vars <- train %>% select(where(is.numeric))
cor_matrix <- cor(numeric_vars, use = "pairwise.complete.obs")
corrplot(cor_matrix, method = "color", type = "full", tl.cex = 0.7)
print(sort(cor_matrix[,"SalePrice"], decreasing = TRUE))


# -----------------------
# 4. Preprocessing
# -----------------------
# Handle missing values (median for numeric, mode for categorical)
preprocess_data <- function(df) {
  for (col in names(df)) {
    if (is.numeric(df[[col]])) {
      df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
    } else {
      mode_val <- names(sort(table(df[[col]]), decreasing = TRUE))[1]
      df[[col]][is.na(df[[col]])] <- mode_val
    }
  }
  return(df)
}
train_clean <- preprocess_data(train)
test_clean  <- preprocess_data(test)

# Remove constant predictors (only one unique value)
drop_constant_cols <- function(df) {
  df[, sapply(df, function(x) length(unique(x)) > 1)]
}
train_no_const <- drop_constant_cols(train_clean[, predictors])
test_no_const  <- drop_constant_cols(test_clean[, predictors])

# Ensure both have same predictors
common_predictors <- intersect(names(train_no_const), names(test_no_const))
train_no_const <- train_no_const[, common_predictors]
test_no_const  <- test_no_const[, common_predictors]

# Dummy encoding
dummies <- dummyVars(~ ., data = train_no_const)
train_encoded <- data.frame(predict(dummies, newdata = train_no_const))
test_encoded  <- data.frame(predict(dummies, newdata = test_no_const))

# Add target back
train_encoded$SalePrice <- train_clean$SalePrice


# -----------------------
# 5. Remove zero-variance predictors
# -----------------------
# Remove zero-variance predictors (only predictors, not target)
nzv <- nearZeroVar(train_encoded[, setdiff(names(train_encoded), "SalePrice")], 
                   saveMetrics = TRUE)
# Keep only predictors that are NOT nzv
predictors_keep <- rownames(nzv)[!nzv$nzv]
train_filtered <- train_encoded[, c(predictors_keep, "SalePrice")]
test_filtered  <- test_encoded[, predictors_keep]
train_filtered
test_filtered

# -----------------------
# 6. Train/test split
# -----------------------
set.seed(123)
trainIndex <- createDataPartition(train_filtered$SalePrice, p = 0.8, list = FALSE)
train_data <- train_filtered[trainIndex, ]
test_data  <- train_filtered[-trainIndex, ]
train_data
test_data


# -----------------------
# 7. Linear Regression
# -----------------------
model <- lm(SalePrice ~ ., data = train_data)
summary(model)


# -----------------------
# 8. Predictions & Evaluation
# -----------------------
predictions <- predict(model, newdata = test_data)
rmse_val <- rmse(test_data$SalePrice, predictions)
r2_val   <- cor(test_data$SalePrice, predictions)^2

cat("Predictions:", predictions[1:20], "\n")
cat("RMSE:", rmse_val, "\n")
cat("R²:", r2_val, "\n")







# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 9
# Date: 15/10/2025

required_pkgs <- c("dplyr", "tidyr", "caret", "data.table", "corrplot", "ggplot2", "randomForest", "pROC", "caTools")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[,"Package"]) ]
if(length(new_pkgs)) install.packages(new_pkgs, repos = "https://cloud.r-project.org")

library(dplyr)
library(tidyr)
library(caret)
library(data.table)
library(corrplot)
library(ggplot2)
library(randomForest)
library(pROC)
library(caTools)

# -----------------------------
# 1. Load the dataset
# -----------------------------
file_path <- "C:/Users/naman/Downloads/Titanic-Dataset.csv"
titanic <- fread(file_path, stringsAsFactors = FALSE, data.table = FALSE)
cat("Dataset loaded. Rows:", nrow(titanic), " Columns:", ncol(titanic), "\n")
str(titanic)

# -----------------------------
# 2. Data Cleaning
# -----------------------------
missing_counts <- sapply(titanic, function(x) sum(is.na(x) | x == ""))
missing_df <- data.frame(column = names(missing_counts), missing = missing_counts, row.names = NULL)
cat("Missing values per column:\n")
print(missing_df)

threshold <- 0.5 * nrow(titanic)
cols_to_drop <- missing_df$column[missing_df$missing > threshold]
cat("Columns with >50% missing (will be dropped):", paste(cols_to_drop, collapse = ", "), "\n")
if(length(cols_to_drop) > 0) titanic <- titanic[, !(names(titanic) %in% cols_to_drop)]

if("Age" %in% names(titanic)){
  age_median <- median(titanic$Age, na.rm = TRUE)
  titanic$Age[is.na(titanic$Age)] <- age_median
  cat("Filled missing Age with median:", age_median, "\n")
}

if("Embarked" %in% names(titanic)){
  embarked_mode <- names(sort(table(titanic$Embarked), decreasing = TRUE))[1]
  titanic$Embarked[titanic$Embarked == "" | is.na(titanic$Embarked)] <- embarked_mode
  cat("Filled missing Embarked with mode:", embarked_mode, "\n")
}

dup_count <- sum(duplicated(titanic))
cat("Number of duplicate rows found:", dup_count, "\n")
if(dup_count > 0) titanic <- titanic[!duplicated(titanic), ]

missing_counts_after <- sapply(titanic, function(x) sum(is.na(x) | x == ""))
cat("Missing values per column AFTER cleaning:\n")
print(data.frame(column = names(missing_counts_after), missing = missing_counts_after, row.names = NULL))

# -----------------------------
# 3. Data Pre-processing
# -----------------------------
if("Sex" %in% names(titanic)){
  titanic$Sex <- ifelse(tolower(titanic$Sex) == "male", 1, 0)
}

if("Embarked" %in% names(titanic)){
  titanic$Embarked <- as.factor(titanic$Embarked)
  embarked_dummies <- model.matrix(~ Embarked - 1, data = titanic)
  titanic <- cbind(titanic, embarked_dummies)
  titanic$Embarked <- NULL
}

drop_if_present <- c("PassengerId", "Name", "Ticket", "Cabin")
present_to_drop <- intersect(drop_if_present, names(titanic))
if(length(present_to_drop) > 0) titanic <- titanic[, !(names(titanic) %in% present_to_drop)]
cat("Dropped columns:", paste(present_to_drop, collapse = ", "), "\n")

if("Survived" %in% names(titanic)){
  titanic$Survived <- as.factor(titanic$Survived)
}

numeric_cols <- names(titanic)[sapply(titanic, is.numeric)]
cat("Numeric columns to be normalized:", paste(numeric_cols, collapse = ", "), "\n")

if(length(numeric_cols) > 0){
  preproc <- preProcess(titanic[, numeric_cols, drop = FALSE], method = c("center", "scale"))
  titanic_scaled <- predict(preproc, titanic[, numeric_cols, drop = FALSE])
  titanic[, numeric_cols] <- titanic_scaled
}

nzv <- nearZeroVar(titanic, saveMetrics = TRUE)
if(any(nzv$nzv)){
  nzv_names <- rownames(nzv)[nzv$nzv]
  titanic <- titanic[, !(names(titanic) %in% nzv_names)]
  cat("Removed near-zero variance features:", paste(nzv_names, collapse = ", "), "\n")
}

num_for_corr <- names(titanic)[sapply(titanic, is.numeric)]
if(length(num_for_corr) > 1){
  corr_mat <- cor(titanic[, num_for_corr], use = "pairwise.complete.obs")
  highCorr <- findCorrelation(corr_mat, cutoff = 0.9, names = TRUE, exact = TRUE)
  if(length(highCorr) > 0){
    titanic <- titanic[, !(names(titanic) %in% highCorr)]
    cat("Removed highly correlated features:", paste(highCorr, collapse = ", "), "\n")
  }
}

# -----------------------------
# 4. Split Data: train and test sets
# -----------------------------
set.seed(42)
split <- sample.split(titanic$Survived, SplitRatio = 0.8)
train <- subset(titanic, split == TRUE)
test  <- subset(titanic, split == FALSE)
cat("Train rows:", nrow(train), " Test rows:", nrow(test), "\n")

# -----------------------------
# 5. Heatmap of numeric features correlation
# -----------------------------
num_cols_final <- names(train)[sapply(train, is.numeric)]
if(length(num_cols_final) > 1){
  corr_mat_final <- cor(train[, num_cols_final], use = "pairwise.complete.obs")
  cat("Correlation matrix of numeric features:\n")
  print(corr_mat_final)
  corrplot(corr_mat_final, method = "color", type = "full", tl.cex = 0.8, number.cex = 0.7, addCoef.col = "black")
} else {
  cat("Not enough numeric features to create a correlation heatmap.\n")
}

# -----------------------------
# 6. Apply machine learning models
# -----------------------------
predictors <- setdiff(names(train), "Survived")
formula <- as.formula(paste("Survived ~", paste(predictors, collapse = " + ")))

# Logistic Regression
cat("Training Logistic Regression...\n")
log_model <- glm(formula, data = train, family = binomial)
summary(log_model)

log_probs <- predict(log_model, newdata = test, type = "response")
log_pred <- as.factor(ifelse(log_probs > 0.5, 1, 0))

conf_log <- confusionMatrix(log_pred, test$Survived, positive = "1")
cat("Logistic Regression Confusion Matrix:\n")
print(conf_log)

roc_log <- roc(as.numeric(as.character(test$Survived)), as.numeric(log_probs))
cat(sprintf("Logistic Regression AUC: %.4f\n", auc(roc_log)))

# Random Forest
cat("Training Random Forest...\n")
train$Survived <- as.factor(train$Survived)
rf_model <- randomForest(formula, data = train, ntree = 200, importance = TRUE)
print(rf_model)

rf_probs <- predict(rf_model, newdata = test, type = "prob")[, "1"]
rf_pred <- as.factor(ifelse(rf_probs > 0.5, 1, 0))

conf_rf <- confusionMatrix(rf_pred, test$Survived, positive = "1")
cat("Random Forest Confusion Matrix:\n")
print(conf_rf)

roc_rf <- roc(as.numeric(as.character(test$Survived)), as.numeric(rf_probs))
cat(sprintf("Random Forest AUC: %.4f\n", auc(roc_rf)))

cat("Random Forest Variable Importance:\n")
varImpPlot(rf_model, main = "Random Forest Variable Importance")

# -----------------------------
# 7. Print summaries
# -----------------------------
cat("\n==============================\n")
cat("LOGISTIC REGRESSION SUMMARY\n")
cat("==============================\n")
print(summary(log_model))
cat("\nConfusion Matrix:\n")
print(conf_log)
cat(sprintf("AUC: %.4f\n", auc(roc_log)))

cat("\n==============================\n")
cat("RANDOM FOREST SUMMARY\n")
cat("==============================\n")
print(rf_model)
cat("\nConfusion Matrix:\n")
print(conf_rf)
cat(sprintf("AUC: %.4f\n", auc(roc_rf)))

cat(sprintf("Logistic Regression Accuracy: %.4f\n", conf_log$overall["Accuracy"]))
cat(sprintf("Sensitivity: %.4f\n", conf_log$byClass["Sensitivity"]))
cat(sprintf("Specificity: %.4f\n", conf_log$byClass["Specificity"]))







# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 11
# Date: 15/10/2025

# Load necessary packages
library(dplyr)
library(ggplot2)

# 1️⃣ Load the dataset
auto <- read.csv("C:/Users/naman/Downloads/Automobile.csv", na.strings = "?")

# 2️⃣ Replace '?' with NA and handle missing data
# (na.strings in read.csv() already converted '?' to NA)
cat("Missing values per column:\n")
print(colSums(is.na(auto)))

# Handle missing values — using mean/median for numeric, mode for categorical
for (col in names(auto)) {
  if (is.numeric(auto[[col]])) {
    auto[[col]][is.na(auto[[col]])] <- mean(auto[[col]], na.rm = TRUE)
  } else {
    mode_val <- names(sort(table(auto[[col]]), decreasing = TRUE))[1]
    auto[[col]][is.na(auto[[col]])] <- mode_val
  }
}

# 3️⃣ Summary statistics before outlier removal
cat("\nSummary statistics (before outlier removal):\n")
print(summary(auto))

# 4️⃣ Outlier Detection

# ---- (a) Boxplot method ----
numeric_cols <- sapply(auto, is.numeric)
auto_numeric <- auto[, numeric_cols]

# Boxplots for all numeric variables
par(mfrow = c(2, 2))
for (col in names(auto_numeric)) {
  boxplot(auto_numeric[[col]], main = paste("Boxplot of", col))
}

# ---- (b) IQR method ----
outlier_indices_iqr <- list()
for (col in names(auto_numeric)) {
  Q1 <- quantile(auto_numeric[[col]], 0.25)
  Q3 <- quantile(auto_numeric[[col]], 0.75)
  IQR_val <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR_val
  upper_bound <- Q3 + 1.5 * IQR_val
  outlier_indices_iqr[[col]] <- which(auto_numeric[[col]] < lower_bound | auto_numeric[[col]] > upper_bound)
}

# Combine all unique outlier indices
all_outliers_iqr <- unique(unlist(outlier_indices_iqr))
cat("\nNumber of outliers detected using IQR method:", length(all_outliers_iqr), "\n")

# ---- (c) Z-score method ----
z_scores <- as.data.frame(scale(auto_numeric))
outlier_indices_z <- which(apply(z_scores, 1, function(x) any(abs(x) > 3)))
cat("Number of outliers detected using Z-score method:", length(outlier_indices_z), "\n")

# 5️⃣ Remove outliers (using IQR here for cleaning)
auto_clean <- auto[-all_outliers_iqr, ]

# 6️⃣ Summary statistics after outlier removal
cat("\nSummary statistics (after outlier removal):\n")
print(summary(auto_clean))

# Compare dimensions before and after
cat("\nBefore cleaning:", nrow(auto), "rows")
cat("\nAfter cleaning:", nrow(auto_clean), "rows\n")








# Name: Namansh Singh Maurya
# Reg.No: 22MIA1034
# Lab Assignment - 12
# Date: 30/10/2025

# Q1: Basic Data Visualization
data(mtcars)

#️ (i) Histogram of mpg
png("hist_mpg.png")  # Save as PNG
hist(mtcars$mpg,
     col = "skyblue",
     main = "Distribution of Miles per Gallon (mpg)",
     xlab = "Miles per Gallon",
     ylab = "Frequency",
     border = "white")
dev.off()

# ️(ii) Scatter plot of mpg vs hp
png("scatter_mpg_hp.png")
plot(mtcars$hp, mtcars$mpg,
     col = "tomato",
     main = "Scatter Plot of MPG vs Horsepower",
     xlab = "Horsepower (hp)",
     ylab = "Miles per Gallon (mpg)",
     pch = 19)
dev.off()

# (iii) Boxplot of mpg by number of cylinders
png("boxplot_mpg_cyl.png")
boxplot(mpg ~ cyl,
        data = mtcars,
        col = c("lightgreen", "lightblue", "lightpink"),
        main = "MPG across Cylinder Counts",
        xlab = "Number of Cylinders",
        ylab = "Miles per Gallon (mpg)")
dev.off()

# Q2: Visualizing Data with ggplot2 

# (i) Install and load ggplot2
install.packages("ggplot2")
library(ggplot2)

# (ii) Load diamonds dataset
data(diamonds)

# ️(iii) Scatter plot: carat vs price, colored by cut
p1 <- ggplot(diamonds, aes(x = carat, y = price, color = cut)) +
  geom_point(alpha = 0.5) +
  labs(title = "Carat vs Price by Cut",
       x = "Carat",
       y = "Price (USD)") +
  theme_minimal()

ggsave("scatter_carat_price.png", plot = p1)

# ️(iii) Boxplot: price by color
p2 <- ggplot(diamonds, aes(x = color, y = price, fill = color)) +
  geom_boxplot() +
  labs(title = "Price Distribution by Diamond Color",
       x = "Color",
       y = "Price (USD)") +
  theme_classic()

ggsave("boxplot_price_color.png", plot = p2)

# ️(iii) Density plot: price filled by clarity
p3 <- ggplot(diamonds, aes(x = price, fill = clarity)) +
  geom_density(alpha = 0.6) +
  labs(title = "Density of Diamond Prices by Clarity",
       x = "Price (USD)",
       y = "Density") +
  theme_light()

ggsave("density_price_clarity.png", plot = p3)

#Q3. Interactive Data Visualization with Plotly

# Install and load plotly
install.packages("plotly")
library(plotly)

# (i) Load iris dataset (built-in in R, no need to download)
data(iris)

# (ii) Create interactive scatter plot
fig <- plot_ly(
  data = iris,
  x = ~Sepal.Length,
  y = ~Sepal.Width,
  color = ~Species,
  type = 'scatter',
  mode = 'markers',
  hoverinfo = 'text',
  text = ~paste('Sepal.Length:', Sepal.Length,
                '<br>Sepal.Width:', Sepal.Width,
                '<br>Petal.Length:', Petal.Length,
                '<br>Petal.Width:', Petal.Width,
                '<br>Species:', Species)
)

fig <- fig %>% layout(
  title = "Interactive Scatter Plot of Iris Sepal Dimensions",
  xaxis = list(title = "Sepal Length"),
  yaxis = list(title = "Sepal Width")
)

# ️(iii) Export as HTML
htmlwidgets::saveWidget(fig, "iris_scatter_plot.html")
