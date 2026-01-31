packages<- function(x) {
  x<- as.character(match.call()[[2]])
  if(!require(x,character.only = TRUE)){
    install.packages(pkgs=x, repos= "https://data.london.gov.uk/")
    require(x,character.only = TRUE)
  }
}
  

packages(caTools)
packages(dplyr)
packages(ggplot2)
packages(caret)
packages(class)
packages(corrplot)

library(readr)
dft_road_casualty_statistics_casualty_2023 <- read_csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/dft-road-casualty-statistics-casualty-2023.csv")
View(dft_road_casualty_statistics_casualty_2023)

#Explore the dataset
names(dft_road_casualty_statistics_casualty_2023 )


#Inspect the dataset
head(dft_road_casualty_statistics_casualty_2023)
str(dft_road_casualty_statistics_casualty_2023)
tail(dft_road_casualty_statistics_casualty_2023) 
summary(dft_road_casualty_statistics_casualty_2023) 
dim(dft_road_casualty_statistics_casualty_2023)

#check null
anyNA(dft_road_casualty_statistics_casualty_2023)
is.null(dft_road_casualty_statistics_casualty_2023)

# Step 1: Remove empty rows and columns
dft_road_casualty_statistics_casualty_2023 <- dft_road_casualty_statistics_casualty_2023 %>%
  filter_all(any_vars(!is.na(.))) %>%  # Remove rows where all values are NA
  select_if(~sum(!is.na(.)) > 0)  # Remove columns with all NA values

# Step 2: Rename columns for consistency (replace spaces with underscores)
colnames(dft_road_casualty_statistics_casualty_2023) <- make.names(colnames(dft_road_casualty_statistics_casualty_2023), unique = TRUE)

# Step 3: Convert categorical variables to factors
dft_road_casualty_statistics_casualty_2023 <- dft_road_casualty_statistics_casualty_2023 %>%
  mutate(across(where(is.character), as.factor))

# Step 4: Convert date columns to proper format (if applicable)
dft_road_casualty_statistics_casualty_2023<- dft_road_casualty_statistics_casualty_2023 %>%
  mutate(across(contains("date"), ~ as.Date(.x, format = "%Y-%m-%d")))

# Step 5: Convert numeric columns (ignoring categorical ones)
dft_road_casualty_statistics_casualty_2023 <- dft_road_casualty_statistics_casualty_2023 %>%
  mutate(across(where(is.character), ~ as.numeric(as.character(.)), .names = "num_{.col}"))

# Step 6: Remove duplicate rows if any
dft_road_casualty_statistics_casualty_2023<- dft_road_casualty_statistics_casualty_2023 %>%
  distinct()

str(dft_road_casualty_statistics_casualty_2023)

# Save the cleaned dataset
write.csv(df, "cleaned_dft_road_casualty_statistics_casualty_2023.csv", row.names = FALSE)

# Step 1: Identify numeric columns
numeric_columns <- dplyr::select(df, where(is.numeric))

# Step 2: Normalize numeric columns using scale()
normalized_numeric <- scale(numeric_columns)

# Normalize numeric columns using scale()
normalized_data <- scale(numeric_columns)

# View first few rows
head(final_data)

# Save the normalized dataset
write.csv(final_data, "normalized_dft_road_casualty_statistics_casualty_2023.csv", row.names = FALSE)


