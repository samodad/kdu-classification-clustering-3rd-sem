#Load the packages
library(cluster)
library(readr)
library(factoextra)
library(reshape2)
library(dplyr)
library(NbClust)
library(GGally)

#Read the data file
df<- read_csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/Classification/dft-road-casualty-statistics-casualty-2023.csv")
View(df)

#Inspect the dataset
names(df) 
head(df) 
tail(df) 
str(df)

# Check the dimension and number of points of the dataset
nrow(df) 
ncol(df) 
dim(df) 

class(df)
rm(df)  # Remove existing df object
df <- read.csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/Classification/dft-road-casualty-statistics-casualty-2023.csv", stringsAsFactors = FALSE)
numeric_df <- df[, sapply(df, is.numeric), drop = FALSE]
head(numeric_df)  # Check if it worked
pairs(numeric_df)


# Load necessary libraries (if required)
library(ggplot2)
# Load the dataset
df <- read.csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/Classification/dft-road-casualty-statistics-casualty-2023.csv", stringsAsFactors = FALSE)

# Check the column names to find relevant ones
colnames(df)
plot(car_passenger~casualty_severity, data = df)


# Add labels using a categorical column (accident_reference assumed as identifier)
with(df, text(car_passenger~casualty_severity, labels=accident_reference, pos=4, cex=0.7))


# Add labels with position adjustment to reduce overlap
with(df, text(car_passenger, casualty_severity, 
              labels=accident_reference, pos=4, cex=0.6))



typeof(df)
df <- data.frame(
  accident_reference = c("A001", "A002", "A003"),
  var1 = c(10, 20, 30),
  var2 = c(5, 15, 25)
)
class(df)
# Ensure df is a data frame
if (!is.data.frame(df)) {
  stop("Error: 'df' is not a data frame. Please load or define it correctly.")
}

# Extract the first column (assumed to be categorical)
company <- df[[1]]  # Use [[1]] to correctly extract the first column

# Select only numeric columns for normalization
df_numeric <- df[sapply(df, is.numeric)]

# Define normalization function
normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

# Apply normalization function to all numeric columns
df_normalized <- as.data.frame(lapply(df_numeric, normalize))

# Add the categorical column back to the dataset
df_normalized$accident_reference <- company  

# Rearrange the columns: move "accident_reference" to the first position
df_normalized <- df_normalized[, c(ncol(df_normalized), 1:(ncol(df_normalized) - 1))]

# Display the first few rows of the normalized dataset
head(df_normalized)


# Select only numeric columns for normalization
df_numeric <- df[sapply(df, is.numeric)]

# Compute the Euclidean distance matrix
distance <- dist(df_numeric, method = "euclidean")

# Display the distance matrix
print(distance)


# Print distance matrix rounded to 3 decimals
print(round(as.matrix(distance), 3))

# Install factoextra package if not already installed
if (!require(factoextra)) install.packages("factoextra", dependencies = TRUE)

# Load factoextra package
library(factoextra)

# Select only numeric columns for normalization
df_numeric <- df[sapply(df, is.numeric)]

# Compute the Euclidean distance matrix
distance <- dist(df_numeric, method = "euclidean")

# Visualize the distance matrix
fviz_dist(distance)


# Install and load required package
if (!require(factoextra)) install.packages("factoextra", dependencies = TRUE)
library(factoextra)

# Ensure df is a data frame
if (!is.data.frame(df)) {
  stop("Error: 'df' is not a data frame. Please load or define it correctly.")
}

# Extract the first column (assumed to be categorical) as company names
company_names <- df[[1]]  # Use [[1]] to extract it as a vector

# Select only numeric columns for normalization
df_numeric <- df[sapply(df, is.numeric)]

# Compute the Euclidean distance matrix
distance <- dist(df_numeric, method = "euclidean")

# Visualize the distance matrix
fviz_dist(distance)

# Set company names as row names in df_numeric
rownames(df_numeric) <- company_names

# Display first few rows to verify
head(df_numeric)

# Ensure the number of clusters is not greater than the number of rows
num_clusters <- min(3, num_rows_after_removal)  # Adjust if needed

# Perform K-means clustering
kc <- kmeans(df_normalized[,-1], centers = num_clusters)

# Print clustering result
print(kc)

# Visualize clusters
fviz_cluster(kc, data = df_normalized[,-1])

# Ensure the number of clusters does not exceed the number of rows
num_clusters <- min(3, num_rows_after_removal)

# Perform K-means clustering
kc <- kmeans(df_normalized[,-1], centers = num_clusters)

# Print clustering result
print(kc)

# Ensure K-means clustering is performed first
set.seed(123)

# Ensure number of clusters is less than or equal to the number of rows
num_clusters <- min(2, nrow(df_normalized))  # Adjust cluster count if needed
kc <- kmeans(df_normalized, centers = num_clusters)  # Perform K-means clustering on the entire dataset

# Visualize clusters using clusplot (using the entire dataset excluding the first column)
library(cluster)
clusplot(df_normalized, kc$cluster, color = TRUE, shade = TRUE, lines = 0)



# Load dataset correctly
df <- read.csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/Classification/dft-road-casualty-statistics-casualty-2023.csv")
 
# Convert to a dataframe (if needed)
df <- as.data.frame(df)

# Verify the dataset structure
str(df)  # Check the structure of df

# Load necessary libraries
library(dplyr)  # For data manipulation

# Assume 'df' is your original dataset. Convert it to a dataframe if needed.
df <- as.data.frame(df)

# Select only numeric columns for normalization
df_numeric <- df %>% select(where(is.numeric))

# Normalize numeric columns using Min-Max Scaling
normalize <- function(x) {
  return ((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

df_normalized <- as.data.frame(lapply(df_numeric, normalize))

# Check if df_normalized is created successfully
print(head(df_normalized))  # Display first few rows

# Ensure the data frame only contains numeric columns
dft_numeric <- df_normalized %>% select(where(is.numeric))

# Display first few rows to verify
print(head(dft_numeric))


# Load necessary libraries
library(cluster)      # For clustering functions
library(clustertend)  # For Hopkins statistic
library(dplyr)        # For data manipulation

# Load the dataset (Ensure correct path)
df <- read.csv("C:/Samoda/KDU/2nd year/3rd semester/Fundamentals of Data Mining/Assignment/Classification/dft-road-casualty-statistics-casualty-2023.csv")


# Convert to dataframe if necessary
df <- as.data.frame(df)

# Select only numeric columns
df_numeric <- df %>% select(where(is.numeric))

# Remove rows with NA values (Hopkins test requires complete data)
df_numeric <- na.omit(df_numeric)

# Calculate the Hopkins statistic
set.seed(123)  # For reproducibility
hopkins_stat <- hopkins(df_numeric, n = nrow(df_numeric) - 1)

# Print the Hopkins statistic
print(hopkins_stat)


# Visualize the optimal number of clusters using silhouette method
# Ensure number of clusters is less than or equal to the number of rows
num_clusters <- min(2, nrow(df_normalized))  # Adjust cluster count if needed
kc <- kmeans(df_normalized, centers = num_clusters)  # Perform K-means clustering on the entire dataset

fviz_nbclust(dft_numeric, kmeans, method = "silhouette")
    
# Visualize the optimal number of clusters using wss method
fviz_nbclust(dft_numeric, kmeans, method = "wss")

# Output cluster assignment and cluster sizes
km.fit$cluster  # Cluster assignments for each observation
km.fit$size     # Size of each cluster

# Visualize clusters using fviz_cluster()
fviz_cluster(km.fit, data = dft_numeric)
# Exclude specific row if needed (e.g., remove a particular region)
dft_filtered <- subset(dft_numeric, rownames(dft_numeric) != "Metropolitan Police")

# Perform K-means clustering with k = 3
set.seed(123)  # Set seed for reproducibility
km.fit3 <- kmeans(dft_filtered, 3, nstart = 30)

# Visualize clusters with ellipses around clusters (using "norm" for normal ellipses)
fviz_cluster(km.fit3, data = dft_filtered, ellipse.type = "norm")

    
    