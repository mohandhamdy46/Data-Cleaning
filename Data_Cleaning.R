# 1. Read data & check structure
df <- read.csv("House_Price.csv")
rows_before <- nrow(df)
dim(df)
str(df)

# 2. Summary stats
summary(df)

# 3. Remove duplicates
num_duplicates <- sum(duplicated(df))
cat("Duplicates:", num_duplicates, "\n")
df <- df[!duplicated(df), ]

# 4. Check missing values (NA and empty strings) and remove them
missing_counts <- sapply(df, function(x) sum(is.na(x) | trimws(as.character(x)) == ""))
print(missing_counts)
df <- na.omit(df)

# 5. Keep all 8 columns (all of them affect house price, no column excluded)

# 6. Check outliers using boxplots
par(mfrow = c(2, 4))
for (col in names(df)) {
  boxplot(df[[col]], main = col, col = "lightblue")
} 
par(mfrow = c(1, 1))

# Remove impossible values (0 or >15 bedrooms, 0 bathrooms, and decimal floors/bathrooms)
# Keep high prices/areas because they represent large villas/mansions
df <- subset(df, Bedrooms > 0 & Bedrooms <= 15 & Bathrooms > 0)
df <- subset(df, Bathrooms %% 1 == 0 & Floors %% 1 == 0)

# 7. Save cleaned dataset
rows_after <- nrow(df)
cat("Before:", rows_before, "After:", rows_after, "\n")
write.csv(df, "House_Price_Cleaned.csv", row.names = FALSE)