df <- read.csv("House_Price.csv", na.strings = c("", " ", "NA", "N/A", "NaN", "null"))

cat("Initial Dimensions (Rows, Columns):", dim(df), "\n")
str(df)
summary(df)

rows_before <- nrow(df)
cat("Row count BEFORE cleaning:", rows_before, "\n")

# 1. Remove duplicate rows
num_duplicates <- sum(duplicated(df))
cat("Duplicate rows found:", num_duplicates, "\n")
df <- df[!duplicated(df), ]

# 2. Check and remove missing values (NA, NaN, blank)
missing_counts <- colSums(is.na(df) | sapply(df, is.nan))
cat("Missing values per column:\n")
print(missing_counts)
df <- na.omit(df)

# 3. Inspect outliers using boxplots
par(mfrow = c(2, 4))
for (col in names(df)) {
  boxplot(df[[col]], main = col, ylab = col, col = "lightblue", border = "darkblue")
}
par(mfrow = c(1, 1))

# 4. Remove anomalies and non-integer (decimal) values in Bathrooms & Floors
df <- subset(df, Bedrooms > 0 & Bedrooms <= 10 & Bathrooms > 0)
df <- subset(df, Bathrooms %% 1 == 0 & Floors %% 1 == 0)

# 5. Report final row count and save cleaned CSV
rows_after <- nrow(df)
cat("Row count AFTER cleaning:", rows_after, "\n")
cat("Total rows removed:", rows_before - rows_after, "\n")
cat("Excluded columns: None\n")

write.csv(df, "House_Price_Cleaned.csv", row.names = FALSE)
cat("Saved cleaned dataset to 'House_Price_Cleaned.csv'\n")