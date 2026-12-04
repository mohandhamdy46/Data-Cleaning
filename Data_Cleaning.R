# 1. Read Dataset and Inspect Dimensions & Data Types
df <- read.csv("House_Price.csv")
rows_before <- nrow(df)
cat("Dimensions before cleaning:", dim(df), "\n")
str(df)

# 2. Descriptive Statistics
summary(df)

# 3. Detect and Remove Duplicate Records
num_duplicates <- sum(duplicated(df))
cat("Duplicate rows found:", num_duplicates, "\n")
df <- df[!duplicated(df), ]

# 4. Detect Missing Values (NA and empty strings) and Remove Incomplete Rows
missing_counts <- sapply(df, function(x) sum(is.na(x) | trimws(as.character(x)) == ""))
cat("Missing values per column:\n")
print(missing_counts)
df <- na.omit(df)

# 5. Column Selection Justification
# Justification: All 8 columns (Price, Bedrooms, Bathrooms, Living_Area, Land_Area,
# Floors, Condition, Year_Built) are retained because every attribute directly
# impacts property valuation and downstream modeling; no columns are excluded.

# 6. Outlier Detection (Boxplots) & Domain Justification
par(mfrow = c(2, 4))
for (col in names(df)) {
  boxplot(df[[col]], main = col, col = "lightblue")
}
par(mfrow = c(1, 1))

# Outlier Justification:
# - Extreme impossible data-entry errors (e.g., 33 bedrooms, 0 bedrooms/bathrooms,
#   and fractional bathroom/floor entries) are removed to ensure logical consistency.
# - High values in Price and Living_Area are retained as valid luxury properties
#   (mansions/large estates) rather than measurement errors.
df <- subset(df, Bedrooms > 0 & Bedrooms <= 15 & Bathrooms > 0)
df <- subset(df, Bathrooms %% 1 == 0 & Floors %% 1 == 0)

# 7. Row Count Comparison & Export Cleaned CSV
rows_after <- nrow(df)
cat("Rows before:", rows_before, "| Rows after:", rows_after, "\n")
write.csv(df, "House_Price_Cleaned.csv", row.names = FALSE)