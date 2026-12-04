df <- read.csv("House_Price.csv")
rows_before <- nrow(df)
dim(df)
str(df)

summary(df)

num_duplicates <- sum(duplicated(df))
cat("Duplicates:", num_duplicates, "\n")
df <- df[!duplicated(df), ]

df[df == ""] <- NA
missing_counts <- colSums(is.na(df))
print(missing_counts)
df <- na.omit(df)

num_cols <- names(df)[sapply(df, is.numeric)]
par(mfrow = c(2, 4))
for (col in num_cols) {
  boxplot(df[[col]], main = col, col = "lightblue")
}
par(mfrow = c(1, 1))

df <- subset(df, Bedrooms > 0 & Bedrooms <= 15 & Bathrooms > 0)
df <- subset(df, Bathrooms %% 1 == 0 & Floors %% 1 == 0)

rows_after <- nrow(df)
cat("Before:", rows_before, "After:", rows_after, "\n")
write.csv(df, "House_Price_Cleaned.csv", row.names = FALSE)