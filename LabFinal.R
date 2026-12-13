library(dplyr)
library(infotheo)

data <- read.csv("L:/courseWork/Data Science/Datasets/Google/googleplaystore.csv", header = TRUE, sep=",")

head(data)
str(data)
summary(data)
colSums(is.na(data))

df <- na.omit(data)
colSums(is.na(df))
str(df)

df$Installs <- as.numeric(gsub("[^0-9.]", "", df$Installs))
df$Price    <- as.numeric(gsub("[^0-9.]", "", df$Price))
df <- na.omit(df)

pearson_Price_VS_Ratings <- cor(
  df$Price, 
  df$Rating,
  method = "pearson"
  )

print(pearson_Price_VS_Ratings)

anova_result <- aov(
  Rating ~ Category,
  data = df
)

summary(anova_result)

category_type_table <- table(df$Category, df$Type)

print(category_type_table)
chi_result <- chisq.test(category_type_table)
print(chi_result)

library(infotheo)

mi_data <- df[, c("Category", "Type")]

mi_data <- na.omit(mi_data)

mi_data$Category <- as.factor(mi_data$Category)
mi_data$Type <- as.factor(mi_data$Type)

mi_discrete <- data.frame(
  Category = as.integer(mi_data$Category),
  Type = as.integer(mi_data$Type)
)
mi_result <- mutinformation(
  mi_discrete$Category,
  mi_discrete$Type
)

print(mi_result)
