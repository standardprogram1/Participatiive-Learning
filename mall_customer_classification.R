library(ggplot2)
library(dplyr)
library(cluster)
library(plotly)
library(factoextra)

df <- read.csv("C:/Users/OmT/Downloads/BDA/Participatiive Learning/Mall_Customers.csv")

head(df)
str(df)
summary(df)

sum(is.na(df))

df$Age <- as.numeric(df$Age)
df$AnnualIncome <- as.numeric(df$AnnualIncome)
df$SpendingScore <- as.numeric(df$SpendingScore)

par(mfrow = c(1, 3))
for (col in c('Age', 'AnnualIncome', 'SpendingScore')) {
  hist(df[[col]], main = paste('Distribution of', col), col = 'lightblue', 
       breaks = 20, xlab = col)
}

ggplot(df, aes(x = Gender)) + 
  geom_bar(fill = "skyblue") + 
  theme_minimal() +
  labs(title = "Count of Gender", x = "Gender", y = "Count")

pairs(~Age + AnnualIncome + AnnualIncome, data = df, 
      panel = function(x, y) {
        points(x, y)
        abline(lm(y ~ x), col = "red")
      })

ggplot(df, aes(x = Age, y = AnnualIncome, color = Gender)) +
  geom_point(size = 4, alpha = 0.7) +
  labs(title = "Age vs Annual Income w.r.t Gender", x = "Age", y = "Annual Income") +
  theme_minimal()

ggplot(df, aes(x = AnnualIncome, y = SpendingScore, color = Gender)) +
  geom_point(size = 4, alpha = 0.7) +
  labs(title = "Annual Income vs Spending Score w.r.t Gender", x = "Annual Income (k$)", y = "Spending Score (1-100)") +
  theme_minimal()

par(mfrow = c(1, 3))  

for (col in c('Age', 'AnnualIncome', 'SpendingScore')) {
  p <- ggplot(df, aes(x = !!sym(col), y = Gender)) +
    geom_violin(fill = "lightblue") +
    geom_jitter(height = 0.1, width = 0.1, color = 'darkblue') +
    labs(title = paste('Violin plot of', col), x = col, y = "Gender") +
    theme_minimal()
  
  print(p)  
}

X1 <- df %>% select(Age, SpendingScore)

inertia <- c()
for (n in 1:10) {
  kmeans_model <- kmeans(X1, centers = n, nstart = 10)
  inertia <- c(inertia, kmeans_model$tot.withinss)
}
plot(1:10, inertia, type = "b", pch = 19, col = "red", main = "Elbow Method for Age vs Spending Score")

set.seed(111)
kmeans_model <- kmeans(X1, centers = 4, nstart = 10)

fviz_cluster(kmeans_model, data = X1, geom = "point", stand = FALSE)

X2 <- df %>% select(AnnualIncome, SpendingScore)

inertia <- c()
for (n in 1:10) {
  kmeans_model <- kmeans(X2, centers = n, nstart = 10)
  inertia <- c(inertia, kmeans_model$tot.withinss)
}
plot(1:10, inertia, type = "b", pch = 19, col = "blue", main = "Elbow Method for Annual Income vs Spending Score")

set.seed(111)
kmeans_model2 <- kmeans(X2, centers = 5, nstart = 10)

fviz_cluster(kmeans_model2, data = X2, geom = "point", stand = FALSE)