# ==========================================
# Mental Health Exploratory Data Analysis
# Author: Shreyanna Manna
# ==========================================

# Install and load required package
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

# Load dataset
data <- read.csv(
  "mental_health_extended.csv",
  stringsAsFactors = FALSE
)

# 1. Data Inspection
cat("Dataset Dimensions:\n")
print(dim(data))

cat("\nDataset Structure:\n")
str(data)

cat("\nColumn Names:\n")
print(names(data))

# 2. Summary Statistics
summary(data)

# 3. Missing Value Analysis
missing_values <- colSums(is.na(data))
print(missing_values)

# 4. Create plots directory
if (!dir.exists("plots")) {
  dir.create("plots")
}

# Identify dataset columns
find_column <- function(options) {
  matched <- match(
    tolower(options),
    tolower(names(data))
  )

  matched <- matched[!is.na(matched)]

  if (length(matched) == 0) {
    stop(
      paste("Column not found. Available columns:",
            paste(names(data), collapse = ", "))
    )
  }

  names(data)[matched[1]]
}

age_col <- find_column(c("Age"))
stress_col <- find_column(c("Stress Level", "Stress_Level"))
sleep_col <- find_column(c("Sleep Hours", "Sleep_Hours"))

# 5. Age Distribution
p1 <- ggplot(data, aes(x = .data[[age_col]])) +
  geom_histogram(bins = 30, fill = "steelblue",
                 color = "white") +
  labs(
    title = "Age Distribution",
    x = "Age",
    y = "Frequency"
  ) +
  theme_minimal()

ggsave("plots/Age_distribution.png", p1,
       width = 8, height = 5)

# 6. Stress Level Distribution
p2 <- ggplot(data, aes(x = .data[[stress_col]])) +
  geom_bar(fill = "coral") +
  labs(
    title = "Stress Level Distribution",
    x = "Stress Level",
    y = "Frequency"
  ) +
  theme_minimal()

ggsave("plots/stress_distribution.png", p2,
       width = 8, height = 5)

# 7. Sleep Hours Distribution
p3 <- ggplot(data, aes(x = .data[[sleep_col]])) +
  geom_histogram(bins = 25, fill = "darkseagreen",
                 color = "white") +
  labs(
    title = "Sleep Hours Distribution",
    x = "Sleep Hours",
    y = "Frequency"
  ) +
  theme_minimal()

ggsave("plots/sleep_distribution.png", p3,
       width = 8, height = 5)

cat("\nAnalysis completed successfully!\n")
