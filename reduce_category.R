library(dplyr)

# Sample data
df <- data.frame(Category = c("A", "B", "A", "B", "B", "A", "G", "H", "I", "A", "B"))

# Frequency table
freq_table <- table(df$Category)
#Grouping by Frequency
# Threshold
threshold <- 2

# Create new category
df$Category_mod <- ifelse(freq_table[df$Category] <= threshold, "Other", df$Category)


#Grouping by Target Mean

set.seed(42)
df <- data.frame(
  Category = sample(c("A", "B", "C", "D", "E"), 100, replace = TRUE),
  Target = rnorm(100, mean = 100, sd = 15)
)


# Calculate mean target for each category

means <- df %>%
  group_by(Category) %>%
  summarise(mean_target = mean(Target)) %>%
  arrange(mean_target)

print(means)
