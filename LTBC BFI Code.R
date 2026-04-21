# Load libraries
library(psych)
library(eRm)
library(scales)

data(bfi)
# Clean data
df_clean <- bfi[complete.cases(bfi[, 1:25]), 1:25]

# Fit PCM
pcm_all <- PCM(df_clean)
item_params <- coef(pcm_all)
rasch_diffs <- sapply(split(item_params, rep(1:25, each = 5)), mean)

# Map to Facets (A, C, E, N, O)
facets <- rep(c("Agreeableness", "Conscientiousness", "Extraversion", "Neuroticism", "Openness"), each = 5)
facet_data <- data.frame(
  Facet = facets,
  Mean = colMeans(df_clean[, 1:25]),
  Rasch = rasch_diffs
)

# Aggregate by Facet
summary_table <- aggregate(cbind(Mean, Rasch) ~ Facet, data = facet_data, FUN = mean)

# Add Classification Labels
get_label <- function(val) {
  labels <- c("Very Inaccurate", "Moderately Inaccurate", "Slightly Inaccurate", 
              "Slightly Accurate", "Moderately Accurate", "Very Accurate")
  idx <- round(val)
  idx <- pmax(1, pmin(6, idx))
  return(labels[idx])
}

summary_table$Class_Mean <- sapply(summary_table$Mean, get_label)
summary_table$Class_Rasch <- sapply(rescale(summary_table$Rasch, to = c(1, 6)), get_label)

print(summary_table)