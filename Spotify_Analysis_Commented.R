# SPOTIFY TOP 50 
# Corrected shifted column names; results must be rerun before citing them
# Dataset: Spotify Top 50 Songs (2019)
# Kaggle link: https://www.kaggle.com/datasets/leonardopena/top50spotify2019?


# HypothesisTesting is the package used in the original course analysis.
library(HypothesisTesting)
library(rpart)
library(rpart.plot)
library(arules)
#working directory
# Set the working directory in RStudio to the folder containing top50.csv.
getwd()
#load dataset
# Import 50 tracks. Audio scores in this CSV are on a 0–100-style scale, not 0–1.
spotify <- read.csv("top50.csv", stringsAsFactors = FALSE)
head(spotify)
str(spotify)
#Rename columns
stopifnot(ncol(spotify) == 14, names(spotify)[1] == "X")
spotify$X <- NULL # Remove the row identifier BEFORE renaming.
names(spotify) <- c("track_name","artist","genre","bpm","energy","danceability",
                    "loudness","liveness","valence","duration_seconds","acousticness",
                    "speechiness","popularity")
spotify$genre <- factor(spotify$genre)
#LONG vs SHORT
# Median split: label tracks at or above the median duration Long.
# Length values are seconds (e.g. 191)
median_duration <- median(spotify$duration_seconds)
spotify$is_long <- ifelse(spotify$duration_seconds >= median_duration, "Long", "Short")
spotify$is_long <- factor(spotify$is_long)
#HIGH POPULARITY using median 
# Define relative popularity within this Top 50 sample, not popularity across all Spotify songs.
# Ties at the median go into High.
pop_threshold <- median(spotify$popularity)
spotify$high_pop <- ifelse(spotify$popularity >= pop_threshold, "High", "Low")
spotify$high_pop <- factor(spotify$high_pop)
#NEW VARIABLE (energy × valence)
# Engineered feature: multiply energy by valence (musical positivity).
# This is a custom exploratory score, not a validated Spotify metric.
spotify$vibe_score <- spotify$energy * spotify$valence
# 1. Languages of Data: Translating Raw Chaos into Meaning
table(spotify$genre)
summary(spotify$energy)
summary(spotify$popularity)
summary(spotify$vibe_score)
tapply(spotify$valence, spotify$genre, mean)
tapply(spotify$vibe_score, spotify$is_long, mean)
# 2. Exploratory Data Analysis: Seeing the Invisible
# Histogram shows the distribution of popularity; boxplot compares energy across genres.
hist(spotify$popularity,
     main="Popularity Distribution",
     xlab="Popularity", col="skyblue")
boxplot(energy ~ genre, data=spotify, las=2,
        main="Energy by Genre", col="orange")
# 3. Fooled by Data - Randomness/Shuffling
# Compare observed mean difference to one random reassignment of duration labels.
# One shuffle is illustrative; the permutation test below repeats this many times.
real_diff <- mean(spotify$popularity[spotify$is_long=="Long"]) -
  mean(spotify$popularity[spotify$is_long=="Short"])
set.seed(101)
shuffled <- sample(spotify$is_long)
shuf_diff <- mean(spotify$popularity[shuffled=="Long"]) -
  mean(spotify$popularity[shuffled=="Short"])
real_diff
shuf_diff
# 4. Central Limit Theorem + Confidence Interval
set.seed(10)
# Sample 30 observations with replacement 1,000 times to illustrate sampling variability.
# This is a simulation from the observed sample, not independent new songs.
means <- replicate(1000, mean(sample(spotify$energy, 30, replace=TRUE)))
hist(means,
     main="Sampling Distribution of Mean ENERGY (n = 30)",
     xlab="Sample Mean Energy",
     col="lightblue")
# Estimate mean popularity for long songs.
long_songs <- subset(spotify, is_long=="Long")
n <- nrow(long_songs)
mean_pop <- mean(long_songs$popularity)
sd_pop <- sd(long_songs$popularity)
sem <- sd_pop / sqrt(n)
# Original normal-approximation 95% interval. With unknown population SD and small n,
# a t interval is generally preferable
z_score <- 1.96
moe <- z_score * sem
ci_lower <- mean_pop - moe
ci_upper <- mean_pop + moe
round(c(n=n, mean=mean_pop, SD=sd_pop, SEM=sem, MOE=moe, LCL=ci_lower, UCL=ci_upper), 3)
# Additional: t-based interval for unknown population standard deviation.
if (n > 1 && sd_pop > 0) print(t.test(long_songs$popularity)$conf.int)
# 5. Hypothesis Testing (z-test + Permutation Test)
long_songs <- subset(spotify, is_long=="Long")
short_songs <- subset(spotify, is_long=="Short")
mean_long <- mean(long_songs$popularity)
mean_short <- mean(short_songs$popularity)
diff_means <- mean_long - mean_short
cat("Observed difference in means (Long - Short):", diff_means, "\n")
# Original course package test; argument order and tail depend on package implementation.
# Check its documentation before describing this as a two-sided test.
z_result <- z_test_from_data(spotify,'is_long','popularity','Short','Long')
cat("Z-test p-value:", z_result, "\n")
# Randomly reassign group labels 10,000 times to assess the observed difference.
perm_result <- permutation_test(spotify,'is_long','popularity',10000,'Short','Long')
cat("Permutation p-value:", perm_result, "\n")
# 6. Independence & Difference of Proportions (Chi-Square)
# Convert energy to High/Low using its median; compare against popularity classes.
median_energy <- median(spotify$energy)
spotify$high_energy <- ifelse(spotify$energy >= median_energy, "High", "Low")
spotify$high_energy <- factor(spotify$high_energy)
tab <- table(spotify$high_energy, spotify$high_pop)
tab
# Null: energy class and popularity class are independent.
# Compare observed counts with expected counts; p < 0.05 suggests evidence against independence.
chisq_res <- chisq.test(tab)
chisq_res
chisq_res$observed
chisq_res$expected
# 7. Multiple Hypothesis Testing: The False Discovery Jungle
# Exploratory comparisons of each genre mean against the overall sample mean.
# Overall mean is estimated from overlapping data, so these are not independent confirmatory tests.
overall_valence <- mean(spotify$valence)
genres <- levels(spotify$genre)
genre_counts <- table(spotify$genre)
valid_genres <- names(genre_counts[genre_counts >= 2])
p_vals <- sapply(valid_genres, function(g){
  x <- spotify$valence[spotify$genre == g]
  if (sd(x) == 0) return(NA_real_) # Skip constant groups: t-test is undefined.
  t.test(x, mu=overall_valence)$p.value
})
# Bonferroni controls family-wise error; BH controls false discovery rate under suitable assumptions.
p_bonf <- p.adjust(p_vals, method="bonferroni")
p_bh   <- p.adjust(p_vals, method="BH")
multi_results <- data.frame(
  genre=valid_genres,
  p_raw=round(p_vals,4),
  bonferroni=round(p_bonf,4),
  BH=round(p_bh,4)
)
multi_results[order(multi_results$p_raw), ]
# 8. Bayesian Reasoning: Updating Beliefs
# Bayes: prior P(high energy), likelihoods P(high popularity | energy class),
# and posterior P(high energy | high popularity). Association does not establish causation.
PriorP <- mean(spotify$high_energy=="High")
PriorOdds <- PriorP / (1-PriorP)
TP <- sum(spotify$high_energy=="High" & spotify$high_pop=="High") /
  sum(spotify$high_energy=="High")
FP <- sum(spotify$high_energy=="Low" & spotify$high_pop=="High") /
  sum(spotify$high_energy=="Low")
LR <- TP / FP
PostOdds <- PriorOdds * LR
PostP <- PostOdds/(1+PostOdds)
PriorP
TP
FP
LR
PostP
PostP/PriorP
# 9. Prediction Models: From Correlation to Prediction
# Fixed seed makes the random 70/30 split reproducible.
# The original full-sample median defines the target; for a prospective model,
# choose a fixed threshold or derive it from training data only.
set.seed(123)
# make sure bpm is numeric for the tree
# BPM should already be numeric after correct column mapping.
spotify$bpm <- as.numeric(spotify$bpm)
train_idx <- sample(1:nrow(spotify), size=0.7*nrow(spotify))
train <- spotify[train_idx, ]
test  <- spotify[-train_idx, ]
# Supervised classifier: predict High/Low popularity from four audio features.
# rpart recursively splits the data to improve class separation.
tree_model <- rpart(high_pop ~ energy + danceability + valence + bpm,
                    data=train, method="class")
# Training accuracy measures fit; test accuracy measures performance on held-out tracks.
train_pred <- predict(tree_model, train, type="class")
train_acc <- mean(train_pred == train$high_pop)
test_pred <- predict(tree_model, test, type="class")
test_acc <- mean(test_pred == test$high_pop)
cat("Training Accuracy:", round(train_acc*100,2), "%\n")
cat("Testing Accuracy:", round(test_acc*100,2), "%\n")
# Plot the fitted tree for interpretation. Feature importance is model-specific, not causal.
rpart.plot(tree_model, main="Decision Tree: Predicting High Popularity")
# Added baseline: choose the majority class using TRAINING data only.
majority_class <- names(which.max(table(train$high_pop)))
baseline_acc <- mean(test$high_pop == majority_class)
cat("Baseline test accuracy:", round(100 * baseline_acc, 2), "%\n")
print(table(Actual=test$high_pop, Predicted=test_pred))
print(tree_model$variable.importance)
# 10. Association Rules & Lift: The Hidden Recipes
# Convert above-median audio features into Boolean items for association-rule mining.
rules_df <- data.frame(
  HighEnergy = spotify$energy >= median(spotify$energy),
  HighDance  = spotify$danceability >= median(spotify$danceability),
  HighVal    = spotify$valence >= median(spotify$valence),
  HighPop    = spotify$high_pop=="High"
)
rules_df <- as.data.frame(lapply(rules_df, as.logical))
# Each track is a transaction containing the TRUE items.
trans <- as(rules_df, "transactions")
# Minimum support 10% (5 tracks), confidence 60%, and at least two items.
rules <- apriori(trans,parameter=list(supp=0.1, conf=0.6, minlen=2))
# Lift > 1 means the items co-occur more often than expected under independence.
# Rules are exploratory associations, not causal or validated predictions.
strong_rules <- subset(rules, lift > 1)
inspect(strong_rules)

