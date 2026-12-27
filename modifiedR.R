# ==============================================================================
# CAMPUS COMBO MAKER & CANTEEN PREFERENCE ANALYSIS (RStudio Ready)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. LOAD DATASET & INITIAL INSPECTION
# ------------------------------------------------------------------------------
# Opens a file picker window in RStudio so you can select your CSV easily:
file_path <- file.choose()
# Or put your CSV in your working directory and use:
# file_path <- "DAP food and stuff(responses).csv"

survey <- read.csv(file_path, check.names = FALSE, stringsAsFactors = FALSE)

cat("--- DATASET DIMENSIONS & STRUCTURE ---\n")
print(dim(survey))
print(colnames(survey))
str(survey)
head(survey)

cat("\n--- MISSING VALUES CHECK ---\n")
print(colSums(is.na(survey)))


# ------------------------------------------------------------------------------
# 2. DATA CLEANING & PREPROCESSING
# ------------------------------------------------------------------------------
clean_text <- function(x) {
  trimws(gsub("\\s+", " ", as.character(x)))
}

cuisine <- clean_text(survey[["Prefered cuisine"]])
drink   <- clean_text(survey[["Go to Beverage"]])
college <- clean_text(survey[["Are You From RVU or RVCE"]])
diet    <- clean_text(survey[["Veg/Non Veg"]])

snack <- factor(
  clean_text(survey[["How much you spend on average breakfast/snacks daily"]]),
  levels = c("0-50", "50-100", "100-150", "150-200")
)

lunch <- factor(
  clean_text(survey[["How much  you spend on lunch daily"]]),
  levels = c("0-100", "100-200", "200-300", "300-400")
)

wait <- factor(
  gsub("[[:space:]]+", "", survey[["Average waiting time(minutes)"]]),
  levels = c("0-5", "5-10", "10-15", "15-20")
)

mingos <- as.integer(survey[["Mingos Rating"]])
thoda  <- as.integer(survey[["Thoda Aur Rating"]])

if (any(is.na(mingos))) mingos[is.na(mingos)] <- round(median(mingos, na.rm = TRUE))
if (any(is.na(thoda)))  thoda[is.na(thoda)]   <- round(median(thoda, na.rm = TRUE))

combo <- paste(cuisine, drink, sep = " + ")

clean_df <- data.frame(
  college = factor(college),
  diet    = factor(diet),
  cuisine = factor(cuisine),
  drink   = factor(drink),
  combo   = factor(combo),
  snack   = snack,
  lunch   = lunch,
  wait    = wait,
  mingos  = mingos,
  thoda   = thoda,
  stringsAsFactors = FALSE
)

clean_df$high_rating_mingos <- ifelse(clean_df$mingos >= 4, 1, 0)

cat("\nSurvey loaded and cleaned:", nrow(clean_df), "responses\n")
print(summary(clean_df))


# ------------------------------------------------------------------------------
# 3. EXPLORATORY DATA ANALYSIS (EDA) & STATISTICAL SUMMARIES
# ------------------------------------------------------------------------------
cat("\n--- DESCRIPTIVE STATISTICS ---\n")
cat("Mean Mingos Rating:", round(mean(clean_df$mingos), 2),
    "| SD:", round(sd(clean_df$mingos), 2), "\n")
cat("Mean Thoda Aur Rating:", round(mean(clean_df$thoda), 2),
    "| SD:", round(sd(clean_df$thoda), 2), "\n")

cat("\nProportion of High Ratings (>=4) for Mingos:\n")
print(prop.table(table(clean_df$high_rating_mingos)))

cat("\nTop 5 Overall Campus Combos:\n")
print(head(sort(table(clean_df$combo), decreasing = TRUE), 5))


# ------------------------------------------------------------------------------
# 4. DATA VISUALIZATIONS (8 CHARTS)
# ------------------------------------------------------------------------------
midnight  <- "#243B64"
turquoise <- "#27A69A"
group_colors <- c(midnight, turquoise)

# PLOT 1: HORIZONTAL BAR CHART
top_combos <- rev(head(sort(table(combo), decreasing = TRUE), 8))
bar_colors <- rep(midnight, length(top_combos))
bar_colors[length(bar_colors)] <- turquoise

old <- par(mar = c(4, 15, 3, 2))
positions <- barplot(
  top_combos,
  horiz = TRUE,
  las = 1,
  col = bar_colors,
  border = NA,
  cex.names = 0.8,
  xlim = c(0, max(top_combos) + 3),
  main = "Most Preferred Campus Combos",
  xlab = "Number of respondents"
)
text(as.numeric(top_combos), positions,
     labels = as.numeric(top_combos), pos = 4)
par(old)

# PLOT 2: HEATMAP
pair_counts <- table(cuisine, drink)
heat_colors <- colorRampPalette(c("#EAF6F4", turquoise, midnight))(14)

old <- par(mar = c(2, 9, 10, 2))
image(
  x = seq_len(ncol(pair_counts)),
  y = seq_len(nrow(pair_counts)),
  z = t(pair_counts),
  axes = FALSE,
  xlab = "",
  ylab = "",
  col = heat_colors
)
axis(2, at = seq_len(nrow(pair_counts)),
     labels = rownames(pair_counts), las = 1, tick = FALSE)
axis(3, at = seq_len(ncol(pair_counts)),
     labels = colnames(pair_counts), las = 2,
     tick = FALSE, cex.axis = 0.8)

cells <- expand.grid(
  y = seq_len(nrow(pair_counts)),
  x = seq_len(ncol(pair_counts))
)
cell_counts <- as.vector(pair_counts)

text(
  cells$x, cells$y,
  labels = cell_counts,
  col = ifelse(cell_counts >= 0.6 * max(cell_counts), "white", "#182634")
)
mtext("Cuisine and Drink Preference Heatmap", side = 3, line = 7.5, font = 2)
par(old)

# PLOT 3: SCATTER PLOT (LIFT VS POPULARITY)
pairs <- as.data.frame(pair_counts, stringsAsFactors = FALSE)
names(pairs) <- c("cuisine", "drink", "count")

total <- sum(pair_counts)
cuisine_totals <- rowSums(pair_counts)
drink_totals <- colSums(pair_counts)

pairs$support    <- pairs$count / total
pairs$confidence <- pairs$count / cuisine_totals[pairs$cuisine]
pairs$lift       <- ifelse(
  cuisine_totals[pairs$cuisine] > 0 & drink_totals[pairs$drink] > 0,
  pairs$count * total / (cuisine_totals[pairs$cuisine] * drink_totals[pairs$drink]),
  0
)

cat("\n--- TOP ASSOCIATION RULES (BY LIFT) ---\n")
print(head(pairs[order(-pairs$lift, -pairs$count), ], 10))

hidden_gem <- pairs$count >= 2 & pairs$lift > 1

plot(
  pairs$count, pairs$lift,
  pch = 19,
  col = ifelse(hidden_gem, turquoise, midnight),
  main = "Campus Combos: Popularity and Lift",
  xlab = "Number of respondents",
  ylab = "Lift",
  ylim = c(0, max(pairs$lift, na.rm = TRUE) + 0.5)
)
abline(h = 1, lty = 2, col = "grey50")

if (any(hidden_gem)) {
  best <- which.max(ifelse(hidden_gem, pairs$lift, -Inf))
  text(
    pairs$count[best], pairs$lift[best],
    labels = paste(pairs$cuisine[best], "+", pairs$drink[best]),
    pos = 3, cex = 0.8
  )
}
legend(
  "topleft",
  legend = c("Lift > 1 and at least 2 responses", "Other pairs"),
  col = c(turquoise, midnight), pch = 19, bty = "n", cex = 0.8
)



# PLOT 4: GROUPED HORIZONTAL BAR CHART (TOP COMBOS BY DIET)
diet_pct <- 100 * prop.table(table(combo, diet), margin = 2)
keep <- unique(unlist(lapply(seq_len(ncol(diet_pct)), function(i) {
  names(head(sort(diet_pct[, i], decreasing = TRUE), 3))
})))

if (length(keep) > 0) {
  old <- par(mar = c(4, 16, 3, 2))
  barplot(
    t(diet_pct[rev(keep), , drop = FALSE]),
    beside = TRUE,
    horiz = TRUE,
    las = 1,
    col = group_colors,
    border = NA,
    cex.names = 0.75,
    xlim = c(0, max(diet_pct, na.rm = TRUE) * 1.45),
    main = "Top Combos by Dietary Preference",
    xlab = "% within each dietary group"
  )
  legend("bottomright", legend = colnames(diet_pct),
         fill = group_colors, bty = "n", cex = 0.85)
  par(old)
}



# PLOT 5: STACKED BAR CHART (RATINGS 1 TO 5)
ratings <- cbind(
  Mingos = table(factor(mingos, levels = 1:5)),
  "Thoda Aur" = table(factor(thoda, levels = 1:5))
)
rating_pct <- 100 * prop.table(ratings, margin = 2)
rating_colors <- c("#D7EEEA", "#8CCFC5", turquoise, "#3D7181", midnight)

barplot(
  rating_pct,
  col = rating_colors,
  border = NA,
  ylim = c(0, 100),
  xlim = c(0, 4),
  main = "Canteen Rating Distribution",
  ylab = "% of respondents"
)
legend(
  "topright",
  legend = paste("Rating", 5:1),
  fill = rev(rating_colors),
  bty = "n",
  cex = 0.85
)

# PLOT 8: GROUPED BAR CHART (HIGH RATINGS BY WAITING TIME)
wait_num <- as.numeric(survey[["Average waiting time(minutes)"]])

wait <- cut(
  wait_num,
  breaks = c(0, 5, 10, 15, 25),
  labels = c("0-5", "6-10", "11-15", "16-20"),
  include.lowest = TRUE
)

high_ratings <- 100 * rbind(
  Mingos = tapply(mingos >= 4, wait, mean, na.rm = TRUE),
  "Thoda Aur" = tapply(thoda >= 4, wait, mean, na.rm = TRUE)
)
high_ratings[!is.finite(high_ratings)] <- 0

wait_labels <- paste0(levels(wait), "\n(n = ", as.integer(table(wait)), ")")

old <- par(mar = c(5, 4, 3, 2))
barplot(
  high_ratings,
  beside = TRUE,
  names.arg = wait_labels,
  col = group_colors,
  border = NA,
  ylim = c(0, 100),
  main = "High Ratings by Reported Waiting Time",
  xlab = "Waiting time in minutes",
  ylab = "% giving a rating of 4 or 5"
)
legend("topright", legend = rownames(high_ratings), fill = group_colors, bty = "n")
par(old)

# ------------------------------------------------------------------------------
# 5. PREDICTIVE MODELING & EVALUATION (LOGISTIC REGRESSION + DECISION TREE)
# ------------------------------------------------------------------------------
cat("\n--- PREDICTIVE MODELING: LOGISTIC REGRESSION & DECISION TREE ---\n")

model_df <- na.omit(clean_df[, c("high_rating_mingos", "college", "diet", "lunch", "wait")])

if (nrow(model_df) >= 10 && length(unique(model_df$high_rating_mingos)) == 2) {
  set.seed(101)
  train_idx <- sample(seq_len(nrow(model_df)), size = floor(0.8 * nrow(model_df)))
  train_data <- model_df[train_idx, ]
  test_data  <- model_df[-train_idx, ]
  
  log_model <- glm(
    high_rating_mingos ~ college + diet + lunch + wait,
    family = binomial,
    data = train_data
  )
  print(summary(log_model))
  
  pred_probs <- predict(log_model, newdata = test_data, type = "response")
  pred_class <- ifelse(pred_probs > 0.5, 1, 0)
  
  conf_matrix <- table(
    Predicted = factor(pred_class, levels = c(0, 1)),
    Actual    = factor(test_data$high_rating_mingos, levels = c(0, 1))
  )
  cat("\n--- CONFUSION MATRIX (TEST SET) ---\n")
  print(conf_matrix)
  
  accuracy <- sum(diag(conf_matrix)) / sum(conf_matrix) * 100
  cat("Logistic Regression Test Accuracy:", round(accuracy, 2), "%\n")
  
  if (!requireNamespace("rpart", quietly = TRUE)) install.packages("rpart")
  if (!requireNamespace("rpart.plot", quietly = TRUE)) install.packages("rpart.plot")
  library(rpart)
  library(rpart.plot)
  
  tree_model <- rpart(
    factor(high_rating_mingos) ~ college + diet + lunch + wait,
    data = model_df,
    method = "class",
    control = rpart.control(minsplit = 5, cp = 0.01)
  )
  rpart.plot(tree_model, main = "Decision Tree: High Canteen Rating Drivers")
} else {
  cat("Not enough variation or rows in target variable to fit binary classifier.\n")
}
cat("Rows in model_df:", nrow(model_df), "\n")
print(table(model_df$high_rating_mingos, useNA = "ifany"))
print(colSums(is.na(clean_df[, c("high_rating_mingos", "college", "diet", "lunch", "wait")])))
