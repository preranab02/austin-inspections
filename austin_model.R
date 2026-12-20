# Austin Food Inspection Scores (2025) - Predictive Model (Project 2)
# Goal: predict whether an inspection scores BELOW a threshold using
#       ZIP code, season, and inspection type.
# Method: grouped 10-fold cross-validation, compared against a baseline.
# Packages: tidyverse, lubridate, ranger   (run: install.packages(c("tidyverse","lubridate","ranger")))
# Output:  model_results.rds  (read by app.R)

library(tidyverse)
library(lubridate)
library(ranger)

set.seed(2026)

# ------------------------------------------------------------------
# SETTINGS
# ------------------------------------------------------------------
THRESHOLD <- 90     # "low score" = score < THRESHOLD (90 = anything that is not Green)
CSV_PATH  <- "Food_Establishment_Inspection_Scores_20261217.csv"
MIN_SHARE <- 0.01   # ZIPs / inspection types under 1% of inspections are pooled into "Other"
K         <- 10     # cross-validation folds

# ------------------------------------------------------------------
# 1. DATA PREP (same cleaning as the Shiny app / Project 1)
# ------------------------------------------------------------------
raw <- read_csv(CSV_PATH, show_col_types = FALSE)

pool_rare <- function(x, min_share) {
  x <- as.character(x)
  keep <- names(which(prop.table(table(x)) >= min_share))
  factor(if_else(x %in% keep, x, "Other"))
}

dat <- raw %>%
  rename(score = Score, zip_raw = `Zip Code`, date_raw = `Inspection Date`,
         insp_type = `Process Description`, facility = `Facility ID`) %>%
  mutate(inspection_date = mdy(date_raw),
         month_num = month(inspection_date),
         zip = str_sub(zip_raw, 1, 5),
         season = case_when(month_num %in% c(12, 1, 2) ~ "Winter",
                            month_num %in% 3:5         ~ "Spring",
                            month_num %in% 6:8         ~ "Summer",
                            TRUE                       ~ "Fall")) %>%
  filter(year(inspection_date) == 2025, !is.na(score), !is.na(zip), !is.na(insp_type)) %>%
  mutate(low = as.integer(score < THRESHOLD),            # 1 = low score (the event)
         zip = pool_rare(zip, MIN_SHARE),
         insp_type = pool_rare(insp_type, MIN_SHARE),
         season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall"))) %>%
  select(facility, low, zip, season, insp_type)

cat("Inspections:", nrow(dat), " Restaurants:", n_distinct(dat$facility), "\n")
cat("Share with score <", THRESHOLD, ":", round(mean(dat$low), 3), "\n")
cat("Inspection types after pooling:\n"); print(table(dat$insp_type))

# ------------------------------------------------------------------
# 2. HELPERS
# ------------------------------------------------------------------
# AUC from ranks (probability a random low-score inspection gets a higher
# predicted risk than a random ok one). A constant prediction gives 0.5.
auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
brier   <- function(y, p) mean((y - p)^2)
logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
acc     <- function(y, p) mean((p >= 0.5) == (y == 1))

# Make test-fold factor levels match what the training fold saw
align <- function(te, tr) {
  for (v in c("zip", "season", "insp_type")) {
    lv <- levels(droplevels(tr[[v]]))
    x  <- as.character(te[[v]])
    x[!x %in% lv] <- if ("Other" %in% lv) "Other" else lv[1]
    te[[v]] <- factor(x, levels = lv)
  }
  te
}

# Fit a model on `tr`, return predicted P(low) for `te`
fit_predict <- function(model, tr, te) {
  te <- align(te, tr)
  if (model == "baseline") {
    rep(mean(tr$low), nrow(te))               # same risk for everyone
  } else if (model == "logistic") {
    tr <- droplevels(tr)
    m <- glm(low ~ zip + season + insp_type, data = tr, family = binomial)
    suppressWarnings(predict(m, newdata = te, type = "response"))
  } else {
    m <- ranger(factor(low) ~ zip + season + insp_type, data = droplevels(tr),
                probability = TRUE, num.trees = 500, min.node.size = 20, seed = 2026)
    predict(m, data = te)$predictions[, "1"]
  }
}

models <- c("baseline", "logistic", "forest")

# Folds are assigned by restaurant, so one restaurant never sits in both
# training and validation data (a random split would leak and look too good).
assign_folds <- function(d, k) {
  fac <- unique(d$facility)
  f <- sample(rep_len(seq_len(k), length(fac)))
  f[match(d$facility, fac)]
}

# ------------------------------------------------------------------
# 3. TRAIN / TEST SPLIT (by restaurant), then CV on the training part
# ------------------------------------------------------------------
fac <- unique(dat$facility)
test_fac <- sample(fac, round(0.2 * length(fac)))
test  <- dat %>% filter(facility %in% test_fac)
train <- dat %>% filter(!facility %in% test_fac)
train$fold <- assign_folds(train, K)

cv_rows <- list()
for (k in seq_len(K)) {
  tr <- train %>% filter(fold != k); va <- train %>% filter(fold == k)
  for (m in models) {
    p <- fit_predict(m, tr, va)
    cv_rows[[length(cv_rows) + 1]] <- tibble(
      model = m, fold = k, AUC = auc(va$low, p), Brier = brier(va$low, p),
      LogLoss = logloss(va$low, p), Accuracy = acc(va$low, p))
  }
}
cv <- bind_rows(cv_rows)

se <- function(x) sd(x) / sqrt(length(x))
cv_summary <- cv %>% group_by(model) %>%
  summarize(across(c(AUC, Brier, LogLoss, Accuracy), list(mean = mean, se = se), .names = "{.col}_{.fn}"),
            .groups = "drop") %>%
  mutate(model = factor(model, levels = models)) %>% arrange(model)

cat("\nCross-validated performance (mean over", K, "folds):\n")
print(cv_summary %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = Inf)

# ------------------------------------------------------------------
# 4. HELD-OUT TEST SET (used once)
# ------------------------------------------------------------------
test_preds <- map(set_names(models), ~ fit_predict(.x, train, test))
test_summary <- map_dfr(models, function(m) {
  p <- test_preds[[m]]
  tibble(model = m, AUC = auc(test$low, p), Brier = brier(test$low, p),
         LogLoss = logloss(test$low, p), Accuracy = acc(test$low, p))
})
cat("\nHeld-out test performance:\n"); print(test_summary %>% mutate(across(where(is.numeric), \(x) round(x, 4))))

# ROC curve points for the plot in the app
roc_points <- function(y, p) {
  th <- sort(unique(c(p, -Inf, Inf)), decreasing = TRUE)
  tibble(threshold = th,
         tpr = map_dbl(th, ~ sum(p >= .x & y == 1) / sum(y == 1)),
         fpr = map_dbl(th, ~ sum(p >= .x & y == 0) / sum(y == 0)))
}
roc <- bind_rows(map(models, ~ roc_points(test$low, test_preds[[.x]]) %>% mutate(model = .x)))

# ------------------------------------------------------------------
# 5. FINAL LOGISTIC MODEL (all data) used by the app's prediction tool
# ------------------------------------------------------------------
final_dat <- droplevels(dat)
final_fit <- glm(low ~ zip + season + insp_type, data = final_dat, family = binomial)
final_fit$data <- NULL; final_fit$model <- NULL    # keep the file small
odds <- tibble(term = names(coef(final_fit)), odds_ratio = exp(coef(final_fit))) %>%
  filter(term != "(Intercept)") %>% arrange(desc(odds_ratio))
cat("\nLargest odds ratios (logistic):\n"); print(head(odds, 8)); print(tail(odds, 5))

saveRDS(list(threshold = THRESHOLD, n = nrow(dat), base_rate = mean(dat$low),
             cv = cv_summary, test = test_summary, roc = roc, fit = final_fit,
             levels = list(zip = levels(final_dat$zip), season = levels(final_dat$season),
                           insp_type = levels(final_dat$insp_type))),
        "model_results.rds")
cat("\nSaved model_results.rds\n")
