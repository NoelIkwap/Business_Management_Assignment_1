# ============================================================
# Business, Management and Financial Data Analytics
# Assignment 1 - Question 6: Practical Analysis of Missing Data (R)
# Dataset: "Business_Management_Assignment 1.xlsx"
# ============================================================

set.seed(123)
library(readxl); library(dplyr); library(tidyr)
library(ggplot2); library(naniar); library(mice); library(e1071)

DATA_FILE <- "Business_Management_Assignment 1.xlsx"

# Make sure the figures folder exists
dir.create("figures", showWarnings = FALSE)

# ---- Load data with safe numeric conversion ---------------
raw <- read_excel(DATA_FILE)
names(raw) <- c("Customer", "Age", "Income", "Expenditure", "Loan")

clean_num <- function(x) {
  if (is.character(x)) {
    x <- gsub(",", "", x)                 # remove thousands separators
    x <- trimws(x)                        # strip leading/trailing spaces
    x <- suppressWarnings(as.numeric(x))  # force numeric
  }
  x
}
raw$Age         <- clean_num(raw$Age)
raw$Income      <- clean_num(raw$Income)
raw$Expenditure <- clean_num(raw$Expenditure)
raw$Loan        <- clean_num(raw$Loan)

# Convert to plain data.frame first to avoid tibble row-name warnings
df <- as.data.frame(raw)
df$Income      <- df$Income      / 1000
df$Expenditure <- df$Expenditure / 1000
df$Loan        <- df$Loan        / 1000
rownames(df)   <- as.character(df$Customer)
df$Customer    <- NULL

cat("\n--- Dataset ---\n"); print(df)

# ---- (a) Missing counts -----------------------------------
missing_table <- data.frame(
  Observed      = colSums(!is.na(df)),
  Missing       = colSums(is.na(df)),
  `Missing (%)` = round(colMeans(is.na(df)) * 100, 2),
  check.names   = FALSE
)
cat("\n--- Missing counts ---\n"); print(missing_table)

complete <- sum(complete.cases(df))
cat(sprintf("\nComplete: %d/%d (%.0f%%); any missing: %d (%.0f%%); cells missing: %d/%d (%.0f%%)\n",
  complete, nrow(df), complete / nrow(df) * 100,
  nrow(df) - complete, (nrow(df) - complete) / nrow(df) * 100,
  sum(is.na(df)), prod(dim(df)),
  sum(is.na(df)) / prod(dim(df)) * 100))

# ---- (b) Pattern table & plots ----------------------------
miss <- is.na(df)

pat <- miss %>%
  as.data.frame() %>%
  mutate(across(everything(), as.integer)) %>%
  group_by(across(everything())) %>%
  summarise(`Number of customers` = n(), .groups = "drop") %>%
  rowwise() %>%
  mutate(Customers = paste(
    rownames(df)[apply(miss, 1, function(r) all(r == c_across(Age:Loan)))],
    collapse = ", ")) %>%
  ungroup()

cat("\n--- Pattern table (1 = missing) ---\n"); print(pat)

p_map <- vis_miss(df) + labs(title = "Missing-value map")
p_pct <- gg_miss_var(df, show_pct = TRUE) +
  labs(title = "% missing by variable")

ggsave("figures/missing_map.png", p_map, width = 7, height = 4)
ggsave("figures/missing_pct.png", p_pct, width = 6, height = 4)
print(p_map); print(p_pct)

# ---- t-test: age vs income-missingness --------------------
cat("\n--- Age vs income-missing t-test ---\n")
print(t.test(df$Age[is.na(df$Income)], df$Age[!is.na(df$Income)]))

# ---- (c) Income stats -------------------------------------
inc <- df$Income

cat("\n--- Income stats (observed) ---\n")
print(c(n        = sum(!is.na(inc)),
        Mean     = mean(inc,   na.rm = TRUE),
        Median   = median(inc, na.rm = TRUE),
        SD       = sd(inc,     na.rm = TRUE),
        Min      = min(inc,    na.rm = TRUE),
        Max      = max(inc,    na.rm = TRUE),
        Skewness = e1071::skewness(inc, na.rm = TRUE, type = 2)))

# Plots: drop NAs so ggplot doesn't emit "Removed 3 rows" warnings
obs_inc <- data.frame(Income = inc[!is.na(inc)])

p_hist <- ggplot(obs_inc, aes(x = Income)) +
  geom_histogram(bins = 8, fill = "steelblue", colour = "white") +
  geom_vline(xintercept = mean(inc,   na.rm = TRUE), linetype = "dashed") +
  geom_vline(xintercept = median(inc, na.rm = TRUE), linetype = "dotted") +
  labs(title = "Observed monthly income",
       x = "Income (UGX '000)", y = "Frequency")

p_box <- ggplot(obs_inc, aes(y = Income)) +
  geom_boxplot(fill = "steelblue") +
  labs(title = "Box plot of observed income",
       y = "Income (UGX '000)")

ggsave("figures/income_hist.png", p_hist, width = 7, height = 4)
ggsave("figures/income_box.png",  p_box,  width = 4, height = 4)
print(p_hist); print(p_box)

# ---- (d) Mean / median imputation -------------------------
df_imp <- df %>%
  mutate(Income_mean   = ifelse(is.na(Income),
                                mean(Income,   na.rm = TRUE), Income),
         Income_median = ifelse(is.na(Income),
                                median(Income, na.rm = TRUE), Income))

cat("\n--- Imputed income table ---\n")
print(df_imp[, c("Income", "Income_mean", "Income_median")])

stats_fun <- function(x, label) data.frame(
  Method   = label,
  n        = sum(!is.na(x)),
  Mean     = mean(x,   na.rm = TRUE),
  Median   = median(x, na.rm = TRUE),
  SD       = sd(x,     na.rm = TRUE),
  Skewness = e1071::skewness(x, na.rm = TRUE, type = 2))

cat("\n--- Compare stats ---\n")
print(rbind(
  stats_fun(df_imp$Income,        "Original (n=17)"),
  stats_fun(df_imp$Income_mean,   "Mean imputed (n=20)"),
  stats_fun(df_imp$Income_median, "Median imputed (n=20)")
))

# ---- (e) Compare plots ------------------------------------
long <- df_imp %>%
  select(Income, Income_mean, Income_median) %>%
  pivot_longer(everything(), names_to = "Method", values_to = "Value") %>%
  filter(!is.na(Value))      # drop the NA row of original Income

p_cmp <- ggplot(long, aes(x = Value, fill = Method)) +
  geom_histogram(bins = 8, colour = "white", alpha = 0.85) +
  facet_wrap(~Method, ncol = 1) +
  labs(title = "Distribution before and after imputation",
       x = "Income (UGX '000)", y = "Count") +
  theme_minimal()

ggsave("figures/impute_compare.png", p_cmp, width = 7, height = 7)
print(p_cmp)

# ---- (f) Multiple imputation (MICE) -----------------------
cat("\n--- Multiple imputation (m = 20, pmm) ---\n")
imp <- mice(df, m = 20, method = "pmm", seed = 123, printFlag = FALSE)

# Pool the MEAN using lm(Income ~ 1) so pool() can apply Rubin's rules
fit_mean <- with(imp, lm(Income ~ 1))
pooled   <- summary(pool(fit_mean), conf.int = TRUE)
print(pooled)

cat(sprintf("\nPooled mean Income: %.2f (SE %.2f; 95%% CI %.2f to %.2f)\n",
            pooled$estimate[1], pooled$std.error[1],
            pooled$`2.5 %`[1], pooled$`97.5 %`[1]))

# Imputed values for customers 5, 12, 19
completed <- complete(imp, action = "long", include = TRUE)

mi_means <- completed %>%
  filter(.imp > 0) %>%
  group_by(.id) %>%
  summarise(across(everything(), mean), .groups = "drop") %>%
  filter(.id %in% c(5, 12, 19))

cat("\n--- MI values for customers 5, 12, 19 ---\n")
print(mi_means)

cat("\n--- Fill comparison ---\n")
print(data.frame(
  Customer          = c(5, 12, 19),
  Mean_imputation   = df_imp$Income_mean[c(5, 12, 19)],
  Median_imputation = df_imp$Income_median[c(5, 12, 19)],
  MI_average        = mi_means$Income
))

one <- complete(imp, 1)

cat("\n--- Overall stats: available vs MI ---\n")
print(rbind(
  stats_fun(df$Income,             "Available cases"),
  stats_fun(df_imp$Income_mean,    "Mean imputation"),
  stats_fun(df_imp$Income_median,  "Median imputation"),
  stats_fun(one$Income,            "MI (one dataset)")
))

cat("\n--- Done. Figures saved to ./figures/ ---\n")