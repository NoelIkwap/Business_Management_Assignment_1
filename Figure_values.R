
set.seed(123)
library(readxl); library(dplyr); library(tidyr); library(ggplot2); library(mice)

DATA_FILE <- "Business_Management_Assignment 1.xlsx"
dir.create("figures", showWarnings = FALSE)

raw <- read_excel(DATA_FILE)
names(raw) <- c("Customer", "Age", "Income", "Expenditure", "Loan")
clean_num <- function(x) {
  if (is.character(x)) { x <- gsub(",", "", x); x <- trimws(x); x <- suppressWarnings(as.numeric(x)) }
  x
}
for (v in c("Age", "Income", "Expenditure", "Loan")) raw[[v]] <- clean_num(raw[[v]])
df <- as.data.frame(raw)
df[, c("Income", "Expenditure", "Loan")] <- df[, c("Income", "Expenditure", "Loan")] / 1000
rownames(df) <- as.character(df$Customer); df$Customer <- NULL

# mean / median imputation values
mean_fill   <- mean(df$Income,   na.rm = TRUE)
median_fill <- median(df$Income, na.rm = TRUE)

# multiple imputation (same settings as the main script)
imp       <- mice(df, m = 20, method = "pmm", seed = 123, printFlag = FALSE)
completed <- complete(imp, action = "long", include = TRUE)
mi_means  <- completed %>%
  filter(.imp > 0, .id %in% c(5, 12, 19)) %>%
  group_by(.id) %>% summarise(`Multiple imputation (average)` = mean(Income), .groups = "drop")

fills <- data.frame(Customer = factor(c(5, 12, 19)),
                    `Mean imputation`   = mean_fill,
                    `Median imputation` = median_fill,
                    check.names = FALSE) %>%
  mutate(`Multiple imputation (average)` = mi_means$`Multiple imputation (average)`) %>%
  pivot_longer(-Customer, names_to = "Method", values_to = "Value") %>%
  mutate(Method = factor(Method, levels = c("Mean imputation", "Median imputation",
                                            "Multiple imputation (average)")))
print(fills)

p_fill <- ggplot(fills, aes(x = Customer, y = Value, fill = Method)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, colour = "white") +
  geom_text(aes(label = format(round(Value, 1), big.mark = ",")),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 3) +
  scale_fill_manual(values = c("#E8A24C", "#6CC07A", "#4C9BE8")) +
  labs(title = "Values used to fill the three missing incomes",
       x = "Customer", y = "Monthly income (UGX '000)") +
  theme_minimal() + theme(legend.position = "bottom")

ggsave("figures/filled_values.png", p_fill, width = 7, height = 4, bg = "white")
print(p_fill)
